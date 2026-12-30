{-# LANGUAGE StrictData #-}

-- | What @mutool trace@ says is on each page: glyphs, rules, and where pictures are.
module Merkavah.Viewing.PDF.Internal.Trace (Page (..), Glyph (..), Tag (..), Rule (..), Picture (..), Form (..), Area (..), hull, meets, holds, pages) where

import Control.Applicative ((<|>))
import Control.Monad (foldM)
import Data.ByteString.Char8 (ByteString)
import Data.ByteString.Char8 qualified as ByteString
import Data.ByteString.Lazy.Char8 qualified as LazyByteString
import Data.Char (digitToInt, isDigit, isHexDigit)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Read qualified as Read

-- | Lengths are in points (1/72 inch), from the page's lower left corner. The marks are in the order in which the file draws them.
data Page = Page {number :: Int, width, height :: Double, glyphs :: [Glyph], rules :: [Rule], pictures :: [Picture]}
    deriving stock (Show)

-- | @x@ and @y@ are the origin, on the baseline. The @order@ is the line of the trace, which no other mark has.
data Glyph = Glyph {order :: Int, font, name, unicode :: Text, x, y, size, advance :: Double, level :: Bool, clip :: Maybe Area, within :: [Tag]}
    deriving stock (Show)

-- | An element of a tagged PDF, by the name that the standard has for it, and which child it is of the one around it. A glyph has the innermost first.
data Tag = Tag {index :: Int, name :: Text}
    deriving stock (Eq, Ord, Show)

-- | A horizontal line, at the height @y@ of its middle.
data Rule = Rule {order :: Int, left, right, y, thickness :: Double, clip :: Maybe Area}
    deriving stock (Show)

-- | An image, or a path that is no rule, as far as the clips around it show it.
data Picture = Picture {order :: Int, area :: Area, form :: Form, clip :: Maybe Area}
    deriving stock (Show)

data Form
    = Image
    | -- | only of horizontal and vertical lines
      Straight
    | Bent
    deriving stock (Eq, Show)

data Area = Area {left, bottom, right, top :: Double}
    deriving stock (Eq, Ord, Show)

hull :: NonEmpty Area -> Area
hull (first :| rest) = foldl' (\a b -> Area (min a.left b.left) (min a.bottom b.bottom) (max a.right b.right) (max a.top b.top)) first rest

meets :: Area -> Area -> Bool
meets a b = a.left <= b.right && b.left <= a.right && a.bottom <= b.top && b.bottom <= a.top

-- | What is in both.
common :: Area -> Area -> Maybe Area
common a b = if meets a b then Just Area{left = max a.left b.left, bottom = max a.bottom b.bottom, right = min a.right b.right, top = min a.top b.top} else Nothing

-- | Whether the point is in it.
holds :: Area -> (Double, Double) -> Bool
holds a (x, y) = x >= a.left && x <= a.right && y >= a.bottom && y <= a.top

-- | An element's start or end, and the line of the trace that it is on.
data Element = Element {order :: Int, tag :: ByteString, attributes :: [(ByteString, ByteString)]}

pages :: LazyByteString.ByteString -> [Page]
pages = go . dropWhile (not . isPage) . zipWith element [1 ..] . map LazyByteString.toStrict . LazyByteString.lines
  where
    isPage e = e.tag == "page"
    go [] = []
    go (header : rest) = let (this, others) = break isPage rest in page header this : go others

element :: Int -> ByteString -> Element
element order line = Element{order, tag, attributes = attributesOf after}
  where
    (tag, after) = ByteString.break (\c -> c == ' ' || c == '>') (ByteString.drop 1 (ByteString.dropWhile (== ' ') line))
    attributesOf text
        | ByteString.null more = []
        | otherwise = let (value, rest) = ByteString.break (== '"') (ByteString.drop 2 more) in (ByteString.dropWhile (== ' ') key, value) : attributesOf (ByteString.drop 1 rest)
      where
        (key, more) = ByteString.break (== '=') text

-- | The matrix of a transformation, by rows, as PDF has it.
data Matrix = Matrix Double Double Double Double Double Double

apply :: Matrix -> (Double, Double) -> (Double, Double)
apply (Matrix a b c d e f) (x, y) = (a * x + c * y + e, b * x + d * y + f)

-- | What holds for the lines that follow. The lists have the innermost first. What is @softened@ is a hyphen that only the end of a line has made.
data State = State {matrix, textMatrix :: Matrix, font :: Text, clips :: [Area], elements :: [Tag], softened :: [Bool]}

data Mark = AGlyph Glyph | ARule Rule | APicture Picture

page :: Element -> [Element] -> Page
page header elements = Page{number, width = right - left, height, glyphs = [g | AGlyph g <- marks], rules = [r | ARule r <- marks], pictures = [p | APicture p <- marks]}
  where
    marks = go State{matrix = identity, textMatrix = identity, font = "", clips = [], elements = [], softened = []} elements
    identity = Matrix 1 0 0 1 0 0
    number = maybe 0 round (attribute "number" header >>= decimal)
    (left, bottom, right, top) = case maybe [] decimals (attribute "mediabox" header) of
        [a, b, c, d] -> (a, b, c, d)
        _ -> (0, 0, 612, 792) -- letter, which PDF readers take when there is none
    height = top - bottom
    go _ [] = []
    go state (e : rest) = case e.tag of
        "g" -> [AGlyph g{unicode = g.unicode <> continuation rest} | Just g <- [glyph state e]] <> go state rest
        "span" -> go state{font = Text.takeWhileEnd (/= '+') (decoded (get "font")), textMatrix = matrixOf "trm" e} rest
        tag
            | tag == "/structure" -> go state{elements = drop 1 state.elements} rest
            | tag == "/metatext" -> go state{softened = drop 1 state.softened} rest
            | "/" `ByteString.isPrefixOf` tag -> go state rest
            | tag == "structure" -> go state{elements = tagOf e : state.elements} rest
            | tag == "metatext" -> go state{softened = (decoded (get "txt") == "\xad") : state.softened} rest
            | tag `elem` ["fill_text", "stroke_text", "clip_text", "ignore_text"] -> go state{matrix = matrixOf "transform" e} rest
            | tag `elem` ["fill_path", "stroke_path", "clip_path", "clip_stroke_path"] ->
                let (inside, after) = break ((== "/" <> tag) . (.tag)) rest
                    path = pathOf (matrixOf "transform" e) inside
                    bent = any ((== "curveto") . (.tag)) inside || or (zipWith slanted path (drop 1 path))
                 in if "clip" `ByteString.isPrefixOf` tag
                        then go state{clips = fromMaybe everything (areaOf path) : state.clips} after
                        else [drawn state e.order bent area | not invisible, Just area <- [shown state =<< areaOf path]] <> go state after
            | tag `elem` ["fill_image", "fill_shade", "fill_image_mask"] -> [APicture Picture{order = e.order, area, form = Image, clip = outermost state} | Just area <- [shown state unitSquare]] <> go state rest
            | tag == "clip_image_mask" -> go state{clips = unitSquare : state.clips} rest
            | tag == "pop_clip/" -> go state{clips = drop 1 state.clips} rest
            | otherwise -> go state rest
      where
        get key = fromMaybe "" (attribute key e)
        everything = Area 0 0 (right - left) height
        unitSquare = fromMaybe everything (areaOf (map (place (matrixOf "transform" e)) [(0, 0), (1, 0), (0, 1), (1, 1)]))
        invisible = get "alpha" == "0" || e.tag == "fill_path" && all (== 1) (decimals (get "color")) && get "colorspace" `elem` ["DeviceGray", "DeviceRGB"]
    -- a role map can make a Div of a heading, whose own name says more
    tagOf e = Tag{index = maybe 0 round (attribute "idx" e >>= decimal), name = decoded (fromMaybe "" (List.find isHeading (attribute "raw" e) <|> attribute "standard" e))}
    isHeading name = name `elem` ["H1", "H2", "H3", "H4", "H5", "H6"]
    -- mutool gives the characters of a ligature after the first as glyphs without a name or a width
    continuation (e : rest) | e.tag == "g", Nothing <- attribute "glyph" e, Just more <- attribute "unicode" e, (attribute "adv" e >>= decimal) == Just 0 = unescaped (decoded more) <> continuation rest
    continuation _ = ""
    place matrix point = let (x, y) = apply matrix point in (x, height - y)
    pathOf matrix inside = [place matrix (x, y) | e <- inside, (kx, ky) <- [("x", "y"), ("x1", "y1"), ("x2", "y2"), ("x3", "y3")], Just x <- [attribute kx e >>= decimal], Just y <- [attribute ky e >>= decimal]]
    areaOf points = fmap (\some -> hull (fmap (\(x, y) -> Area x y x y) some)) (NonEmpty.nonEmpty points)
    slanted (x, y) (x', y') = abs (x - x') > 1 && abs (y - y') > 1
    shown state area = foldM common area state.clips
    outermost state = NonEmpty.last <$> NonEmpty.nonEmpty state.clips
    drawn state order bent area
        -- TeX's rules are 0.4 pt, and booktabs' 0.8 pt, but one may be scaled with its page
        | not bent, area.top - area.bottom < 1.5, area.right - area.left > 1.5 = ARule Rule{order, left = area.left, right = area.right, y = (area.top + area.bottom) / 2, thickness = area.top - area.bottom, clip = outermost state}
        | otherwise = APicture Picture{order, area, form = if bent then Bent else Straight, clip = outermost state}
    glyph state e
        | Nothing <- attribute "glyph" e, advance == 0 = Nothing
        | otherwise = Just Glyph{order = e.order, font = state.font, name = maybe "" decoded (attribute "glyph" e), unicode = if or (take 1 state.softened) then "\xad" else maybe "" (unescaped . decoded) (attribute "unicode" e), x, y, size, advance = advance * size, level, clip = outermost state, within = state.elements}
      where
        decimalOf key = fromMaybe 0 (attribute key e >>= decimal)
        advance = decimalOf "adv"
        (x, y) = place state.matrix (decimalOf "x", decimalOf "y")
        Matrix a b _ d _ _ = state.textMatrix
        Matrix ma mb mc md _ _ = state.matrix
        (alongX, alongY) = (a * ma + b * mc, a * mb + b * md)
        size = if a == 0 && b == 0 then abs (d * md) else sqrt (alongX * alongX + alongY * alongY)
        level = alongX > 0 && abs alongY < 0.01 * alongX

matrixOf :: ByteString -> Element -> Matrix
matrixOf key e = case maybe [] decimals (attribute key e) of
    [a, b, c, d, x, y] -> Matrix a b c d x y
    [a, b, c, d] -> Matrix a b c d 0 0
    _ -> Matrix 1 0 0 1 0 0

attribute :: ByteString -> Element -> Maybe ByteString
attribute key e = lookup key e.attributes

decoded :: ByteString -> Text
decoded = Text.decodeUtf8Lenient

decimals :: ByteString -> [Double]
decimals = mapMaybe decimal . ByteString.words

-- | A number as C prints it, which may begin with the point.
decimal :: ByteString -> Maybe Double
decimal text = case ByteString.stripPrefix "-" text of
    Just positive -> negate <$> decimal positive
    Nothing
        -- a double holds all whole numbers of 15 digits, and the powers of ten up to the 22nd
        | ByteString.null rest, digits > 0, digits <= 15 -> Just (fromIntegral (whole * 10 ^ places + part) / 10 ^ places)
        | otherwise -> either (const Nothing) (Just . fst) (Read.double (decoded (if "." `ByteString.isPrefixOf` text then "0" <> text else text)))
  where
    (whole, afterWhole) = digitsOf text
    (part, rest) = maybe (0, afterWhole) digitsOf (ByteString.stripPrefix "." afterWhole)
    digits = ByteString.length text - ByteString.length rest
    places = max 0 (ByteString.length afterWhole - ByteString.length rest - 1)
    digitsOf t = fromMaybe (0 :: Int, t) (ByteString.readInt =<< if startsDigit t then Just t else Nothing)
    startsDigit = maybe False (isDigit . fst) . ByteString.uncons

unescaped :: Text -> Text
unescaped text = case Text.breakOn "&" text of
    (before, "") -> before
    (before, entity) ->
        let (name, after) = Text.breakOn ";" (Text.drop 1 entity)
         in before <> meaning name <> unescaped (Text.drop 1 after)
  where
    meaning name = case name of
        "amp" -> "&"
        "lt" -> "<"
        "gt" -> ">"
        "quot" -> "\""
        "apos" -> "'"
        _ | Just digits <- Text.stripPrefix "#x" name, Text.all isHexDigit digits -> character (Text.foldl' (\sum' digit -> sum' * 16 + digitToInt digit) 0 digits)
        _ | Just digits <- Text.stripPrefix "#" name, Right (code, _) <- Read.decimal digits -> character code
        _ -> ""
    character code = if code > 0 && code < 0x110000 then Text.singleton (toEnum code) else ""
