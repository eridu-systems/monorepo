{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}

-- | What each glyph is, by the table that @pdf-measure symbols@ has TeX make, or else by its character.
module Merkavah.Viewing.PDF.Internal.Symbols (Meaning (..), Role (..), Style (..), Joined (..), Tall (..), Font (family, style, isMathematical, isTeX), fontOf, meaning, joined, piecesOf, textStyles) where

import Data.Char (isAlpha, isAscii, isDigit)
import Data.FileEmbed (embedFile)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Read qualified as Read
import Merkavah.Viewing.PDF.Internal.Trace (Glyph (..))

-- | The LaTeX of a glyph, and where it stands: its origin above its formula's baseline, its top above that and its bottom below it, in ems.
data Meaning = Meaning {latex :: Text, role :: Role, rise, height, depth :: Double}
    deriving stock (Show)

data Role
    = -- | of a font for text, whose characters are the @latex@ as they are
      Letter Style
    | Symbol
    | -- | a big operator, such as a sum
      Operator
    | -- | a delimiter of a size of its own, which the @latex@ says
      Fence
    | -- | of a tall delimiter or a brace, which is made of several
      Piece
    | Accent
    | Radical
    deriving stock (Eq, Show)

data Style = Style {bold, italic, sans, smallCaps, typewriter :: Bool}
    deriving stock (Eq, Ord, Show)

-- | Glyphs that are one command together: each with how far it is from the first and above the baseline, in ems.
data Joined = Joined {parts :: [(Text, Text, Double, Double)], command :: Text}

-- | A font's name without its size, which it has in several. mutool cuts names at 31 characters, prefix and all.
familyOf :: Text -> Text
familyOf font = Text.toUpper (Text.filter (not . isDigit) (fromMaybe name (listToMaybe (mapMaybe (`Text.stripSuffix` name) ["-Regular", "-Regula", "-Regul", "-Regu", "-Reg", "-Re"]))))
  where
    -- the Latin Modern of MLModern is the same but for its weight
    name = let own = Text.takeWhileEnd (/= '_') font in fromMaybe own (("LM" <>) <$> Text.stripPrefix "MLM" own)

rows :: [[Text]]
rows = map (Text.splitOn "\t") (Text.lines (Text.decodeUtf8 $(embedFile "src/Merkavah/Viewing/PDF/symbols.tsv")))

-- | By the font's family, and then by the glyph's name.
glyphs :: Map Text (Map Text Meaning)
glyphs = byFont [((font, name), m) | "glyph" : font : name : described <- rows, Just m <- [entry described]]

entry :: [Text] -> Maybe Meaning
entry (command : rise : height : depth : _) = Just Meaning{latex = fromMaybe command sign, role, rise = number rise, height = number height, depth = number depth}
  where
    sign = Map.lookup command textSigns
    role
        | isJust sign = Letter Style{bold = False, italic = False, sans = False, smallCaps = False, typewriter = False}
        | any (`Text.isPrefixOf` command) ["\\big", "\\Big"] && not (command `Set.member` operators) = Fence
        | command `Set.member` operators = Operator
        | otherwise = Symbol
entry _ = Nothing

-- | The signs of text that TeX has in its fonts of mathematics.
textSigns :: Map Text Text
textSigns = Map.fromList [("\\mathsection", "\xa7"), ("\\mathparagraph", "\xb6")]

operators :: Set Text
operators = Set.fromList (map ("\\" <>) (Text.words "sum int oint iint iiint iiiint prod coprod bigcup bigcap bigsqcup biguplus bigvee bigwedge bigodot bigoplus bigotimes"))

number :: Text -> Double
number = either (const 0) fst . Read.signed Read.double

-- | The accents, radicals and pieces, which have no command that stands alone.
others :: Map Text (Map Text (Role, Text))
others =
    byFont
        ( [((font, name), (Piece, "")) | "pieces" : _ : _ : _ : font : names <- rows, name <- names]
            <> [((font, name), (Accent, command)) | ["accent", font, name, command] <- rows]
            <> [((font, name), (Radical, "")) | "radical" : font : name : _ <- rows]
        )

byFont :: [((Text, Text), a)] -> Map Text (Map Text a)
byFont known = Map.fromListWith Map.union [(font, Map.singleton name a) | ((font, name), a) <- known]

-- | The LaTeX of a character, by fonts whose glyphs have the names of what they are.
characters :: Map Char Text
characters = Map.fromListWith (\_ earlier -> earlier) [(character, latex) | "glyph" : font : _ : latex : _ : _ : _ : unicode : _ <- List.sortOn (take 1 . drop 1) rows, latex `Map.notMember` textSigns, not ("\\boldsymbol" `Text.isPrefixOf` latex), not (Text.isPrefixOf "\\big" (Text.toLower latex)), [character] <- [Text.unpack unicode], not (isAscii character || character >= '\x2010' && character < '\x2032'), font `elem` ["CMEX", "CMMI", "CMR", "CMSY", "LIBERTINUSTMATH", "MSAM", "MSBM", "STIXTWOMATH"]]

-- | The glyphs of joined commands, some of which are nothing alone, such as the dashes of @\\dashrightarrow@.
partial :: Set (Text, Text)
partial = Set.fromList [(font, name) | j <- joined, (font, name, _, _) <- j.parts]

-- | The bars of long arrows, where they are no minus.
bars :: Set (Text, Text)
bars = Set.fromList [(font, name) | Joined{parts = (font, name, _, _) : _, command = "\\longrightarrow"} <- joined]

joined :: [Joined]
joined = [Joined{parts, command} | "joined" : described <- rows, (parts, [command]) <- [partsOf described]]
  where
    partsOf (font : name : x : y : more@(_ : _)) = let (parts, rest) = partsOf more in ((font, name, number x, number y) : parts, rest)
    partsOf rest = ([], rest)

-- | A tall delimiter: how far it is above the origin of its highest piece, and below that of its lowest.
data Tall = Tall {delimiter :: Text, above, below :: Double}

-- | The delimiter that is made of these pieces of a font: of those that have them all, the one with the fewest others.
piecesOf :: Text -> [Text] -> Maybe Tall
piecesOf font names = case List.sortOn fst [(Set.size have, tall) | (tall, have) <- Map.findWithDefault [] font pieces, all (`Set.member` have) names] of
    (_, tall) : _ -> Just tall
    [] -> Nothing

pieces :: Map Text [(Tall, Set Text)]
pieces = Map.fromListWith (<>) [(font, [(Tall{delimiter, above = number above, below = number below}, Set.fromList names)]) | "pieces" : delimiter : above : below : font : names <- rows, delimiter `notElem` ["\\overbrace", "\\underbrace"]]

-- | What holds for all glyphs of a font, by its name.
data Font = Font {family :: Text, style :: Style, own :: Map Text Meaning, ownOthers :: Map Text (Role, Text), isTeX, isMathematical :: Bool}

fontOf :: Text -> Font
fontOf font = Font{family = name, style = styleOf font, own, ownOthers = Map.findWithDefault Map.empty name others, isTeX, isMathematical = isTeX || "MATH" `Text.isInfixOf` name}
  where
    own = Map.findWithDefault Map.empty name glyphs
    -- TeX has these in different fonts of any set for mathematics, and in none for text
    isTeX = any ((`elem` ["\\alpha", "\\in", "\\sum", "\\leqslant"]) . (.latex)) own || any (`Text.isPrefixOf` name) ["CMR", "CMBX", "CMTI", "CMSS", "CMTT", "SFRM", "LMROMAN"]
    name = familyOf font

-- | How the families look that are in the table, but are of text.
textStyles :: Map Text Style
textStyles = Map.fromList [(name, font.style) | name <- Map.keys glyphs, let font = fontOf name, not font.isTeX]

-- | What the glyph of the font is, or nothing for one without a name or a character that says so.
meaning :: Font -> Glyph -> Maybe Meaning
meaning Font{family = font, style, own, ownOthers} glyph
    | Just (role, latex) <- Map.lookup glyph.name ownOthers, not (role == Accent && isText) = Just (plain role latex)
    | glyph.name `elem` ["dotlessi", "dotlessj"], "CMMI" `notElem` [Text.take 4 font] = Just (plain (Letter style) (if glyph.name == "dotlessi" then "\x131" else "\x237"))
    | Just known <- Map.lookup glyph.name own = Just known
    | Just accent <- lookup glyph.name accentNames, not isText = Just (plain Accent accent)
    | isText, Just text <- written = Just (plain (Letter style) text)
    | not isNameless, Just known <- mapMaybeFirst character (Text.unpack (Text.filter (not . isVariation) glyph.unicode)) = Just (plain Symbol known)
    | Just text <- written, not isNameless = Just (plain (Letter style) text)
    | key `Set.member` bars = Just (plain Symbol "-")
    | key `Set.member` partial = Just (plain Piece "")
    | otherwise = Nothing
  where
    -- mutool says so which size of a delimiter it is
    isVariation c = c >= '\xfe00' && c <= '\xfe0f'
    key = (font, glyph.name)
    -- the names of mathabx's glyphs are those of letters at their places
    isNameless = "TEX-MATH" `Text.isPrefixOf` font
    isText = not isNameless && Text.any isAlpha glyph.unicode && Text.all isAscii glyph.unicode
    written = if Text.null glyph.unicode || Text.any (\c -> c == '\xfffd' || c < ' ' || c >= '\xe000' && c < '\xf900') glyph.unicode then Nothing else Just glyph.unicode
    character c = Map.lookup c characters
    mapMaybeFirst f = \case [c] -> f c; _ -> Nothing
    -- cmr10's letters are 0.43, 0.69 with an ascender, and 0.19 below the line with a descender; the brackets are 0.75 and 0.25
    plain role latex = Meaning{latex, role, rise = 0, height = if Text.all (`elem` ("acegmnopqrsuvwxyz.,:;" :: String)) latex then 0.43 else 0.7, depth = if Text.any (`elem` ("gjpqy,;()[]Q" :: String)) latex then 0.2 else 0}

accentNames :: [(Text, Text)]
accentNames = [("circumflex", "\\hat"), ("tilde", "\\tilde"), ("macron", "\\bar"), ("dieresis", "\\ddot"), ("dotaccent", "\\dot"), ("caron", "\\check"), ("breve", "\\breve"), ("acute", "\\acute"), ("grave", "\\grave"), ("ring", "\\mathring"), ("suppress", "\\l")]

styleOf :: Text -> Style
styleOf name =
    Style
        { bold = has ["BOLD", "MEDI", "CMBX", "SFBX", "SFBI", "CMB", "SFRB", "BLACK", "HEAVY", "-BD"] || linux ["TB", "TBI", "TZ"]
        , italic = has ["ITAL", "OBLI", "SLANT", "CMTI", "SFTI", "CMSL", "SFSL", "CMMI", "SFBI", "CMBXTI", "-IT"] || linux ["TI", "TBI"]
        , sans = has ["CMSS", "SFSS", "SFSX", "SANS", "SFSI", "HELV", "HEROS", "BIOLINUM", "ARIAL"]
        , smallCaps = has ["CAPS", "CMCSC", "SFCC", "-SC"]
        , typewriter = has ["MONO", "CMTT", "SFTT", "TXTT", "COURIER", "CODE", "XTT", "NIMBUSMON"]
        }
  where
    has = any (`Text.isInfixOf` Text.toUpper name)
    -- Linux Libertine and Biolinum, such as LinLibertineTB
    linux ends = has ["LINLIBERTINE", "LINBIOLINUM"] && any (`Text.isSuffixOf` Text.toUpper name) ends
