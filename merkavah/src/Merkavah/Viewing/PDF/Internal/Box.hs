{-# LANGUAGE StrictData #-}

-- | Glyphs, and what is made of them, as TeX's boxes.
module Merkavah.Viewing.PDF.Internal.Box (Box (..), Kind (..), Origin (..), Part (..), ofGlyph, ofCharacter, ofRule, axisHeight, width, middle, around, unsized, sized, placedAt, asWord) where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Viewing.PDF.Internal.Symbols (Meaning (..), Style)
import Merkavah.Viewing.PDF.Internal.Symbols qualified as Symbols
import Merkavah.Viewing.PDF.Internal.Trace (Area (..), Glyph (..), Rule (..), hull)

data Box = Box
    { area :: Area
    , base :: Double
    -- ^ the height of its baseline
    , size :: Double
    -- ^ its font's
    , kind :: Kind
    , latex :: Text
    , marks :: [Int]
    -- ^ the orders of its glyphs, as TeX writes what the @latex@ says
    , doubtful :: Bool
    -- ^ whether something in it stands where TeX puts nothing
    }
    deriving stock (Show)

data Kind
    = -- | characters of a font for text, which the @latex@ has as they are
      Word Style
    | Sign Origin
    | -- | a big operator, and whether it has the size for displays
      Operator Bool
    | -- | a delimiter of a size of its own, and what it is without the size
      Fence Part Text
    | Accent
    | Radical
    | Piece Origin
    | Bar
    | -- | a fraction or a tall delimiter, centred on the axis, by which its @base@ is guessed
      Centred
    | Compound
    | -- | nobody knows what it is
      Unknown
    deriving stock (Eq, Show)

-- | A glyph's font and name, and where it is.
data Origin = Origin {font, name :: Text, x, y :: Double}
    deriving stock (Eq, Show)

data Part = Opening | Closing | Neither
    deriving stock (Eq, Show)

-- | How far TeX's axis, on which fractions and delimiters are centred, is above the baseline, in ems: font dimension 22 of cmsy10.
axisHeight :: Double
axisHeight = 0.25

width :: Box -> Double
width box = box.area.right - box.area.left

middle :: Box -> Double
middle box = (box.area.left + box.area.right) / 2

around :: NonEmpty Box -> Area
around = hull . NonEmpty.map (.area)

-- | A box as if its font had this size.
sized :: Double -> Box -> Box
sized size Box{area, base, kind, latex, marks, doubtful} = Box{area, base, size, kind, latex, marks, doubtful}

-- | A box as if its baseline were at this height.
placedAt :: Double -> Box -> Box
placedAt base Box{area, size, kind, latex, marks, doubtful} = Box{area, base, size, kind, latex, marks, doubtful}

-- | A sign that is a letter of text after all.
asWord :: Style -> Text -> Box -> Box
asWord style latex Box{area, base, size, marks, doubtful} = Box{area, base, size, kind = Word style, latex, marks, doubtful}

ofRule :: Rule -> Box
ofRule rule = Box{area = Area{left = rule.left, right = rule.right, bottom = rule.y - rule.thickness / 2, top = rule.y + rule.thickness / 2}, base = rule.y, size = 0, kind = Bar, latex = "", marks = [rule.order], doubtful = False}

ofGlyph :: Symbols.Font -> Glyph -> Box
ofGlyph font glyph = case Symbols.meaning font glyph of
    Nothing -> (box glyph.y 0.7 0){kind = Unknown, latex = "\\text{\xfffd}"}
    Just meaning ->
        let raised = glyph.y - meaning.rise * glyph.size
            placed = box raised meaning.height meaning.depth
         in case meaning.role of
                Symbols.Letter style -> placed{kind = Word style, latex = meaning.latex}
                -- cmex10's operators for text are at most 1.11 high, and those for displays at least 1.4
                Symbols.Operator -> placed{kind = Operator (meaning.height + meaning.depth > 1.25), latex = meaning.latex}
                Symbols.Fence -> let (part, delimiter) = unsized meaning.latex in placed{kind = Fence part delimiter, latex = fence part delimiter meaning.latex}
                Symbols.Accent -> (box glyph.y 0.7 0){kind = Accent, latex = meaning.latex}
                -- a radical hangs from its rule: that of cmsy10 is 0.04 high and 0.96 deep
                Symbols.Radical -> (box glyph.y 0.04 0.96){kind = Radical}
                Symbols.Piece -> (box glyph.y 0 0){kind = Piece origin}
                Symbols.Symbol
                    | meaning.latex == "\\surd" -> (box glyph.y 0.04 0.96){kind = Radical}
                    -- the origin of what is no operator is on the baseline of its formula
                    | otherwise -> (box glyph.y meaning.height meaning.depth){kind = Sign origin, latex = meaning.latex}
  where
    origin = Origin{font = font.family, name = glyph.name, x = glyph.x, y = glyph.y}
    box base height depth = Box{area = Area{left = glyph.x, right = glyph.x + glyph.advance, bottom = base - depth * glyph.size, top = base + height * glyph.size}, base, size = glyph.size, kind = Unknown, latex = "", marks = [glyph.order], doubtful = False}
    fence part delimiter latex =
        let sizeOf = Text.dropEnd (Text.length delimiter) latex
         in sizeOf <> (case part of Opening -> "l"; Closing -> "r"; Neither -> "") <> delimiter

-- | A glyph of plain text, whatever its font has it for.
ofCharacter :: Symbols.Font -> Glyph -> Box
ofCharacter font glyph = Box{area = Area{left = glyph.x, right = glyph.x + glyph.advance, bottom = glyph.y - 0.2 * glyph.size, top = glyph.y + 0.7 * glyph.size}, base = glyph.y, size = glyph.size, kind = Word font.style, latex, marks = [glyph.order], doubtful = False}
  where
    latex
        | Text.null glyph.unicode || Text.any (\c -> c < ' ' || c == '\xfffd') glyph.unicode = "\xfffd"
        -- Word has its bullets in Symbol and Wingdings, whose characters are private
        | Text.any (\c -> c >= '\xe000' && c < '\xf900') glyph.unicode = if any (`Text.isInfixOf` font.family) ["SYMBOL", "WINGDING"] then "\x2022" else "\xfffd"
        | otherwise = glyph.unicode

-- | A delimiter without its size, and on which side of a formula it stands.
unsized :: Text -> (Part, Text)
unsized latex = (part, delimiter)
  where
    delimiter = fromMaybe latex (listToMaybe (mapMaybe (`Text.stripPrefix` latex) ["\\bigg", "\\Bigg", "\\big", "\\Big"]))
    part
        | delimiter `elem` ["(", "[", "\\{", "\\langle", "\\lfloor", "\\lceil", "\\llbracket", "\\lgroup", "\\lbrace"] = Opening
        | delimiter `elem` [")", "]", "\\}", "\\rangle", "\\rfloor", "\\rceil", "\\rrbracket", "\\rgroup", "\\rbrace"] = Closing
        | otherwise = Neither
