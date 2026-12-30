-- | LaTeX as text.
module Merkavah.Viewing.PDF.Internal.LaTeX (join, plain, accents, script, nested, displayed, inline, fraction, large) where

import Data.Char (isAlpha, isAscii)
import Data.Text (Text)
import Data.Text qualified as Text

-- | Puts the parts of a formula next to each other, with spaces where TeX or a reader needs them.
join :: [Text] -> Text
join = foldr after "" . filter (not . Text.null)
  where
    after a b
        | Text.null b = a
        | endsInCommand a && Text.any isAlpha (Text.take 1 b) || any (`Text.isPrefixOf` b) relations || any (`Text.isSuffixOf` a) relations || "," `Text.isSuffixOf` a = a <> " " <> b
        | otherwise = a <> b
    endsInCommand a = let before = Text.dropWhileEnd (\c -> isAlpha c && isAscii c) a in Text.length before < Text.length a && "\\" `Text.isSuffixOf` before
    relations = ["=", "+", "<", ">", "\\in", "\\to", "\\subset", "\\subseteq", "\\le", "\\ge", "\\cup", "\\cap", "\\setminus", "\\equiv", "\\approx", "\\Rightarrow", "\\sim", "\\mapsto", "\\pm", "\\mp"]

-- | Characters of text in a formula.
plain :: Text -> Text
plain = Text.concatMap \case
    c | c `elem` ("#$%&_{}" :: String) -> "\\" <> Text.singleton c
    '\\' -> "\\backslash "
    '~' -> "\\sim "
    '^' -> "\\hat{\\ }"
    '\x2019' -> "'"
    '\x2013' -> "\\text{--}"
    '\x2014' -> "\\text{---}"
    c
        | isAscii c -> Text.singleton c
        | otherwise -> "\\text{" <> Text.singleton c <> "}"

-- | The combining characters of TeX's accents.
accents :: [(Char, Text)]
accents = [('\x304', "\\bar"), ('\x302', "\\hat"), ('\x303', "\\tilde"), ('\x307', "\\dot"), ('\x308', "\\ddot"), ('\x30c', "\\check"), ('\x306', "\\breve"), ('\x301', "\\acute"), ('\x300', "\\grave"), ('\x30a', "\\mathring"), ('\x335', "\\l")]

-- TeX has other sizes in displays than in text. What has the one or the other keeps a mark of it until its place is known.
display, text, big :: Char
display = '\xe000'
text = '\xe001'
big = '\xe002'

-- | A fraction, and whether it has the size of displays.
fraction :: Bool -> Text -> Text -> Text
fraction isDisplay above below = "\\" <> Text.singleton (if isDisplay then display else text) <> "frac{" <> nested above <> "}{" <> nested below <> "}"

-- | An operator in the size of displays.
large :: Text -> Text
large operator = Text.singleton big <> operator

-- | A part of a formula in which TeX's style is that of text, or of scripts.
nested :: Text -> Text
nested = Text.concatMap \c -> if c == display then "d" else if c == text then "" else if c == big then "\\displaystyle" else Text.singleton c

-- | A whole formula that is a display.
displayed :: Text -> Text
displayed = Text.concatMap \c -> if c == display then "" else if c == text then "t" else if c == big then "" else Text.singleton c

-- | A whole formula in a line of text.
inline :: Text -> Text
inline latex
    | Text.any (== big) latex = "\\displaystyle " <> displayed latex
    | otherwise = nested latex

-- | A script, whose rows have its size.
script :: Text -> Text
script latex = case Text.stripPrefix "\\begin{matrix}" latex >>= Text.stripSuffix "\\end{matrix}" of
    Just rows | not (Text.any (== '&') rows), not ("\\begin" `Text.isInfixOf` rows) -> "\\substack{" <> nested rows <> "}"
    _ -> nested latex
