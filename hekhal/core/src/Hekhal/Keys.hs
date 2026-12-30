-- | Key sequences as vi writes them: `gg`, `<C-s>`, `<Spc>a`, `<S-Tab>`, `<M-x>`. A literal string is a sequence (`IsString`), and a malformed one is an error that says what is wrong with it.
module Hekhal.Keys (
    Chord,
    chord,
    unchord,
    Keys (..),
    parseKeys,
    showKeys,
    showChord,
) where

import Data.Char (isDigit, toLower, toUpper)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text

import Dub.Key (Key (..), Modifier (..))

-- | A key with the modifiers held with it. Shift on a character is the capital (`<S-a>` is `A`), and Shift on Tab is back tab, as terminals report them.
data Chord = Chord Key (Set Modifier)
    deriving (Eq, Ord, Show)

-- | The chord of a key and its modifiers, as an input has them.
chord :: Key -> [Modifier] -> Chord
chord key modifiers = case key of
    KChar c | shifted -> Chord (KChar (toUpper c)) unshifted
    KTab | shifted -> Chord KBackTab unshifted
    _ -> Chord key held
  where
    held = Set.fromList modifiers
    shifted = Set.member MShift held
    unshifted = Set.delete MShift held

-- | The key and modifiers of a chord, as an input has them.
unchord :: Chord -> (Key, [Modifier])
unchord (Chord key modifiers) = (key, Set.toList modifiers)

-- | A sequence of chords, which is never empty.
newtype Keys = Keys (NonEmpty Chord)
    deriving (Eq, Ord, Show)

instance IsString Keys where
    fromString text = either (errorWithoutStackTrace . Text.unpack) id (parseKeys (Text.pack text))

names :: [(Text, Key)]
names =
    [ ("Spc", KChar ' ')
    , ("lt", KChar '<')
    , ("gt", KChar '>')
    , ("Esc", KEsc)
    , ("CR", KEnter)
    , ("Tab", KTab)
    , ("BS", KBS)
    , ("Del", KDel)
    , ("Up", KUp)
    , ("Down", KDown)
    , ("Left", KLeft)
    , ("Right", KRight)
    , ("Home", KHome)
    , ("End", KEnd)
    , ("PageUp", KPageUp)
    , ("PageDown", KPageDown)
    , ("Insert", KInsert)
    ]

byName :: Map Text Key
byName = Map.fromList [(Text.toLower name, key) | (name, key) <- names]

modifierLetters :: [(Modifier, Char)]
modifierLetters = [(MCtrl, 'C'), (MShift, 'S'), (MAlt, 'M'), (MSuper, 'D')]

-- | The sequence a string writes, or what is wrong with the string.
parseKeys :: Text -> Either Text Keys
parseKeys text = go (Text.unpack text) >>= maybe (Left (malformed "no keys")) (Right . Keys) . NonEmpty.nonEmpty
  where
    malformed why = "keys \"" <> text <> "\": " <> why
    go [] = Right []
    go ('<' : rest) = case break (== '>') rest of
        (_, []) -> Left (malformed "no > closes the <; write a literal one as <lt>")
        (inner, _ : after) -> (:) <$> angled (Text.pack inner) <*> go after
    go (c : rest) = (chord (KChar c) [] :) <$> go rest
    angled inner = case modified (Text.unpack inner) [] of
        (modifiers, name) | Just key <- keyNamed (Text.pack name) -> Right (chord key modifiers)
        _ -> Left (malformed ("<" <> inner <> "> is no key"))
    modified (letter : '-' : rest@(_ : _)) modifiers
        | Just modifier <- lookup (toLower letter) [(toLower l, m) | (m, l) <- modifierLetters] = modified rest (modifier : modifiers)
    modified name modifiers = (modifiers, name)

keyNamed :: Text -> Maybe Key
keyNamed name
    | [c] <- Text.unpack name = Just (KChar c)
    | Just key <- Map.lookup (Text.toLower name) byName = Just key
    | Just ('f' : digits) <- Just (Text.unpack (Text.toLower name)), not (null digits), all isDigit digits = Just (KFunction (read digits))
    | otherwise = Nothing

-- | The chord as it is written, which is how the status line shows it: `<Spc>`, `<C-s>`, `<S-Tab>`.
showChord :: Chord -> Text
showChord (Chord key modifiers) = case (key, Set.toList modifiers) of
    (KChar c, []) | c /= ' ' && c /= '<' && c /= '>' -> Text.singleton c
    _ -> "<" <> Text.concat [Text.pack [letter, '-'] | (modifier, letter) <- modifierLetters, modifier `elem` shown] <> keyName <> ">"
  where
    shown = if key == KBackTab then MShift : Set.toList modifiers else Set.toList modifiers
    keyName = case key of
        KBackTab -> "Tab"
        KFunction n -> Text.pack ('F' : show n)
        KChar c | Nothing <- nameOf -> Text.singleton c
        _ -> fromMaybe "?" nameOf
    nameOf = lookup key [(k, n) | (n, k) <- names]

-- | The sequence as it is written.
showKeys :: Keys -> Text
showKeys (Keys chords) = foldMap showChord chords
