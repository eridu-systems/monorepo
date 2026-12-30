-- | Keys as text: @barley\<Return>@ is six letters and a key, and @\<Ctrl-a>@ a key with another held.
module Merkavah.Computer.Keys (Key (..), Modifier (..), Stroke (..), strokes) where

import Data.List qualified as List
import Data.Text (Text)
import Data.Text qualified as Text

data Key = Character Char | Return | Tab | Escape | BackSpace | Delete | Insert | ArrowUp | ArrowDown | ArrowLeft | ArrowRight | Home | End | PageUp | PageDown | F Int
    deriving (Eq, Show)

data Modifier = Ctrl | Alt | Shift | Super
    deriving (Eq, Show, Enum, Bounded)

-- | A key, and what is held with it.
data Stroke = Stroke {held :: [Modifier], key :: Key}
    deriving (Eq, Show)

-- | The keys that the text says, or the one that there isn't.
strokes :: Text -> Either Text [Stroke]
strokes text = case Text.uncons text of
    Nothing -> Right []
    Just ('<', rest)
        | (inside, after) <- Text.breakOn ">" rest
        , not (Text.null after)
        , not (Text.null inside)
        , not (Text.any (`elem` (" <" :: String)) inside) ->
            (:) <$> stroke inside <*> strokes (Text.drop 1 after)
    Just (character, rest) -> (Stroke [] (typed character) :) <$> strokes rest

typed :: Char -> Key
typed = \case
    '\n' -> Return
    '\t' -> Tab
    character -> Character character

stroke :: Text -> Either Text Stroke
stroke inside = maybe (Left unknown) Right (go [] inside)
  where
    go held text = case List.find ((`Text.isPrefixOf` Text.toLower text) . prefix) [minBound ..] of
        Just modifier | Text.length text > Text.length (prefix modifier) -> go (held <> [modifier]) (Text.drop (Text.length (prefix modifier)) text)
        _ -> Stroke held <$> keyOf text
    prefix modifier = Text.toLower (Text.pack (show modifier)) <> "-"
    keyOf text = case Text.unpack text of
        [character] -> Just (Character character)
        _ -> List.lookup (Text.toLower text) names
    names = [("return", Return), ("enter", Return), ("tab", Tab), ("escape", Escape), ("esc", Escape), ("backspace", BackSpace), ("delete", Delete), ("insert", Insert), ("up", ArrowUp), ("down", ArrowDown), ("left", ArrowLeft), ("right", ArrowRight), ("home", Home), ("end", End), ("pageup", PageUp), ("pagedown", PageDown), ("space", Character ' '), ("lt", Character '<')] <> [("f" <> Text.pack (show number), F number) | number <- [1 .. 12]]
    unknown = "there is no key <" <> inside <> ">: write them as <Return>, <Tab>, <Escape>, <BackSpace>, <PageDown>, <F5>, <Ctrl-a>, <Shift-Tab>, and < itself as <lt>"
