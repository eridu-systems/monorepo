-- | Keys as Chromium's DevTools protocol has them.
module Merkavah.Computer.Browser.Keys (event) where

import Data.Aeson ((.=))
import Data.Aeson.Types qualified as Aeson.Types
import Data.Char qualified as Char
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Computer.Keys (Key (..), Modifier (..), Stroke (..))

-- | The parameters of @Input.dispatchKeyEvent@ for a key. It has a text if it writes one.
event :: Stroke -> [Aeson.Types.Pair]
event (Stroke held key) = ["modifiers" .= sum (map bit held), "key" .= name, "code" .= code, "windowsVirtualKeyCode" .= number] <> ["text" .= written | not (Text.null written), all (== Shift) held] <> ["commands" .= [command] | Just command <- [commandOf]]
  where
    (name, code, number, written) = described key
    bit = \case
        Alt -> 1 :: Int
        Ctrl -> 2
        Super -> 4
        Shift -> 8
    -- What a desktop makes of these keys, which a Chromium without one doesn't.
    commandOf = case (held, key) of
        ([Ctrl], Character 'a') -> Just ("selectAll" :: Text)
        ([Ctrl], Character 'c') -> Just "copy"
        ([Ctrl], Character 'x') -> Just "cut"
        ([Ctrl], Character 'v') -> Just "paste"
        ([Ctrl], Character 'z') -> Just "undo"
        _ -> Nothing

-- | A key's name, its place on a keyboard, its number, and what it writes.
described :: Key -> (Text, Text, Int, Text)
described = \case
    Character ' ' -> (" ", "Space", 32, " ")
    Character character
        | Char.isAscii character, Char.isLetter character -> (one, "Key" <> Text.toUpper one, Char.ord (Char.toUpper character), one)
        | Char.isAscii character, Char.isDigit character -> (one, "Digit" <> one, Char.ord character, one)
        | otherwise -> (one, "", 0, one)
      where
        one = Text.singleton character
    Return -> ("Enter", "Enter", 13, "\r")
    Tab -> silent "Tab" 9
    Escape -> silent "Escape" 27
    BackSpace -> silent "Backspace" 8
    Delete -> silent "Delete" 46
    Insert -> silent "Insert" 45
    ArrowUp -> silent "ArrowUp" 38
    ArrowDown -> silent "ArrowDown" 40
    ArrowLeft -> silent "ArrowLeft" 37
    ArrowRight -> silent "ArrowRight" 39
    Home -> silent "Home" 36
    End -> silent "End" 35
    PageUp -> silent "PageUp" 33
    PageDown -> silent "PageDown" 34
    F index -> silent ("F" <> Text.pack (show index)) (111 + index)
  where
    silent name number = (name, name, number, "")
