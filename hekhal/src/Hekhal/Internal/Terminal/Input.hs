-- | What a terminal sends: keys, the mouse's wheel and answers to the questions asked of it at the start. Keys come in the old way of escape sequences or in the kitty keyboard protocol's, which tells presses from repeats and releases and has keys for the modifiers; the wheel comes in SGR's way.
module Hekhal.Internal.Terminal.Input (
    Phase (..),
    Report (..),
    parse,
) where

import Data.Bits (testBit, (.&.))
import Data.ByteString (ByteString)
import Data.Char (chr)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text.Encoding (decodeUtf8')
import Data.Word (Word8)

import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Text qualified as Text

import Dub.Key (Key (..), Modifier (..))

-- | Whether a key went down, repeated or came up.
data Phase = Press | Repeat | Release
    deriving (Eq, Show)

-- | What the terminal reports of a key or the mouse.
data Report
    = KeyReport Phase Key [Modifier]
    | -- | The wheel over a column and a row, by how many rows, down if positive.
      WheelReport Int Int Int
    | -- | The flags of the kitty keyboard protocol that are on, which a terminal that has it answers with.
      KeyboardFlags Int
    | -- | Whether the terminal has synchronized output.
      SynchronizedOutput Bool
    | -- | The terminal's answer to the primary device attributes request, which every terminal gives: the last of the answers.
      Attributes [Int]
    | -- | Whether the terminal took the image the kitty graphics protocol was asked to show.
      GraphicsReply Bool
    deriving (Eq, Show)

-- | The reports in the bytes, and the bytes of a sequence that isn't all there yet, to be parsed with those after them. A lone escape is left too: whether it is the Escape key or the start of a sequence is for the reader to say, by waiting.
parse :: ByteString -> ([Report], ByteString)
parse = go []
  where
    go found bytes = case step bytes of
        Nothing -> (reverse found, bytes)
        Just (reports, rest) -> go (reverse reports <> found) rest

step :: ByteString -> Maybe ([Report], ByteString)
step bytes =
    ByteString.uncons bytes >>= \case
        (0x1b, rest) -> escaped rest
        (byte, rest) -> plain byte rest

pressed :: Key -> [Modifier] -> [Report]
pressed key modifiers = [KeyReport Press key modifiers]

plain :: Word8 -> ByteString -> Maybe ([Report], ByteString)
plain byte rest
    | byte == 0x0d = done (pressed KEnter [])
    | byte == 0x09 = done (pressed KTab [])
    | byte == 0x0a = done (pressed (KChar 'j') [MCtrl])
    | byte == 0x08 || byte == 0x7f = done (pressed KBS [])
    | byte == 0 = done (pressed (KChar ' ') [MCtrl])
    | byte < 0x1b = done (pressed (KChar (chr (fromIntegral byte + 0x60))) [MCtrl])
    | byte < 0x20 = done (pressed (KChar (chr (fromIntegral byte + 0x40))) [MCtrl])
    | byte < 0x80 = done (pressed (KChar (chr (fromIntegral byte))) [])
    | otherwise = case byte of
        _ | byte >= 0xf0 -> character 4
        _ | byte >= 0xe0 -> character 3
        _ | byte >= 0xc0 -> character 2
        _ -> done (pressed (KChar '\xFFFD') [])
  where
    done reports = Just (reports, rest)
    character n
        | ByteString.length rest < n - 1 = Nothing
        | otherwise = case decodeUtf8' (ByteString.cons byte (ByteString.take (n - 1) rest)) of
            Right text | Just c <- listToMaybe (Text.unpack text) -> Just (pressed (KChar c) [], ByteString.drop (n - 1) rest)
            _ -> done (pressed (KChar '\xFFFD') [])

escaped :: ByteString -> Maybe ([Report], ByteString)
escaped bytes =
    ByteString.uncons bytes >>= \case
        (0x5b, rest) -> sequenceOf rest
        (0x4f, rest) -> ByteString.uncons rest >>= \(final, after) -> Just (functionKey final, after)
        (0x5f, rest) -> applicationCommand rest
        _ -> fmap (\(reports, rest) -> (map withAlt reports, rest)) (step bytes)
  where
    withAlt = \case
        KeyReport phase key modifiers -> KeyReport phase key (modifiers <> [MAlt | MAlt `notElem` modifiers])
        other -> other
    functionKey final = case final of
        0x41 -> pressed KUp []
        0x42 -> pressed KDown []
        0x43 -> pressed KRight []
        0x44 -> pressed KLeft []
        0x48 -> pressed KHome []
        0x46 -> pressed KEnd []
        _ | final >= 0x50 && final <= 0x53 -> pressed (KFunction (fromIntegral final - 0x4f)) []
        _ -> []

applicationCommand :: ByteString -> Maybe ([Report], ByteString)
applicationCommand bytes = case ByteString.breakSubstring "\ESC\\" bytes of
    (_, rest) | ByteString.null rest -> Nothing
    (body, rest) -> Just ([GraphicsReply (Char8.pack "OK" `ByteString.isPrefixOf` payload) | Just ('G', inside) <- [Char8.uncons body], let payload = ByteString.drop 1 (Char8.dropWhile (/= ';') inside)], ByteString.drop 2 rest)

sequenceOf :: ByteString -> Maybe ([Report], ByteString)
sequenceOf bytes = case ByteString.uncons after of
    Nothing -> Nothing
    Just (final, rest) -> Just (interpret marker (fields parameters) intermediate final, rest)
  where
    (parameterBytes, afterParameters) = ByteString.span (\w -> w >= 0x30 && w <= 0x3f) bytes
    (intermediate, after) = ByteString.span (\w -> w >= 0x20 && w <= 0x2f) afterParameters
    (marker, parameters) = case ByteString.uncons parameterBytes of
        Just (m, rest) | m >= 0x3c -> (Just m, rest)
        _ -> (Nothing, parameterBytes)

fields :: ByteString -> [[Maybe Int]]
fields = map (map number . Char8.split ':') . Char8.split ';'
  where
    number digits = fst <$> Char8.readInt digits

at :: [[Maybe Int]] -> Int -> Int -> Maybe Int
at parameters i j = case drop i parameters of
    field : _ -> case drop j field of
        Just n : _ -> Just n
        _ -> Nothing
    [] -> Nothing

interpret :: Maybe Word8 -> [[Maybe Int]] -> ByteString -> Word8 -> [Report]
interpret marker parameters intermediate final = case (fmap (chr . fromIntegral) marker, Char8.unpack intermediate, chr (fromIntegral final)) of
    (Just '<', _, 'M') | Just button <- at parameters 0 0, button .&. 64 /= 0 -> [WheelReport (column - 1) (row - 1) (if testBit button 0 then wheelRows else negate wheelRows)]
    (Just '?', _, 'u') -> [KeyboardFlags (fromMaybe 0 (at parameters 0 0))]
    (Just '?', _, 'c') -> [Attributes (mapMaybe id (concat parameters))]
    (Just '?', "$", 'y') | Just 2026 <- at parameters 0 0 -> [SynchronizedOutput (at parameters 1 0 `elem` [Just 1, Just 2])]
    (Nothing, _, 'u') -> kitty
    (Nothing, _, 'Z') -> [KeyReport (phase) KBackTab []]
    (Nothing, _, c) | Just key <- lookup c [('A', KUp), ('B', KDown), ('C', KRight), ('D', KLeft), ('H', KHome), ('F', KEnd)] -> keyed key
    (Nothing, _, c) | Just n <- lookup c [('P', 1), ('Q', 2), ('S', 4)] -> keyed (KFunction n)
    (Nothing, _, '~') | Just key <- at parameters 0 0 >>= (`lookup` tildeKeys) -> keyed key
    _ -> []
  where
    column = fromMaybe 1 (at parameters 1 0)
    row = fromMaybe 1 (at parameters 2 0)
    wheelRows = 3
    modifiers = decodeModifiers (fromMaybe 1 (at parameters 1 0) - 1)
    phase = case at parameters 1 1 of
        Just 2 -> Repeat
        Just 3 -> Release
        _ -> Press
    keyed key = [KeyReport phase key modifiers]
    tildeKeys = [(1, KHome), (2, KInsert), (3, KDel), (4, KEnd), (5, KPageUp), (6, KPageDown), (7, KHome), (8, KEnd)] <> [(n, KFunction f) | (n, f) <- zip [11 .. 15] [1 ..] <> zip [17 .. 21] [6 ..] <> [(23, 11), (24, 12)]]
    kitty = case at parameters 0 0 of
        Nothing -> []
        Just code ->
            let typedText = [chr c | Just c <- concat (drop 2 (take 3 parameters))]
                base = case code of
                    27 -> KEsc
                    13 -> KEnter
                    9 -> KTab
                    127 -> KBS
                    _ | Just m <- lookup code modifierKeys -> KModifier m
                    _ -> KChar (chr code)
             in case (typedText, base, modifiers) of
                    (c : _, _, _) | phase /= Release -> [KeyReport phase (KChar c) (filter (/= MShift) modifiers)]
                    (_, KTab, mods) | MShift `elem` mods -> [KeyReport phase KBackTab (filter (/= MShift) mods)]
                    _ -> [KeyReport phase base modifiers]
    modifierKeys = [(57441, MShift), (57442, MCtrl), (57443, MAlt), (57444, MSuper), (57447, MShift), (57448, MCtrl), (57449, MAlt), (57450, MSuper)]

decodeModifiers :: Int -> [Modifier]
decodeModifiers mask = [m | (bit, m) <- [(0, MShift), (2, MCtrl), (1, MAlt), (3, MSuper)], testBit (mask .&. 0xf) bit]
