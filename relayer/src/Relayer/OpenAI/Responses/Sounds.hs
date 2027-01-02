-- | The sounds of a conversation, as many as OpenAI takes: 20 minutes each, and 64 MiB of them decoded in a request.
--
-- Meant to be imported qualified, as @Sounds@.
module Relayer.OpenAI.Responses.Sounds (
    fitted,
) where

import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Traversable qualified as Traversable
import Relayer.Messages qualified as Messages

-- | The conversation with a line of text for each sound that is too long or has no room. When the room is used up, the oldest go until half of it is free, as each change of the history costs its prompt cache.
fitted :: [Messages.Message] -> [Messages.Message]
fitted messages = snd (eachSound fit 0 messages)
  where
    (heard, _) = eachSound (\before sound -> (hear (decodedSize sound) before, sound)) (Heard 0 []) messages
    fit index sound
        | decodedSize sound > longest = (index + 1, Messages.TextBlock "[a sound was left out: it is longer than 20 minutes]")
        | index < heard.dropped = (index + 1, Messages.TextBlock "[an earlier sound was left out: there is no more room for it]")
        | otherwise = (index + 1, sound)

eachSound :: (state -> Messages.Block -> (state, Messages.Block)) -> state -> [Messages.Message] -> (state, [Messages.Message])
eachSound change = Traversable.mapAccumL \state message -> (\content -> message{Messages.content}) <$> blocks state message.content
  where
    blocks = Traversable.mapAccumL \state -> \case
        Messages.ToolResultBlock{callID, output, status} -> (\changed -> Messages.ToolResultBlock{callID, output = changed, status}) <$> blocks state output
        sound@Messages.FileBlock{mediaType} | "audio/" `Text.isPrefixOf` mediaType -> change state sound
        block -> (state, block)

-- | How many of the oldest sounds have no room, and the sizes of the others, oldest first.
data Heard = Heard {dropped :: Int, sizes :: [Int]}

hear :: Int -> Heard -> Heard
hear size earlier
    | sum sizes > room = Heard{dropped = earlier.dropped + length sizes - length kept, sizes = kept}
    | otherwise = earlier{sizes}
  where
    sizes = earlier.sizes <> [if size > longest then 0 else size]
    kept = until (\left -> length left == 1 || sum left <= room `div` 2) (drop 1) sizes

room, longest :: Int
room = 64 * 1024 * 1024
longest = 20 * 60 * 48000

-- | The bytes of a sound as OpenAI decodes it: 24000 samples a second, of two bytes. A page of Ogg Opus has the time at its end in units of a 48000th of a second, which is the same number. A sound in another format counts as the longest.
decodedSize :: Messages.Block -> Int
decodedSize = \case
    Messages.FileBlock{base64}
        | Right bytes <- Encoding.convertFromBase Encoding.Base64 (Text.Encoding.encodeUtf8 base64)
        , "OpusHead" `ByteString.isInfixOf` ByteString.take 100 bytes
        , ends@(_ : _) <- filter (> 0) (pageEnds bytes) ->
            maximum ends
    _ -> longest

pageEnds :: ByteString -> [Int]
pageEnds bytes = case ByteString.breakSubstring "OggS" bytes of
    (_, page)
        | ByteString.null page -> []
        | otherwise -> ByteString.foldr (\byte higher -> higher * 256 + fromIntegral byte) 0 (ByteString.take 8 (ByteString.drop 6 page)) : pageEnds (ByteString.drop 4 page)
