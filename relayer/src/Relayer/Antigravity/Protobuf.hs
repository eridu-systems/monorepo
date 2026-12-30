-- | The protobuf wire format, as far as writing and reading the messages of an Antigravity conversation needs it. That is varints and length-delimited fields, whose fields are named by number alone, as the CLI's schema isn't published.
--
-- Meant to be imported qualified, as @Protobuf@.
module Relayer.Antigravity.Protobuf (
    Field (..),
    text,
    encode,
    bytesOf,
    varintsOf,
) where

import Data.Bits qualified as Bits
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Word qualified as Word

-- | A field of a protobuf message.
data Field
    = Varint Word.Word64 Word.Word64
    | Bytes Word.Word64 ByteString.ByteString
    | Message Word.Word64 [Field]

-- | A string field.
text :: Word.Word64 -> Text.Text -> Field
text number = Bytes number . Text.Encoding.encodeUtf8

-- | The fields as a message.
encode :: [Field] -> ByteString.ByteString
encode = ByteString.Lazy.toStrict . Builder.toLazyByteString . foldMap field

field :: Field -> Builder.Builder
field = \case
    Varint number value -> key number 0 <> varint value
    Bytes number bytes -> key number 2 <> varint (fromIntegral (ByteString.length bytes)) <> Builder.byteString bytes
    Message number fields -> field (Bytes number (encode fields))
  where
    key number wireType = varint (Bits.shiftL number 3 Bits..|. wireType)

varint :: Word.Word64 -> Builder.Builder
varint value
    | value < 0x80 = Builder.word8 (fromIntegral value)
    | otherwise = Builder.word8 (fromIntegral (value Bits..&. 0x7f) Bits..|. 0x80) <> varint (Bits.shiftR value 7)

-- | The values of the message's strings, bytes and messages with that field number, in order. What follows a malformed field is left out.
bytesOf :: Word.Word64 -> ByteString.ByteString -> [ByteString.ByteString]
bytesOf number message = [bytes | (field', Right bytes) <- values message, field' == number]

-- | The values of the message's varints with that field number, as 'bytesOf'.
varintsOf :: Word.Word64 -> ByteString.ByteString -> [Word.Word64]
varintsOf number message = [value | (field', Left value) <- values message, field' == number]

values :: ByteString.ByteString -> [(Word.Word64, Either Word.Word64 ByteString.ByteString)]
values message = case readVarint message of
    Nothing -> []
    Just (key, rest) -> case key Bits..&. 7 of
        0 | Just (value, following) <- readVarint rest -> (number, Left value) : values following
        1 -> values (ByteString.drop 8 rest)
        2
            | Just (size, following) <- readVarint rest
            , size <= fromIntegral (ByteString.length following)
            , (value, later) <- ByteString.splitAt (fromIntegral size) following ->
                (number, Right value) : values later
        5 -> values (ByteString.drop 4 rest)
        _ -> []
      where
        number = Bits.shiftR key 3

readVarint :: ByteString.ByteString -> Maybe (Word.Word64, ByteString.ByteString)
readVarint bytes = do
    (byte, rest) <- ByteString.uncons bytes
    let low = fromIntegral (byte Bits..&. 0x7f)
    if byte < 0x80
        then pure (low, rest)
        else (\(high, following) -> (low Bits..|. Bits.shiftL high 7, following)) <$> readVarint rest
