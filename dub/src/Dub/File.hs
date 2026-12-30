{-# LANGUAGE Trustworthy #-}

-- | What a file is to code, apart from where its bytes are: a hash that names them, a name that people read and a media type. "Merkavah.File" keeps the bytes.
module Dub.File (
    File (..),
    Hash,
    hashOf,
    hashFromHex,
    hashHex,
    fileURL,
    hashFromURL,
    MediaType,
    mediaTypeOf,
    mediaTypeText,
    octetStream,
) where

import Codec.CBOR.Decoding qualified as Decoding
import Codec.CBOR.Encoding qualified as Encoding
import Codec.Serialise qualified as Serialise
import Control.Applicative ((<|>))
import Crypto.Hash qualified as Hash
import Data.Aeson qualified as Aeson
import Data.ByteArray qualified as ByteArray
import Data.ByteArray.Encoding qualified as ByteArray.Encoding
import Data.ByteString qualified as ByteString
import Data.Char qualified as Char
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Network.HTTP.Media (MediaType)
import Network.HTTP.Media qualified as Media

-- | The SHA-256 of a file's bytes, which names the file wherever it is: written and shown as 64 hexadecimal digits.
newtype Hash = Hash (Hash.Digest Hash.SHA256)
    deriving (Eq, Ord)

instance Show Hash where
    show = Text.unpack . hashHex

instance Serialise.Serialise Hash where
    encode (Hash digest) = Encoding.encodeBytes (ByteArray.convert digest)
    decode = Serialise.decode >>= maybe (fail "a hash is 32 bytes") (pure . Hash) . Hash.digestFromByteString @Hash.SHA256 @ByteString.ByteString

instance Aeson.ToJSON Hash where
    toJSON = Aeson.toJSON . hashHex

instance Aeson.FromJSON Hash where
    parseJSON = Aeson.withText "Hash" (maybe (fail "a hash is 64 hexadecimal digits") pure . hashFromHex)

-- | The hash of the bytes.
hashOf :: ByteString.ByteString -> Hash
hashOf = Hash . Hash.hashWith Hash.SHA256

-- | The hash as 64 lower-case hexadecimal digits.
hashHex :: Hash -> Text.Text
hashHex (Hash digest) = Text.Encoding.decodeLatin1 (ByteArray.Encoding.convertToBase ByteArray.Encoding.Base16 digest)

-- | The hash that 64 hexadecimal digits write, if they do.
hashFromHex :: Text.Text -> Maybe Hash
hashFromHex digits
    | Text.length digits == 64 && Text.all Char.isHexDigit digits = case ByteArray.Encoding.convertFromBase ByteArray.Encoding.Base16 (Text.Encoding.encodeUtf8 digits) of
        Right bytes -> Hash <$> Hash.digestFromByteString (bytes :: ByteString.ByteString)
        Left _ -> Nothing
    | otherwise = Nothing

-- | The URL that Markdown has a file by: @file:@ and the hash.
fileURL :: Hash -> Text.Text
fileURL hash = "file:" <> hashHex hash

-- | The hash of the file that the URL is of, if it is one that 'fileURL' gives.
hashFromURL :: Text.Text -> Maybe Hash
hashFromURL url = Text.stripPrefix "file:" url >>= hashFromHex

-- | A file: its bytes by their hash, the name that people call it by (given, never taken from where it was read), and its media type. The same bytes under another name or type are another 'File' with the same hash, and the bytes are kept once.
data File = File {hash :: Hash, name :: Text.Text, mime :: MediaType}
    deriving (Eq, Show)

-- | The media type that the text writes, or 'octetStream' if it writes none.
mediaTypeOf :: Text.Text -> MediaType
mediaTypeOf = Maybe.fromMaybe octetStream . Media.parseAccept . Text.Encoding.encodeUtf8

-- | @application/octet-stream@: bytes of no known type.
octetStream :: MediaType
octetStream = "application" Media.// "octet-stream"

-- | The media type as text, as @image/png@.
mediaTypeText :: MediaType -> Text.Text
mediaTypeText = Text.Encoding.decodeUtf8 . Media.renderHeader

legacy :: FilePath -> Text.Text -> File
legacy path mime = File{hash = Maybe.fromMaybe (hashOf (Text.Encoding.encodeUtf8 spelled)) named, name = spelled, mime = mediaTypeOf mime}
  where
    spelled = Text.pack path
    (stem, extension) = Text.breakOn "." spelled
    named = if Text.null extension || Text.isPrefixOf "." extension then hashFromHex stem else Nothing

-- | A list of four (a tag, the hash, the name and the media type as text). An earlier runtime's file is a list of three (a tag, a path in the inbox and the media type), which is read as well: the path is the hash and an extension, if the file was saved by the inbox, and the name; a path that isn't one has the hash of the path itself, which no bytes have.
instance Serialise.Serialise File where
    encode File{hash, name, mime} = Encoding.encodeListLen 4 <> Encoding.encodeWord 0 <> Serialise.encode hash <> Encoding.encodeString name <> Encoding.encodeString (mediaTypeText mime)
    decode =
        Decoding.decodeListLen >>= \case
            3 -> Decoding.decodeWord >> (legacy <$> Serialise.decode <*> Decoding.decodeString)
            4 -> Decoding.decodeWord >> (File <$> Serialise.decode <*> Decoding.decodeString <*> (mediaTypeOf <$> Decoding.decodeString))
            count -> fail ("a file is a list of 3 or 4, not " <> show count)

-- | An object of the @hash@, the @name@ and the @mime@. An earlier runtime's, of a @path@ and a @mimeType@, is read as well, as the serialised form is.
instance Aeson.ToJSON File where
    toJSON File{hash, name, mime} = Aeson.object ["hash" Aeson..= hash, "name" Aeson..= name, "mime" Aeson..= mediaTypeText mime]

instance Aeson.FromJSON File where
    parseJSON = Aeson.withObject "File" \object ->
        (File <$> object Aeson..: "hash" <*> object Aeson..: "name" <*> (mediaTypeOf <$> object Aeson..: "mime"))
            <|> (legacy <$> object Aeson..: "path" <*> object Aeson..: "mimeType")
