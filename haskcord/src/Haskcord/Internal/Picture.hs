-- | The files of messages.
module Haskcord.Internal.Picture (fetchFile, download) where

import Control.Exception qualified as Exception
import Data.ByteString qualified as ByteString
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Haskcord.Internal.Object
import Haskcord.Internal.Rest (Failure (..))
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.TLS qualified as HTTP.TLS
import Network.HTTP.Types qualified as HTTP.Types
import System.Timeout qualified as Timeout

-- | The media type and bytes of the attachment: the file itself, or Discord's copy in WebP, which keeps each pixel of a PNG, and for which it scales a picture that is too large for models or that they don't take. One of more than 50 MB stays with Discord.
fetchFile :: Attachment -> IO (Maybe (Text.Text, ByteString.ByteString))
fetchFile attachment = case (attachment.contentType, attachment.width, attachment.height) of
    (Just mediaType, Just width, Just height)
        | "image/" `Text.isPrefixOf` mediaType ->
            if mediaType `elem` ["image/png", "image/jpeg", "image/gif", "image/webp"] && max width height <= longestEdge && attachment.size <= largest
                then if mediaType == "image/png" then had "image/webp" (attachment.proxyURL <> as "format=webp&quality=lossless") else had mediaType attachment.url
                else had "image/webp" (attachment.proxyURL <> scaled width height)
    (mediaType, _, _)
        | attachment.size <= 50_000_000 -> had (maybe "application/octet-stream" (Text.takeWhile (/= ';')) mediaType) attachment.url
        | otherwise -> pure Nothing
  where
    had mediaType url = either (const Nothing) (Just . (mediaType,)) <$> download url
    longestEdge = 1568
    largest = 3_000_000
    scaled :: Int -> Int -> Text.Text
    scaled width height =
        let edge = max width height
            fitted side = Text.pack (show (max 1 (side * min longestEdge edge `div` max 1 edge)))
         in as "format=webp&width=" <> fitted width <> "&height=" <> fitted height
    as parameters = (if "?" `Text.isInfixOf` attachment.proxyURL then "&" else "?") <> parameters

-- | The file at the URL, if Discord gives it within half a minute.
download :: Text.Text -> IO (Either Failure ByteString.ByteString)
download url =
    Maybe.fromMaybe (Left (DiscordUnreachable "the file took more than 30 s"))
        <$> Timeout.timeout 30_000_000 (either unreachable id <$> Exception.try @HTTP.HttpException fetch)
  where
    unreachable failure = Left . DiscordUnreachable $ case failure of
        HTTP.HttpExceptionRequest _ why -> Text.pack (show why)
        HTTP.InvalidUrlException _ why -> Text.pack why
    fetch = do
        request <- HTTP.parseRequest (Text.unpack url)
        manager <- HTTP.TLS.getGlobalManager
        HTTP.withResponse request manager \response ->
            let status = HTTP.responseStatus response
             in if HTTP.Types.statusIsSuccessful status
                    then Right . ByteString.concat <$> HTTP.brConsume (HTTP.responseBody response)
                    else pure (Left DiscordRefused{status = HTTP.Types.statusCode status, code = Nothing, message = Just (Text.Encoding.decodeUtf8Lenient (HTTP.Types.statusMessage status))})
