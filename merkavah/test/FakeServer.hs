-- | A fake model API, which answers every request alike and keeps what it got.
module FakeServer (
    Seen (..),
    Reply (..),
    withAPI,
    withReplies,
    header,
) where

import Control.Concurrent.STM qualified as STM
import Control.Monad qualified as Monad
import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.Text (Text)
import Data.Text qualified as Text
import Network.HTTP.Types qualified as HTTP.Types
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp

-- | A request the fake API got.
data Seen = Seen {path :: ByteString, headers :: HTTP.Types.RequestHeaders, body :: Value}

-- | What the fake API answers to every request: the data of each event of a stream (cut into small pieces on the wire, as a network cuts it), or an error status.
data Reply
    = Stream [ByteString]
    | Failure HTTP.Types.Status ByteString
    | -- | A usage limit that ends in so many seconds.
      Limit Int

-- | The value of a header of the request.
header :: HTTP.Types.HeaderName -> Seen -> Maybe ByteString
header name seen = lookup name seen.headers

-- | Serves the reply on a port of its own, and gives the action the URL and what the server has seen so far.
withAPI :: Reply -> (Text -> IO [Seen] -> IO a) -> IO a
withAPI reply = withReplies (\_ -> pure reply)

-- | 'withAPI', with a reply for each request.
withReplies :: (Seen -> IO Reply) -> (Text -> IO [Seen] -> IO a) -> IO a
withReplies replying action = do
    seen <- STM.newTVarIO []
    let served request respond = do
            body <- Wai.strictRequestBody request
            let asked = Seen (Wai.rawPathInfo request) (Wai.requestHeaders request) (maybe Aeson.Null id (Aeson.decode body))
            STM.atomically (STM.modifyTVar' seen (asked :))
            reply <- replying asked
            respond case reply of
                Failure status message -> Wai.responseLBS status [] (Builder.toLazyByteString (Builder.byteString message))
                Limit seconds -> Wai.responseLBS HTTP.Types.status429 [("retry-after", ByteString.Char8.pack (show seconds))] "used up"
                Stream payloads ->
                    Wai.responseStream HTTP.Types.status200 [("content-type", "text/event-stream")] \write flush ->
                        Monad.forM_ (pieces (ByteString.concat ["data: " <> payload <> "\n\n" | payload <- payloads])) \piece -> write (Builder.byteString piece) >> flush
    Warp.testWithApplication (pure served) \port -> action ("http://127.0.0.1:" <> Text.pack (show port)) (reverse <$> STM.readTVarIO seen)
  where
    pieces bytes
        | ByteString.null bytes = []
        | otherwise = let (piece, rest) = ByteString.splitAt 23 bytes in piece : pieces rest
