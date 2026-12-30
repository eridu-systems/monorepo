-- | What agents and people tell Eridu Systems.
module Merkavah.Feedback (feedback, send) where

import Control.Exception (try)
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Text.IO.Utf8 qualified as Text.IO
import Merkavah.Channel qualified as Channel
import Merkavah.Inference.UserAgent (userAgent)
import Merkavah.Me (Me)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types (Status (..), statusIsSuccessful)
import Replumb.Scope (variable)

-- | Tells Eridu Systems about a bug or a wish, in anything of theirs and not just Merkavah. It is for agents and people alike, and you needn't ask anybody first. The text leaves this computer, so keep people's names, keys, code and files out of it.
feedback :: Me -> Text -> IO ()
feedback me text =
    variable "MERKAVAH_FEEDBACK" >>= \case
        Nothing -> ioError (userError "feedback is turned off here: $MERKAVAH_FEEDBACK isn't set")
        Just ('@' : board) -> Channel.say me (Channel.ledgerOf (Text.pack board)) "feedback" text
        Just url -> send url text >>= traverse_ Text.IO.putStrLn

-- | Posts the text to the URL, with the version of merkavah and nothing else. It gives what went wrong.
send :: String -> Text -> IO (Maybe Text)
send url text = do
    manager <- newTlsManager
    sent <- try do
        request <- HTTP.parseRequest url
        HTTP.httpNoBody request{HTTP.method = "POST", HTTP.requestHeaders = [("User-Agent", userAgent)], HTTP.requestBody = HTTP.RequestBodyBS (encodeUtf8 text), HTTP.redirectCount = 0} manager
    pure case HTTP.responseStatus <$> sent of
        Left (_ :: HTTP.HttpException) -> Just "Eridu Systems can't be reached, so this wasn't sent."
        Right status
            | statusIsSuccessful status -> Nothing
            | otherwise -> Just ("Eridu Systems didn't take this: " <> Text.show (statusCode status) <> " " <> decodeUtf8Lenient (statusMessage status))
