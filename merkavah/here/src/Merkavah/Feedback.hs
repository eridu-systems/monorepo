-- | Reports to Eridu Systems from computers that aren't ours.
module Merkavah.Feedback (send) where

import Control.Exception (try)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Merkavah.Inference.UserAgent (userAgent)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types (Status (..), statusIsSuccessful)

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
