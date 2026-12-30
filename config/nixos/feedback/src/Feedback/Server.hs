-- | The HTTP side, which knows nothing of the board: a @POST@ to @/@, whose body is the text.
module Feedback.Server (application, perMinute) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.IORef (atomicModifyIORef', newIORef)
import Data.IP (IP (..), makeAddrRange)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Feedback.Report (Report (..), Verdict (..), longest)
import Network.HTTP.Types (Status, methodPost, status200, status400, status404, status413, status429)
import Network.Wai (Application, Request, getRequestBodyChunk, rawPathInfo, requestHeaders, requestMethod, responseLBS)
import Text.Read (readMaybe)

-- | The most reports from one address.
perMinute :: Int
perMinute = 3

-- | Hands each report on. The address is what nginx says in @X-Real-IP@.
application :: (Report -> IO Verdict) -> IO Application
application handOn = do
    recent <- newIORef Map.empty
    pure \request respond -> do
        let header name = fromMaybe "" (lookup name (requestHeaders request))
            answer status = respond (responseLBS status [("Content-Type", "text/plain")] "")
        if requestMethod request /= methodPost || rawPathInfo request /= "/"
            then answer status404
            else do
                time <- getCurrentTime
                admitted <- atomicModifyIORef' recent (admit time (household (header "X-Real-IP")))
                if not admitted
                    then answer status429
                    else body request >>= maybe (pure TooLong) (\text -> handOn Report{agent = header "User-Agent", text}) >>= answer . statusOf

statusOf :: Verdict -> Status
statusOf = \case
    Taken -> status200
    Unreadable -> status400
    TooLong -> status413
    Full -> status429

-- | Whether another may come from there, and who came within the last minute.
admit :: UTCTime -> ByteString -> Map ByteString [UTCTime] -> (Map ByteString [UTCTime], Bool)
admit time from before
    | length there < perMinute = (Map.insert from (time : there) recent, True)
    | otherwise = (recent, False)
  where
    recent = Map.filter (not . null) (Map.map (filter ((< 60) . diffUTCTime time)) before)
    there = Map.findWithDefault [] from recent

-- | The address, or the network of an IPv6 one, all of which one customer has.
household :: ByteString -> ByteString
household address = case readMaybe (Char8.unpack address) of
    Just (IPv6 long) -> Char8.pack (show (makeAddrRange long 64))
    _ -> address

-- | The body, unless it has more bytes than the longest text can.
body :: Request -> IO (Maybe ByteString)
body request = go 0 []
  where
    go size chunks = do
        chunk <- getRequestBodyChunk request
        let more = size + ByteString.length chunk
        if
            | ByteString.null chunk -> pure (Just (ByteString.concat (reverse chunks)))
            | more > 4 * longest -> pure Nothing
            | otherwise -> go more (chunk : chunks)
