-- | What a finished task says to people, on Discord.
module Announcing (announce, announced) where

import Control.Exception (SomeAsyncException (..), SomeException, fromException, throwIO, try)
import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO.Utf8 qualified as Text.IO
import Network.HTTP.Client (RequestBody (..), httpNoBody, parseUrlThrow)
import Network.HTTP.Client.MultipartFormData (PartM (..), formDataBody, partFileRequestBody, partLBS)
import Network.HTTP.Client.TLS (getGlobalManager)
import System.IO (hPutStrLn, stderr)

-- | Says the beginning of a worker's report under its name, with all of it as a file if there is more, through the webhook whose address the file has. A post that fails is only logged, as the report itself goes to whoever wrote the task.
announce :: FilePath -> Text -> Text -> IO ()
announce file name report =
    try send >>= \case
        Left why | Just (SomeAsyncException _) <- fromException why -> throwIO why
        -- the exception would show the address, which is a secret
        Left (_ :: SomeException) -> hPutStrLn stderr ("The end of " <> Text.unpack name <> " couldn't be posted.")
        Right () -> pure ()
  where
    send = do
        address <- Text.strip <$> Text.IO.readFile file
        request <- parseUrlThrow (Text.unpack address)
        let body = object ["username" .= name, "content" .= announced report, "allowed_mentions" .= object ["parse" .= ([] :: [Text])]]
            whole = (partFileRequestBody "files[0]" "report.md" (RequestBodyBS (encodeUtf8 report))){partContentType = Just "text/markdown; charset=utf-8"}
        post <- formDataBody (partLBS "payload_json" (Aeson.encode body) : [whole | announced report /= Text.unwords (Text.words report)]) request
        _ <- httpNoBody post =<< getGlobalManager
        pure ()

-- | The report's first paragraph, or as much of it as a glance takes in.
announced :: Text -> Text
announced report = if Text.length first > 400 then Text.stripEnd (Text.take 400 first) <> "…" else first
  where
    first = Text.unwords (Text.words (fst (Text.breakOn "\n\n" (Text.strip report))))
