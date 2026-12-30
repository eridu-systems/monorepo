-- | What a finished task says to people, on Discord.
module Announcing (announce, announced) where

import Control.Exception (SomeAsyncException (..), SomeException, fromException, throwIO, try)
import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as ByteString
import Data.Containers.ListUtils (nubOrd)
import Data.Functor.Identity (runIdentity)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO.Utf8 qualified as Text.IO
import Haskcord (Upload (..))
import Haskcord qualified
import Kushim (Entry (..), Ledger, Ref (..), Transaction, ofKind, refsIn, written)
import Kushim qualified
import Merkavah.Event (ofRef)
import Merkavah.Picture (Target (..), link, linking, targetsIn)
import Network.HTTP.Client (RequestBody (..), httpNoBody, parseUrlThrow)
import Network.HTTP.Client.MultipartFormData (PartM (..), formDataBody, partFileRequestBody, partLBS)
import Network.HTTP.Client.TLS (getGlobalManager)
import System.IO (hPutStrLn, stderr)

-- | Says the beginning of a worker's report under its name, with all of it as a file if there is more, and the pictures in it, which are on the board, through the webhook whose address the file has. A post that fails is only logged, as the report itself goes to whoever wrote the task.
announce :: Ledger -> FilePath -> Text -> Text -> IO ()
announce shared file name report =
    try send >>= \case
        Left why | Just (SomeAsyncException _) <- fromException why -> throwIO why
        -- the exception would show the address, which is a secret
        Left (_ :: SomeException) -> hPutStrLn stderr ("The end of " <> Text.unpack name <> " couldn't be posted.")
        Right () -> pure ()
  where
    send = do
        address <- Text.strip <$> Text.IO.readFile file
        request <- parseUrlThrow (Text.unpack address)
        shown <- Kushim.transact shared (pictures report)
        let naming name' = rewritten (\title ref -> maybe (link title (written ref)) (name' title) (lookup ref shown)) report
            text = naming \_ _ -> ""
            body = object ["username" .= name, "content" .= announced text, "allowed_mentions" .= object ["parse" .= ([] :: [Text])]]
            whole = Upload{filename = "report.md", mimeType = "text/markdown; charset=utf-8", bytes = encodeUtf8 (naming \title picture -> link title picture.filename)}
            -- Discord takes ten
            files = take 10 ([whole | announced text /= Text.unwords (Text.words text)] <> map snd shown)
        post <- formDataBody (partLBS "payload_json" (Aeson.encode body) : zipWith part [0 :: Int ..] files) request
        _ <- httpNoBody post =<< getGlobalManager
        pure ()
    part number upload = (partFileRequestBody ("files[" <> Text.show number <> "]") (Text.unpack upload.filename) (RequestBodyBS upload.bytes)){partContentType = Just (encodeUtf8 upload.mimeType)}

-- | The pictures that the report shows, but for those that are too large for Discord.
pictures :: Text -> Transaction mode [(Ref, Upload)]
pictures report = do
    entries <- concat <$> traverse (\ref -> Kushim.query (ofRef ref <> ofKind ".blob")) (nubOrd (map (.ref) (targetsIn report)))
    pure [(entry.ref, Upload{filename = nameOf entry.ref mimeType, mimeType, bytes}) | entry <- entries, Just (mimeType, bytes) <- [Haskcord.blobIn entry.event], "image/" `Text.isPrefixOf` mimeType, ByteString.length bytes <= 20 * 1024 * 1024]
  where
    nameOf (Ref hash) mimeType = Text.take 8 hash <> "." <> Text.takeWhile (/= '+') (Text.drop 6 mimeType)

-- | The report with this for each file that it shows, given its words and its ref, and without all other refs, which say nothing there.
rewritten :: (Text -> Ref -> Text) -> Text -> Text
rewritten change = Haskcord.inWords . runIdentity . linking \title target -> pure (maybe (link title target) (change title) (listToMaybe (refsIn target)))

-- | The report's first paragraph, or as much of it as a glance takes in.
announced :: Text -> Text
announced report = if Text.length first > 400 then Text.stripEnd (Text.take 400 first) <> "…" else first
  where
    first = Text.unwords (Text.words (fst (Text.breakOn "\n\n" (Text.strip report))))
