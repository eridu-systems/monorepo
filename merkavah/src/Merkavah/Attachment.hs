-- | The pictures and files in what an agent writes, as Markdown has them: @![a goat](ref:3f9a2c17)@ is one that it has been shown, and @![a goat](goat.png)@ a file.
module Merkavah.Attachment (attached, embedded, upload, copied, display, messages) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Writer.CPS (runWriterT, tell)
import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1)
import Haskcord (Upload (..))
import Haskcord qualified
import Kushim (Entry (..), Ledger, Ref (..))
import Kushim qualified
import Merkavah.Artifact (Shared (..), share)
import Merkavah.FFmpeg (packed, unpacked)
import Merkavah.Inference (Message (User), Part (..), Rich)
import Merkavah.Me (Me (..))
import Merkavah.Picture (blobOf, filesIn, link, linking, naming, pictureType)
import Merkavah.View qualified as View
import Network.Mime qualified as Mime
import Replumb.Client (Display (..))
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.FilePath (takeFileName, (</>))

-- | The text without its files, and those. An address on the web stays in it, and a web page becomes its link and a picture, if it can be shared.
attached :: Me -> Ledger -> Text -> IO (Text, [Upload])
attached me ledger text = do
    (rest, uploads) <- runWriterT (linking taking text)
    pure (Text.strip rest, uploads)
  where
    taking words' target
        | "ref:" `Text.isPrefixOf` target = do
            (Ref hash, known, content) <- lift (seen ledger target)
            -- Discord's previews have a PNG as it is, but lose some of a WebP
            (mediaType, bytes) <- lift (unpacked known content)
            -- pages without a name aren't versions of each other
            sent Upload{filename = called (if Text.null words' && mediaType == "text/html" then Text.take 8 hash else words') mediaType, mimeType = mediaType, bytes}
        | "://" `Text.isInfixOf` target = pure (link words' target)
        | otherwise = lift (upload me.fileAt (Text.unpack target)) >>= sent
    sent file = do
        site <- if file.mimeType == "text/html" then lift me.site else pure Nothing
        lift (traverse (\site' -> share site' ledger file.filename file.bytes) site) >>= \case
            Just (Right shared) -> ("<" <> shared.url <> ">") <$ tell [Upload{filename = file.filename <> ".png", mimeType = "image/png", bytes} | Just bytes <- [shared.preview]]
            _ -> "" <$ tell [file]
    called words' mediaType = case Text.map (\character -> if character `elem` ("/\\ |" :: String) then '-' else character) words' of
        "" -> "file." <> endingOf mediaType
        name | "." `Text.isInfixOf` name -> name
        name -> name <> "." <> endingOf mediaType

-- | The text with its files in the ledger, as events have them. What a mark points at is for the ledger to say on which it is heard.
embedded :: (FilePath -> IO FilePath) -> Ledger -> Text -> IO Text
embedded fileAt ledger text = naming ledger text >>= linking keeping
  where
    keeping words' target
        | any (`Text.isPrefixOf` target) ["ref:", "mark:"] || "://" `Text.isInfixOf` target = pure (link words' target)
        | otherwise = do
            file <- upload fileAt (Text.unpack target)
            (mediaType, bytes) <- packed file.mimeType file.bytes
            Haskcord.showing words' <$> Kushim.transact ledger (Kushim.append Nothing (Haskcord.blob mediaType bytes))

seen :: Ledger -> Text -> IO (Ref, Text, ByteString)
seen ledger target =
    blobOf ledger target >>= \case
        Just entry | Just (mediaType, bytes) <- Haskcord.blobIn entry.event -> pure (entry.ref, mediaType, bytes)
        _ -> ioError (userError ("you have been shown no file " <> Text.unpack target))

-- | What the names of files of the type end with.
endingOf :: Text -> Text
endingOf mediaType = case Text.takeWhileEnd (/= '/') mediaType of
    "plain" -> "txt"
    "svg+xml" -> "svg"
    "mpeg" -> "mp3"
    "quicktime" -> "mov"
    ending -> Text.takeWhile (`notElem` ("+;" :: String)) ending

-- | Writes the blob to where temporary files are, and gives the path.
copied :: Ledger -> Text -> IO FilePath
copied ledger target = do
    (Ref hash, mediaType, bytes) <- seen ledger target
    directory <- (</> "merkavah-files") <$> getTemporaryDirectory
    createDirectoryIfMissing True directory
    let path = directory </> Text.unpack (Text.take 16 hash <> "." <> endingOf mediaType)
    path <$ ByteString.writeFile path bytes

-- | The file at the path. A picture's type is what its bytes say, and another file's what its name does.
upload :: (FilePath -> IO FilePath) -> FilePath -> IO Upload
upload fileAt path = do
    file <- fileAt path
    bytes <- ByteString.readFile file
    pure Upload{filename = Text.pack (takeFileName file), mimeType = fromMaybe (decodeLatin1 (Mime.defaultMimeLookup (Text.pack path))) (pictureType bytes), bytes}

display :: Rich -> Display
display parts = Stack (map part parts)
  where
    part = \case
        Text text -> Plain text
        File{mediaType, content} -> Picture{mediaType, base64 = decodeLatin1 (Encoding.convertToBase Encoding.Base64 content)}

-- | Unread messages as the agent is shown them in its conversation.
messages :: Ledger -> [Entry] -> IO Display
messages _ [] = pure (Plain "Nothing new.")
messages ledger entries = do
    files <- filesIn ledger (map (.event.text) entries)
    pure (display (concat [rich | User rich <- View.messages files 0 entries]))
