-- | ffmpeg, and other programs that take a file and write one.
module Merkavah.FFmpeg (ffmpeg, running, packed, unpacked) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (..), withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), StdStream (..), proc, waitForProcess, withCreateProcess)

-- | A file's type and content with each pixel as it was: a PNG as WebP, which is a third smaller or more.
packed :: Text -> ByteString -> IO (Text, ByteString)
packed mediaType content
    | isPlain = withSystemTempDirectory "packed" \scratch -> do
        let (path, smaller) = (scratch </> "picture.png", scratch </> "picture.webp")
        ByteString.writeFile path content
        made <- try (ffmpeg scratch ["-i", path, "-frames:v", "1", "-c:v", "libwebp", "-lossless", "1", smaller] >> ByteString.readFile smaller)
        pure case made of
            Right found | ByteString.length found < ByteString.length content -> ("image/webp", found)
            Right _ -> (mediaType, content)
            Left failure -> const (mediaType, content) (failure :: IOException)
    | otherwise = pure (mediaType, content)
  where
    -- WebP has 8 bits for a colour, and what moves is another format
    isPlain = "\x89PNG\r\n\x1a\n" `ByteString.isPrefixOf` content && ByteString.indexMaybe content 24 < Just 16 && not ("acTL" `ByteString.isInfixOf` ByteString.take 4096 content)

-- | What 'packed' gave, as a PNG again. Other files stay as they are.
unpacked :: Text -> ByteString -> IO (Text, ByteString)
unpacked mediaType content
    | ByteString.take 4 content == "RIFF" && ByteString.take 8 (ByteString.drop 8 content) == "WEBPVP8L" = withSystemTempDirectory "unpacked" \scratch -> do
        let (path, larger) = (scratch </> "picture.webp", scratch </> "picture.png")
        ByteString.writeFile path content
        made <- try (ffmpeg scratch ["-i", path, "-frames:v", "1", larger] >> ByteString.readFile larger)
        pure case made of
            Right found -> ("image/png", found)
            Left failure -> const (mediaType, content) (failure :: IOException)
    | otherwise = pure (mediaType, content)

-- | Runs ffmpeg, and gives what it said.
ffmpeg :: FilePath -> [String] -> IO Text
ffmpeg scratch arguments = snd <$> running scratch "ffmpeg" (["-nostdin", "-hide_banner", "-nostats", "-y", "-threads", "2"] <> arguments)

-- | Runs a program, and gives what it printed and what it said on stderr.
running :: FilePath -> FilePath -> [String] -> IO (Text, Text)
running scratch program arguments = do
    let (printed, said) = (scratch </> "printed", scratch </> "said")
        contents path = decodeUtf8Lenient <$> ByteString.readFile path
    code <- withBinaryFile printed WriteMode \out -> withBinaryFile said WriteMode \err ->
        withCreateProcess (proc program arguments){std_out = UseHandle out, std_err = UseHandle err} \_ _ _ process -> waitForProcess process
    case code of
        ExitSuccess -> (,) <$> contents printed <*> contents said
        ExitFailure _ -> do
            text <- contents said
            ioError (userError (program <> " failed:\n" <> Text.unpack (Text.unlines (lastLines 5 (Text.lines text)))))
  where
    lastLines count = reverse . take count . reverse
