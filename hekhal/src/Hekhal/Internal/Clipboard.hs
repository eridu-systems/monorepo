-- | Which program a clipboard takes text from, and giving it the text.
module Hekhal.Internal.Clipboard (
    clipboardOf,
    feed,
) where

import Control.Exception (IOException, SomeException, try)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Hekhal.Internal.Message qualified as Message
import Replumb.BuildTime (builtIn)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName)
import System.IO (IOMode (WriteMode), hClose, withFile)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, terminateProcess, waitForProcess)
import System.Timeout (timeout)

-- | The program, with its arguments, of the desktop that the environment is in: Wayland's, or else X11's.
clipboardOf :: [(String, String)] -> Maybe (FilePath, [String])
clipboardOf environment
    | set "WAYLAND_DISPLAY" = Just ($(builtIn "wl-copy"), ["--type", "text/plain"])
    | set "DISPLAY" = Just ($(builtIn "xclip"), ["-selection", "clipboard"])
    | otherwise = Nothing
  where
    set name = any (not . null) (lookup name environment)

-- | Runs the program in the environment with the text as its input, and gives what it said if it failed. Its standard output is /dev/null, not a closed descriptor: a closed one lets the compositor's socket take its number, which wl-copy refuses.
feed :: [(String, String)] -> Text -> (FilePath, [String]) -> IO (Either Text ())
feed environment text (path, arguments) =
    either (\e -> Left (name <> ": " <> Text.pack (show (e :: SomeException)))) id <$> try do
        withFile "/dev/null" WriteMode \discarded -> do
            (Just input, _, Just errors, handle) <- createProcess (proc path arguments){env = Just environment, std_in = CreatePipe, std_out = UseHandle discarded, std_err = CreatePipe}
            _ <- try @IOException (ByteString.hPut input (encodeUtf8 text) >> hClose input)
            timeout 2_000_000 (waitForProcess handle) >>= \case
                Just ExitSuccess -> pure (Right ())
                Just (ExitFailure code) -> do
                    said <- Text.strip . decodeUtf8Lenient . ByteString.take 200 <$> ByteString.hGetSome errors 200
                    pure (Left (Message.clipboardProgramFailed (takeFileName path) code said))
                Nothing -> terminateProcess handle >> pure (Left (Message.clipboardProgramDidNotFinish (takeFileName path)))
  where
    name = Text.pack (takeFileName path)
