-- | A command on a terminal of its own, for who does there what a person would (./dialogue.hs, ./window.hs).
module Terminal (inUTF8, Terminal (..), onTerminal, typed, plain, pairs) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Exception (IOException, try)
import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.IO.Encoding (setFileSystemEncoding, setForeignEncoding, setLocaleEncoding)
import System.IO
import System.Posix.IO (FdOption (CloseOnExec), fdToHandle, setFdOption)
import System.Posix.Terminal (openPseudoTerminal)
import System.Process

-- | Has arguments and output be UTF-8, also in a locale that the system hasn't got.
inUTF8 :: IO ()
inUTF8 = mapM_ ($ utf8) [setFileSystemEncoding, setForeignEncoding, setLocaleEncoding]

data Terminal = Terminal {seen :: TVar ByteString, ended :: TVar Bool, keyboard :: Handle}

onTerminal :: String -> IO Terminal
onTerminal command = do
    (ours, theirs) <- openPseudoTerminal
    -- the command would hold its own terminal open, which then never hangs up
    mapM_ (\end -> setFdOption end CloseOnExec True) [ours, theirs]
    keyboard <- fdToHandle ours
    screen <- fdToHandle theirs
    -- setsid makes it the terminal of the command, which /dev/tty then is
    _ <- createProcess (proc "env" ["TERM=xterm", "setsid", "--ctty", "bash", "-c", command]){std_in = UseHandle screen, std_out = UseHandle screen, std_err = UseHandle screen}
    seen <- newTVarIO ""
    ended <- newTVarIO False
    let listen =
            try (ByteString.hGetSome keyboard 65536) >>= \case
                Right chunk | not (ByteString.null chunk) -> atomically (modifyTVar' seen (<> chunk)) >> listen
                -- Linux says so when nobody has the terminal any more
                Left (_ :: IOException) -> atomically (writeTVar ended True)
                _ -> atomically (writeTVar ended True)
    void (forkIO listen)
    pure Terminal{..}

typed :: Terminal -> ByteString -> IO ()
typed terminal keys = ByteString.hPut terminal.keyboard keys >> hFlush terminal.keyboard

-- | Text without what moves the cursor and colours, nor carriage returns, as nix's log leaves out a line that ends with one.
plain :: Text -> Text
plain = Text.concat . map withoutCode . zip [0 :: Int ..] . Text.splitOn "\ESC" . Text.filter (/= '\r')
  where
    withoutCode (0, text) = text
    withoutCode (_, text) = case Text.uncons text of
        Just ('[', code) | Just (end, rest) <- Text.uncons (Text.dropWhile (\character -> isDigit character || character `elem` (";?" :: String)) code), isAsciiLower end || isAsciiUpper end -> rest
        Just (mark, rest) | mark `elem` ("=>E" :: String) -> rest
        _ -> "\ESC" <> text

-- | What is waited for and what is done then, and what is waited for at the end.
pairs :: [a] -> ([(a, a)], [a])
pairs = \case
    text : answer : later@(_ : _) -> let (before, end) = pairs later in ((text, answer) : before, end)
    end -> ([], end)
