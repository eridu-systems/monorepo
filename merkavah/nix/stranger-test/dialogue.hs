-- | Runs a command on a terminal and types what a person would, then prints all that they saw.
--
-- @dialogue COMMAND [PROMPT ANSWER]... LAST@: each answer is typed once its prompt has come since the one before, and Ctrl-D once the last text has.
module Main (main) where

import Control.Concurrent.STM
import Control.Monad (foldM, void)
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Text.IO.Utf8 qualified as Text
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.Timeout (timeout)
import Terminal

main :: IO ()
main = do
    inUTF8
    command : script <- getArgs
    terminal <- onTerminal command
    let (steps, end) = pairs (map Text.pack script)
        shown = plain . decodeUtf8Lenient <$> readTVarIO terminal.seen
        failed why text = shown >>= Text.putStrLn >> Text.putStrLn (why <> text) >> exitFailure
        -- how much had come by then
        wait since text = do
            found <- timeout 300_000_000 . atomically $ do
                seen <- readTVar terminal.seen
                ended <- readTVar terminal.ended
                let there = encodeUtf8 text `ByteString.isInfixOf` ByteString.drop since seen
                check (there || ended)
                pure (there, ByteString.length seen)
            case found of
                Just (True, now) -> pure now
                Just (False, _) -> failed "It ended before this came: " text
                Nothing -> failed "This never came: " text
        step since (prompt, answer) = do
            now <- wait since prompt
            typed terminal (encodeUtf8 answer <> "\n")
            pure now
    since <- foldM step 0 steps
    traverse_ (wait since) end
    typed terminal "\EOT"
    -- what came with the last text is part of what they saw
    void (timeout 60_000_000 (atomically (check =<< readTVar terminal.ended)))
    shown >>= Text.putStrLn
