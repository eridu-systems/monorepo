-- | Runs a test suite of tasty's, and tells what failed.
module Building.Suite (run) where

import Control.Concurrent.Async (race)
import Control.Concurrent.MVar (newEmptyMVar, takeMVar, tryPutMVar)
import Control.Exception (bracket)
import Control.Monad (void)
import Data.ByteString qualified as ByteString
import Data.Char (isSpace)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Time (NominalDiffTime)
import Replumb.Async qualified as Replumb
import Replumb.Command (Command, Output (..), stream)
import System.Exit (ExitCode (..))
import System.Timeout (timeout)

-- | Runs the suite, whose output goes to the file, and gives what failed, or how many tests passed. One that writes nothing for so long hangs where tasty's own timeout can't end it, and is killed.
run :: NominalDiffTime -> FilePath -> Command -> IO (Either Text Int)
run patience file suite = do
    written <- newIORef []
    heard <- newEmptyMVar
    let silence = timeout (round (patience * 1_000_000)) (takeMVar heard) >>= maybe (pure ()) (const silence)
        hear output = modifyIORef' written (output :) >> void (tryPutMVar heard ())
    ended <- bracket (Replumb.async (stream suite hear)) Replumb.cancel (race silence . Replumb.await)
    outputs <- reverse <$> readIORef written
    ByteString.writeFile file (foldMap bytes outputs)
    let said = Text.lines (decodeUtf8Lenient (mconcat [text | Stdout text <- outputs]))
        end = Text.unlines (lastOf 30 (Text.lines (decodeUtf8Lenient (foldMap bytes outputs))))
    pure case ended of
        Left () -> Left ("It hung, and was killed after " <> Text.pack (show patience) <> " without a word, in: " <> foldMap Text.strip (lastOf 1 said))
        Right ExitSuccess -> Right (sum [read (Text.unpack count) | "All" : count : "tests" : "passed" : _ <- map Text.words said])
        Right (ExitFailure code) -> Left case failures said of
            [] -> "It exited with " <> Text.pack (show code) <> ":\n" <> end
            failed -> Text.unlines failed
  where
    bytes = \case
        Stdout text -> text
        Stderr text -> text
    lastOf count list = drop (length list - count) list

-- | The lines of the tests that failed, each with those below it that are further in.
failures :: [Text] -> [Text]
failures = \case
    [] -> []
    line : rest
        | isFailure line -> line : filter (not . Text.isInfixOf "Use -p '") said <> failures others
        | otherwise -> failures rest
      where
        (said, others) = span (\below -> Text.all isSpace below || indentation below > indentation line) rest
  where
    isFailure line = any (`elem` ["FAIL", "TIMEOUT"]) (take 1 (Text.words (snd (Text.breakOnEnd ": " line))))
    indentation = Text.length . Text.takeWhile (== ' ')
