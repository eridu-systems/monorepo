-- | A model, and a page of 12,000 characters, that have an agent run three statements, and end well if their results are right: @agent-test-model PROGRAM@. Between the first two they kill the agent and its session's process, and during the third the agent alone.
module Main (main) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Monad (unless, void)
import Data.Aeson (Value (..))
import Data.ByteString.Lazy.Char8 qualified as ByteString.Lazy
import Data.Foldable (toList)
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as Text
import FakeMessages
import Network.HTTP.Types (status200)
import Network.Wai (responseLBS)
import Network.Wai.Handler.Warp qualified as Warp
import System.Environment (getArgs)
import System.Process (proc)

main :: IO ()
main = do
    [program] <- getArgs
    kills <- newIORef (0 :: Int)
    withAsync (Warp.runSettings (Warp.setHost "127.0.0.1" (Warp.setPort 8398 Warp.defaultSettings)) \_ respond -> respond (responseLBS status200 [("content-type", "text/plain")] page)) \_ ->
        withProgram (proc program []) \restart -> serve 8399 \asked -> do
            killed <- readIORef kills
            let results = resultsOf asked
                call = pure . Call
            case (length results, killed) of
                (0, _) -> call "jars <- pure (41 :: Int)\npage <- fetch \"http://127.0.0.1:8398/page\"\nputStrLn \"counted\""
                (1, 0) -> writeIORef kills 1 >> restart killSession >> pure Say
                (1, _) -> call "[sh|echo $MERKAVAH_BRANCH|]\n(jars +) . length . take 1 <$> Memory.search me \"go by=the\"\npage\nmore it\nboard == Channel.ledgerOf \"board\""
                (2, _) -> do
                    unless (killed == 2) (writeIORef kills 2 >> void (forkIO (threadDelay 2_000_000 >> restart (pure ()))))
                    call "import Control.Concurrent\nthreadDelay 6000000\nputStrLn (\"sle\" <> \"pt\")"
                _ -> do
                    let description = Text.concat [text | Array tools <- [asked.body ! "tools"], String text <- take 1 (map (! "description") (toList tools))]
                    expect ("Answers a message" `Text.isInfixOf` description && "nonsense" `Text.isInfixOf` description) description
                    expect (take 2 results == wanted) (Text.show results)
                    expect (not ("is lost" `Text.isInfixOf` asked.text)) asked.text
                    pure if "slept" `Text.isInfixOf` asked.text then Last else Say
  where
    page = ByteString.Lazy.replicate 10000 'a' <> ByteString.Lazy.replicate 2000 'b'

wanted :: [Text]
wanted =
    [ "counted\nbound jars, page"
    , "tester\n\n42\n" <> header <> Text.replicate 10000 "a" <> "\n… 2000 characters more: `more it`\n" <> header <> Text.replicate 2000 "b" <> "\nTrue"
    ]
  where
    header = "http://127.0.0.1:8398/page (200)\n\n"
