-- | A model for an agent that changes its own program: @become-test-model PROGRAM@. It keeps the agent running as systemd would, and ends well once the agent has been a second program, a third that dies, and the second again, with what its session had bound.
module Main (main) where

import Control.Concurrent.Async (withAsync)
import Control.Monad (forever)
import Data.Aeson (Value (..))
import Data.Foldable (toList)
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text
import FakeMessages
import System.Environment (getArgs)
import System.IO (hFlush, stdout)
import System.Process (proc, waitForProcess, withCreateProcess)

main :: IO ()
main = do
    program <- getArgs
    seen <- newIORef []
    withAsync (keepRunning program) \_ -> serve 8399 \asked -> do
        let text = foldMap (encoded . last) [toList messages | Array messages <- [asked.body ! "messages"], not (null messages)]
            says = (`Text.isInfixOf` text)
        say ("asked: " <> Text.takeEnd 1500 text)
        if
            -- what it became has the whole lines of main.hs that changed, so that is looked for first
            | says "went-back" -> modifyIORef seen ("went back" :) >> pure (Call "flock + 2")
            | says "became" -> do
                modifyIORef seen ("became" :)
                expect (says "count goats") text
                pure (Call "flock + 1")
            | says "oops" -> do
                expect (says "main.hs:" && says "error") text
                pure (Call (change "geese. oops" "goats"))
            | says "104101" -> pure (Call (change "^    merkavah .*" "    fail \"the wolf\""))
            | says "104102" -> do
                readIORef seen >>= \became -> expect (became == ["went back", "became" :: Text]) (Text.show became)
                expect ("count goats" `Text.isInfixOf` asked.text) asked.text
                pure Last
            | says "Go." -> pure (Call ("flock <- pure (104100 :: Int)\n" <> change "count sheep" "count geese\" oops"))
            | otherwise -> pure Say

change :: Text -> Text -> Text
change before after = "[sh|sed 's/" <> before <> "/" <> after <> "/' main.hs > new && mv new main.hs|]\nbecome me"

keepRunning :: [String] -> IO ()
keepRunning program = forever do
    code <- withCreateProcess (proc (concat (take 1 program)) (drop 1 program)) \_ _ _ -> waitForProcess
    say ("the agent ended with " <> Text.show code)

say :: Text -> IO ()
say text = Text.putStrLn text >> hFlush stdout
