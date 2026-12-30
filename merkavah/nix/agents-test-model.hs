-- | A model for two agents, each a process in a directory of its own: @agents-test-model PROGRAM@. The goat finds the goose and asks it something, which wakes it, and it answers. Then the goose is killed, the goat sees that and tells it something more, and it ends well once the goose, started again, hears that.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (void)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import FakeMessages
import System.Directory (createDirectory, makeAbsolute)
import System.Environment (getArgs, getEnvironment)
import System.Process (CreateProcess (..), proc)

main :: IO ()
main = do
    [program] <- getArgs
    inherited <- getEnvironment
    goesOn <- newEmptyMVar
    let agent name more = (proc program []){cwd = Just name, env = Just (("MERKAVAH_BRANCH", name) : more <> inherited)}
    for_ ["goose", "goat"] createDirectory
    pen <- Text.pack <$> makeAbsolute "goose"
    withProgram (agent "goose" []) \restartGoose -> withProgram (agent "goat" [("TOLD", "Go.")]) \_ -> serve 8397 \asked -> do
        let says = (`Text.isInfixOf` asked.text)
        case resultsOf asked of
            _
                | says "You are the goose." ->
                    pure
                        if
                            | says "Are you back?" -> Last
                            | says "nine eggs" -> Say
                            | otherwise -> Call "tell me \"goat\" \"There are nine eggs.\""
            [] -> pure (Call (once "any (.runs)" <> "tell me \"goose\" \"How many eggs?\""))
            [found] -> do
                expect (("goose, " <> pen <> ", runs, ") `Text.isInfixOf` found) found
                if says "There are nine eggs."
                    then do
                        void (forkIO (restartGoose (takeMVar goesOn)))
                        pure (Call (once "any (not . (.runs))" <> "tell me \"goose\" \"Are you back?\""))
                    else pure Say
            _ : found : _ -> do
                expect (("goose, " <> pen <> ", closed, 2") `Text.isInfixOf` found && ": How many eggs?" `Text.isInfixOf` found) found
                Say <$ putMVar goesOn ()

-- | Shows the other agents once this is so of them.
once :: Text -> Text
once right = "let look = agents me >>= \\found -> if " <> right <> " found then pure found else threadDelay 100000 >> look\nlook\n"
