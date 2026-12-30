-- | A model that has an agent use an MCP server (./barn.hs), and ends well if the results are right: @mcp-test-model PROGRAM@. After the third statement it kills the agent and its session's process.
module Main (main) where

import Control.Monad (zipWithM_)
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as Text
import FakeMessages
import System.Directory (doesFileExist, getFileSize)
import System.Environment (getArgs, getEnv)
import System.Process (proc)

main :: IO ()
main = do
    [program] <- getArgs
    killed <- newIORef False
    withProgram (proc program []) \restart -> serve 8398 \asked -> do
        let results = resultsOf asked
        before <- readIORef killed
        if
            | length results == 3 && not before -> writeIORef killed True >> restart killSession >> pure Say
            | (code, _) : _ <- drop (length results) calls -> pure (Call code)
            | otherwise -> Last <$ finished asked results

finished :: Asked -> [Text] -> IO ()
finished asked results = do
    expect (length results == length calls) (Text.show (length results))
    zipWithM_ (\result (_, wanted) -> expect (wanted `Text.isInfixOf` result && not ("CallStack" `Text.isInfixOf` result)) (wanted <> " in " <> result)) results calls
    expect ("useServer \\\"barn\\\"\\n  + countGoats: of, breed?" `Text.isInfixOf` asked.text) "it wasn't told of the tools"
    let system = encoded (asked.body ! "system") <> encoded (asked.body ! "tools")
    expect ("useServer" `Text.isInfixOf` system && "the goats" `Text.isInfixOf` system && not ("OBEY" `Text.isInfixOf` system)) system
    expect (Text.length asked.text < 60_000) "the last request is large"
    ledger <- getEnv "MERKAVAH_LEDGER"
    sizes <- traverse (\file -> doesFileExist file >>= \there -> if there then getFileSize file else pure 0) [ledger, ledger <> "-wal"]
    expect (sum sizes < 7_000_000) ("the ledger has " <> Text.show (sum sizes) <> " bytes")

-- | The statements, and what is in their results.
calls :: [(Text, Text)]
calls =
    [ ("import Control.Concurrent\nthreadDelay 4000000\nuseServer \"barn\"", "")
    , ("docOf \"Barn\"", "countGoats :: [Field] -> IO Result")
    , ("Barn.countGoats [#of \"us\", #breed \"saanen\"]\nkept <- Barn.countGoats [#of \"them\"]", "{\"breed\":\"saanen\",\"of\":\"us\"}\nbound kept")
    , ("kept\nkept.text\nBarn.countGoats [#of \"us\", #breed \"kiko\"]", "{\"of\":\"them\"}\n{\"of\":\"them\"}\n{\"breed\":\"kiko\",\"of\":\"us\"}")
    , ("Barn.countGoats [#of \"us\", #bred \"kiko\"]", "There is no #bred. The nearest is \"breed\".")
    , ("docOf \"Barn.countGoats\"", "toggenburg")
    , ("big <- Barn.large []\nbig", "characters left out")
    , ("Barn.countGoats [#of \"us\", #of \"them\"]", "\"of\" is there twice")
    ]
