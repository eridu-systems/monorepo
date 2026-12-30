-- | `building test PROJECT TEXT` and `building build ATTRIBUTE`: "Building" for an agent on another machine. It ends when its input does, so that nothing goes on here for someone who is gone.
module Main (main) where

import Building
import Control.Concurrent.Async (race_)
import Control.Exception (handle)
import Data.ByteString qualified as ByteString
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (stderr)

main :: IO ()
main =
    handle (\(Failed why) -> Text.IO.hPutStrLn stderr why >> exitFailure) do
        arguments <- map Text.pack <$> getArgs
        race_ ByteString.getContents case arguments of
            ["test", project, text] -> test project text
            ["build", attribute] -> build attribute
            _ -> ioError (userError "usage: building test PROJECT TEXT, or building build ATTRIBUTE")
