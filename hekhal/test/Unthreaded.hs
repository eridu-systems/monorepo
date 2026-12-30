-- | The test suite linked without `-threaded`: `Environment.run` refuses to start in it, with a message that says why. A program of a user's can be linked so, and a window that waits for a program it started would block every thread of it. The suite runs itself with an argument to be that program.
module Main (main) where

import Data.List (isInfixOf)
import Hekhal.Environment qualified as Environment
import System.Environment (getArgs, getExecutablePath)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Test.Tasty (defaultMain)
import Test.Tasty.HUnit (assertFailure, testCase)

main :: IO ()
main =
    getArgs >>= \case
        ["--local"] -> Environment.run Nothing
        _ -> defaultMain $ testCase "a program without -threaded is told why it can't run" do
            self <- getExecutablePath
            readProcessWithExitCode self ["--local"] "" >>= \case
                (ExitFailure 1, _, errors) | "-threaded" `isInfixOf` errors -> pure ()
                outcome -> assertFailure ("run did not refuse the unthreaded runtime: " <> show outcome)
