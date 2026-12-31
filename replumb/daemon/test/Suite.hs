-- | How each spec is run: with an interpreter, of which a process has one.
module Suite (suite) where

import Replumb.Interpreter (withInterpreter)
import Rig
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, defaultMain)

suite :: (Rig -> TestTree) -> IO ()
suite tests = withSystemTempDirectory "replumb" \directory -> withInterpreter (directory </> "interpreter") \interpreter ->
    defaultMain (tests Rig{interpreter, directory})
