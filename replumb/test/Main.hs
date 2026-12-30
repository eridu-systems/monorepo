-- | Runs replumb's test suite, one spec per area.
module Main (main) where

import AsyncSpec qualified
import CodeSpec qualified
import CommandSpec qualified
import DiffSpec qualified
import DisplaySpec qualified
import ErrorSpec qualified
import FilesSpec qualified
import GenerationSpec qualified
import GitSpec qualified
import InterpolationSpec qualified
import MemorySpec qualified
import NixSpec qualified
import PartSpec qualified
import REPLSpec qualified
import RewriteSpec qualified
import ScopeSpec qualified
import SearchSpec qualified
import System.Environment qualified as Environment
import Test.Tasty qualified as Tasty
import TextSpec qualified

-- | Nearly every test loads a REPL, which takes a second alone and minutes on a busy machine: the limit is for what hangs.
atLeastTenMinutes :: Tasty.Timeout -> Tasty.Timeout
atLeastTenMinutes = \case
    Tasty.Timeout microseconds _ | microseconds > 600000000 -> Tasty.mkTimeout microseconds
    _ -> Tasty.mkTimeout 600000000

-- | Runs the suites.
main :: IO ()
main = do
    Environment.setEnv "TZ" "UTC"
    Tasty.defaultMain . Tasty.adjustOption atLeastTenMinutes . Tasty.testGroup "replumb" $
        [ InterpolationSpec.tests
        , CodeSpec.tests
        , CommandSpec.tests
        , AsyncSpec.tests
        , DiffSpec.tests
        , DisplaySpec.tests
        , ErrorSpec.tests
        , GenerationSpec.tests
        , NixSpec.tests
        , PartSpec.tests
        , REPLSpec.tests
        , RewriteSpec.tests
        , SearchSpec.tests
        , TextSpec.tests
        , CommandSpec.terminalTests
        , Tasty.after Tasty.AllFinish "$0 !~ /REPLUMB_COMMAND_WITHOUT/ && $0 !~ /file operations/ && $0 !~ /scopes/ && $0 !~ /statement heap/ && $0 !~ /process output/" CommandSpec.environmentTests
        , Tasty.after Tasty.AllFinish "$0 !~ /file operations/ && $0 !~ /REPLUMB_COMMAND_WITHOUT/ && $0 !~ /replumb.git/ && $0 !~ /scopes/ && $0 !~ /statement heap/ && $0 !~ /process output/" FilesSpec.tests
        , Tasty.after Tasty.AllFinish "$0 !~ /replumb.git/ && $0 !~ /REPLUMB_COMMAND_WITHOUT/ && $0 !~ /scopes/ && $0 !~ /statement heap/ && $0 !~ /process output/" GitSpec.tests
        , Tasty.after Tasty.AllFinish "$0 !~ /scopes/ && $0 !~ /statement heap/ && $0 !~ /process output/" ScopeSpec.tests
        , Tasty.after Tasty.AllFinish "$0 !~ /process output/ && $0 !~ /statement heap/" REPLSpec.processOutputTests
        , Tasty.after Tasty.AllFinish "$0 !~ /statement heap/" MemorySpec.tests
        ]
