{-# LANGUAGE MultilineStrings #-}

-- | Test runs with stand-ins for cabal, nix and the suites.
module BuildingSpec (tests) where

import Building
import Building.Suite qualified as Suite
import Control.Exception (bracket, try)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Replumb.Command (command)
import System.Directory (createDirectoryIfMissing, getCurrentDirectory, getPermissions, removeFile, setCurrentDirectory, setOwnerExecutable, setPermissions)
import System.Environment (getEnv, setEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess, readProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "building"
        [ testCase "of a suite only the tests that failed are told" $
            running
                """
                printf 'barley\n  is counted: '; echo noise >&2; echo 'OK (0.10s)'
                printf '  is weighed: FAIL\n    test/Spec.hs:7:\n\n    nine sacks\n    Use -p '"'"'/is weighed/'"'"' to rerun this test only.\n'
                printf '  is sold:    TIMEOUT (300.00s)\n    Timed out\n'
                printf 'goat: OK\n2 out of 4 tests failed (0.10s)\n'
                exit 1
                """
                >>= (@?= Left "  is weighed: FAIL\n    test/Spec.hs:7:\n\n    nine sacks\n  is sold:    TIMEOUT (300.00s)\n    Timed out\n")
        , testCase "one that dies is told with the end of what it wrote" $
            running "echo 'no barley' >&2; exit 7" >>= (@?= Left "It exited with 7:\nno barley\n")
        , testCase "one that hangs is killed, and the test it was at is named" $
            running "printf 'goat: OK\nbarley: '; sleep 60" >>= (@?= Left "It hung, and was killed after 1s without a word, in: barley:")
        , testCase "of one that passes the tests are counted" $
            running "printf 'goat: OK\nAll 1 tests passed (0.00s)\nbarley: OK\nAll 2 tests passed (0.00s)\n'" >>= (@?= Right 3)
        , testCase "the suites that have such a test run, with the project's programs, and a text that no test has is an error" $ withProject \project -> do
            test "kish" "goat"
            Text.IO.readFile (project </> "ran") >>= (@?= "goats\n")
            test "kish" ""
            Text.IO.readFile (project </> "ran") >>= (@?= "goats\ngoats\nsacks\n")
            try (test "kish" "goose") >>= (@?= Left (Failed "No test of kish has \"goose\" in its name."))
        , testCase "one that Nix builds has its suites from there" $ withProject \project -> do
            removeFile (project </> "cabal.project")
            setEnv "SHELL_OF" "kish"
            test "kish" "goat"
            Text.IO.readFile (project </> "ran") >>= (@?= "goats\n")
            Text.IO.writeFile (project </> "wrong") "Goat.hs:3:1: error: a goose\n"
            try (test "kish" "") >>= (@?= Left (Failed "Goat.hs:3:1: error: a goose\n"))
        , testCase "what doesn't compile is told without the progress" $ withProject \project -> do
            Text.IO.writeFile (project </> "wrong") "Goat.hs:3:1: error: a goose\n"
            try (test "kish" "") >>= (@?= Left (Failed "Goat.hs:3:1: error: a goose\n"))
        ]

running :: Text -> IO (Either Text Int)
running script = withSystemTempDirectory "suite" \directory -> Suite.run 1 (directory </> "log") (command "bash" ["-c", script])

-- | In a repository with a project of two suites, one of a program that it needs.
withProject :: (FilePath -> IO a) -> IO a
withProject action = withSystemTempDirectory "building" \top -> do
    let project = top </> "kish"
        programs = [("bin/nix", nix), ("bin/build-turn", ""), ("bin/cabal", cabal), ("kish/exe/count", ""), ("kish/goats", suite "goats"), ("kish/sacks", suite "sacks"), ("kish/cabal.project", "")]
    bash <- filter (/= '\n') <$> readProcess "sh" ["-c", "command -v bash"] ""
    for_ programs \(name, script) -> do
        let file = top </> name
        createDirectoryIfMissing True (takeDirectory file)
        Text.IO.writeFile file ("#!" <> Text.pack bash <> "\n" <> script)
        getPermissions file >>= setPermissions file . setOwnerExecutable True
    callProcess "git" ["-C", top, "init", "--quiet"]
    path <- getEnv "PATH"
    before <- getCurrentDirectory
    bracket
        (setEnv "PATH" (top </> "bin" <> ":" <> path) >> setCurrentDirectory project)
        (\() -> setEnv "PATH" path >> setCurrentDirectory before)
        (\() -> action project)
  where
    nix =
        """
        case $1 in
          path-info) echo kish.drv ;;
          build)
            cd kish
            if [ -e wrong ]; then printf 'error: Cannot build kish.drv\n  Last 1 log lines:\n  > ' >&2; cat wrong >&2; exit 1; fi
            mkdir -p out/bin
            cp goats sacks out/bin
            echo "$PWD/out" ;;
          *) echo 'export NIX_BUILD_TOP=$(mktemp -d) SHELL_OF=kish' ;;
        esac
        """
    cabal =
        """
        case $* in *--dry-run*) exit ;; esac
        if [ -e wrong ]; then echo '[1 of 1] Compiling Goat' >&2; cat wrong >&2; exit 1; fi
        mkdir -p dist-newstyle/cache
        unit() { printf '{"style": "local", "pkg-name": "kish", "component-name": "%s", "bin-file": "%s", "pkg-src": {"type": "local", "path": "%s"}}' "$1" "$PWD/$2" "$PWD"; }
        printf '{"install-plan": [{"type": "pre-existing"}, %s, %s, %s]}' "$(unit exe:count exe/count)" "$(unit test:goats goats)" "$(unit test:sacks sacks)" > dist-newstyle/cache/plan.json
        """
    suite :: Text -> Text
    suite name =
        Text.replace
            "NAME"
            name
            """
            [ "$SHELL_OF" = kish ] || exit 3
            case "$*" in *goose*) exit ;; *goat*) [ NAME = goats ] || exit 0 ;; esac
            echo NAME >> ran
            echo "All 1 tests passed (0.00s)"
            """
