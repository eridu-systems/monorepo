-- | Tests of "Replumb.Nix".
module NixSpec (tests) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.MVar qualified as MVar
import Control.Exception qualified as Exception
import Data.List qualified as List
import Data.Text qualified as Text
import Replumb.Command (CommandNotStarted, CommandResult (..), capture, command)
import Replumb.Completion qualified as Completion
import Replumb.Message qualified as Message
import Replumb.Nix (withNix)
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Support
import System.Exit qualified as Exit
import System.FilePath ((</>))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests of the nix.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "nix"
        [ HUnit.testCase "withNix runs a statement with a package on PATH, and only while it runs" do
            withLoaded (["import Replumb.Nix"] <> rc) \loaded@Loaded{repl} -> do
                showing repl "(.stdout) <$> withNix [\"nixpkgs#hello\"] [sh|hello|]" >>= (@?= Just "Hello, world!\n")
                failed loaded "Replumb.Command.capture (Replumb.Command.command \"hello\" [])" >>= \why -> HUnit.assertBool (Text.unpack why) (Message.noExecutable "hello" `Text.isInfixOf` why)
        , HUnit.testCase "withNix of a Python package has its interpreter import it and what it needs, with another's inside" do
            withLoaded (["import Replumb.Nix"] <> rc) \Loaded{repl} ->
                showing repl "(.stdout) <$> withNix [\"nixpkgs#python3Packages.requests\"] (withNix [\"nixpkgs#python3Packages.six\"] [sh|python3 -c 'import requests, idna, six; print(six.__name__)'|])" >>= (@?= Just "six\n")
        , HUnit.testCase "concurrent actions each see only their own packages" do
            let only package program absent = withNix [package] do
                    present <- capture (command program ["--version"])
                    Concurrent.threadDelay 1000000
                    missing <- Exception.try @CommandNotStarted (capture (command absent []))
                    pure (present.exitCode, either (const True) (const False) missing)
            first <- MVar.newEmptyMVar
            second <- MVar.newEmptyMVar
            _ <- Concurrent.forkIO (only "nixpkgs#hello" "hello" "tree" >>= MVar.putMVar first)
            _ <- Concurrent.forkIO (only "nixpkgs#tree" "tree" "hello" >>= MVar.putMVar second)
            MVar.takeMVar first >>= (@?= (Exit.ExitSuccess, True))
            MVar.takeMVar second >>= (@?= (Exit.ExitSuccess, True))
        , HUnit.testCase "an installable's string completes to registry names, then attributes of nixpkgs" do
            withLoaded (["import Replumb.Nix"] <> rc) \Loaded{repl} -> do
                labelsAfter repl "withNix [\"nixpk" >>= \labels -> HUnit.assertBool (show labels) ("nixpkgs#" `elem` labels)
                labelsAfter repl "withNix [\"nixpkgs#hell" >>= \labels -> HUnit.assertBool (show labels) (all ("nixpkgs#hell" `List.isPrefixOf`) labels && "nixpkgs#hello" `elem` labels)
                labelsAfter repl "withNix [\"nixpkgs#hell" >>= \labels -> HUnit.assertBool (show labels) ("nixpkgs#hello" `elem` labels)
        , HUnit.testCase "an installable's string completes a local flake's directory, and its shells and packages" do
            withLoaded (["import Replumb.Nix"] <> rc) \Loaded{repl, directory} -> do
                let flake = directory </> "flake"
                writeDevShellFlake flake
                labelsAfter repl ("withNix [\"" <> directory </> "fl") >>= (@?= ["flake/"])
                labelsAfter repl ("withNix [\"" <> flake <> "#") >>= (@?= [flake <> "#default"])
        , HUnit.testCase "withNix says why an installable didn't build" do
            withLoaded (["import Replumb.Nix"] <> rc) \loaded -> do
                failure <- failed loaded "withNix [\"nixpkgs#no-such-package-replumb\"] [sh|true|]"
                HUnit.assertBool (Text.unpack failure) (Text.strip (Message.nixBuildFailed "") `Text.isInfixOf` failure)
        , HUnit.testCase "usePython adds to the packages of the session's python3" do
            withLoaded (["import Replumb.Nix"] <> rc) \Loaded{repl} -> do
                _ <- exec repl "usePython [\"tomli-w\"]\nusePython [\"idna\"]"
                showing repl "(.stdout) <$> Replumb.Command.capture [sh|python3 -c 'import idna, tomli_w; print(tomli_w.dumps(dict(a=1)))'|]" >>= (@?= Just "a = 1\n\n")
        ]

labelsAfter :: REPL.REPL IO -> String -> IO [String]
labelsAfter repl before = Completion.suggestIn repl before >>= either (HUnit.assertFailure . show) (pure . fmap (.label) . (.candidates))

failed :: Loaded IO -> Text.Text -> IO Text.Text
failed Loaded{repl} statement = statementIn repl uninterrupted statement >>= either (pure . REPLFailure.render) (HUnit.assertFailure . ("ran: " <>) . show)
