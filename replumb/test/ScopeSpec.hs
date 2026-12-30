-- | Tests of the session's scopes ("Replumb.Scope").
module ScopeSpec (tests) where

import Control.Exception qualified as Exception
import Data.IORef qualified as IORef
import Data.Text (Text)
import Data.Text qualified as Text
import Replumb.Message qualified as Message
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.Scope qualified as Scope
import Support
import System.Directory qualified as Directory
import System.FilePath ((</>))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests of the scope. They enter scopes of the session and change the process's directory and environment, so they run after all others, one at a time.
tests :: Tasty.TestTree
tests =
    Tasty.dependentTestGroup
        "scopes"
        Tasty.AllFinish
        [ HUnit.testCase "exit leaves the latest scope, undoing its packages, cd and variables, and at the top there is none to leave" do
            withLoaded (["import Replumb", "import Replumb.Scope qualified as Scope", "import Replumb.Internal.Session qualified as Session", "import Data.Map.Strict qualified as Map"] <> rc) \loaded@Loaded{repl, directory} -> do
                let depth = showing repl "scopeDepth"
                    stdoutOf program = showing repl ("(.stdout) <$> [sh|" <> program <> "|]")
                depth >>= (@?= Just "1")
                _ <- exec repl "enterNix [\"nixpkgs#figlet\"]"
                _ <- exec repl (Text.pack ("cd " <> show directory))
                _ <- exec repl "Scope.enter (Session.Layer [] (Map.fromList [(\"REPLUMB_SCOPE\", \"inner\")]))"
                depth >>= (@?= Just "3")
                _ <- exec repl "enterNix [\"nixpkgs#hello\"]"
                depth >>= (@?= Just "4")
                stdoutOf "hello" >>= (@?= Just "Hello, world!\n")
                _ <- exec repl "exit"
                depth >>= (@?= Just "3")
                stdoutOf "figlet -v" >>= \shown -> HUnit.assertBool (show shown) (maybe False ("FIGlet" `Text.isInfixOf`) shown)
                failedStatement loaded "Replumb.Command.capture (Replumb.Command.command \"hello\" [])" >>= missing "hello"
                stdoutOf "sh -c 'echo $REPLUMB_SCOPE'" >>= (@?= Just "inner\n")
                _ <- exec repl "Scope.setVariables (Map.fromList [(\"REPLUMB_SCOPE\", \"changed\")])"
                stdoutOf "sh -c 'echo $REPLUMB_SCOPE'" >>= (@?= Just "changed\n")
                _ <- exec repl "exit"
                depth >>= (@?= Just "2")
                stdoutOf "sh -c 'echo $REPLUMB_SCOPE'" >>= (@?= Just "\n")
                canonical directory >>= \expected -> showing repl "pwd" >>= \shown -> HUnit.assertBool (show shown) (maybe False (Text.pack expected `Text.isInfixOf`) shown)
                _ <- exec repl "exit"
                depth >>= (@?= Just "1")
                failedStatement loaded "Replumb.Command.capture (Replumb.Command.command \"figlet\" [\"-v\"])" >>= missing "figlet"
                before <- Directory.getCurrentDirectory
                canonical directory >>= \inside -> HUnit.assertBool before (before /= inside)
                failedStatement loaded "exit" >>= \why -> HUnit.assertBool (Text.unpack why) (Message.noScopeToExit `Text.isInfixOf` why)
        , HUnit.testCase "a dev shell's programs and variables are the session's until exit, or an action's with withNixDevelop" do
            withLoaded (["import Replumb"] <> rc) \loaded@Loaded{repl, directory} -> do
                let flake = directory </> "flake"
                    shellCommand = "[sh|sh -c 'echo $REPLUMB_GREETING'|]"
                    installable = Text.pack ("\"path:" <> flake <> "\"")
                writeDevShellFlake flake
                showing repl ("(.stdout) <$> withNixDevelop " <> installable <> " [sh|hello|]") >>= (@?= Just "Hello, world!\n")
                failedStatement loaded "Replumb.Command.capture (Replumb.Command.command \"hello\" [])" >>= missing "hello"
                _ <- exec repl ("enterNixDevelop " <> installable)
                showing repl "(.stdout) <$> [sh|hello|]" >>= (@?= Just "Hello, world!\n")
                showing repl ("(.stdout) <$> " <> shellCommand) >>= (@?= Just "hi\n")
                _ <- exec repl "exit"
                failedStatement loaded "Replumb.Command.capture (Replumb.Command.command \"hello\" [])" >>= missing "hello"
                showing repl ("(.stdout) <$> " <> shellCommand) >>= (@?= Just "\n")
        , HUnit.testCase "exit from the session itself runs what the host installed for the session ending, by default an error" do
            withLoaded (["import Replumb"] <> rc) \Loaded{repl} -> do
                left <- IORef.newIORef False
                REPL.inSession repl (Scope.onSessionEnd (IORef.writeIORef left True))
                _ <- exec repl "exit"
                IORef.readIORef left >>= (@?= True)
                REPL.inSession repl (Scope.onSessionEnd (Exception.throwIO (userError (Text.unpack Message.noScopeToExit))))
        ]

failedStatement :: Loaded IO -> Text -> IO Text
failedStatement Loaded{repl} statement = statementIn repl uninterrupted statement >>= either (pure . REPLFailure.render) (HUnit.assertFailure . ("ran: " <>) . show)

missing :: Text -> Text -> IO ()
missing program why = HUnit.assertBool (Text.unpack why) (Message.noExecutable program `Text.isInfixOf` why)

canonical :: FilePath -> IO FilePath
canonical = Directory.canonicalizePath
