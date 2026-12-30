-- | Tests of "Replumb.Git" on repositories made for them.
module GitSpec (tests) where

import Control.Exception qualified as Exception
import Control.Monad (void)
import Data.ByteString qualified as ByteString
import Data.IORef qualified as IORef
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import GHC.IO.Handle qualified as GHC
import Replumb.Complete (Complete (..), Completion (..))
import Replumb.Completion qualified as Completion
import Replumb.Diff qualified as Diff
import Replumb.Display (ToDisplay (..))
import Replumb.Display qualified as Display
import Replumb.Files qualified as Files
import Replumb.Git qualified as Git
import Replumb.Internal.Session qualified as Session
import Support
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.FilePath ((</>))
import System.IO qualified as IO
import System.IO.Temp qualified as Temp
import System.Process qualified as Process
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

inRepository :: (FilePath -> FilePath -> IO a) -> IO a
inRepository action = Temp.withSystemTempDirectory "git" \directory -> do
    before <- Directory.getCurrentDirectory
    home <- Environment.lookupEnv "HOME"
    writeFile (directory </> ".gitconfig") "[user]\n\tname = Test\n\temail = test@example.com\n[init]\n\tdefaultBranch = main\n[push]\n\tautoSetupRemote = true\n"
    Environment.setEnv "HOME" directory
    let bare = directory </> "remote.git"
        work = directory </> "work"
    Process.callProcess "git" ["init", "-q", "--bare", bare]
    Process.callProcess "git" ["init", "-q", work]
    Directory.setCurrentDirectory work
    Exception.finally (action directory bare) do
        Directory.setCurrentDirectory before
        maybe (Environment.unsetEnv "HOME") (Environment.setEnv "HOME") home

committed :: String -> IO ()
committed name = writeFile name name >> Git.add [Files.Path name] >> Git.commit (Text.pack name)

withOutput :: IO a -> IO (Text, Text)
withOutput action = Temp.withSystemTempDirectory "output" \directory -> do
    let redirected handle name = do
            saved <- GHC.hDuplicate handle
            file <- IO.openFile (directory </> name) IO.WriteMode
            GHC.hDuplicateTo file handle
            pure (saved, file)
        restore handle (saved, file) = IO.hFlush handle >> GHC.hDuplicateTo saved handle >> IO.hClose saved >> IO.hClose file
    Exception.bracket (redirected IO.stdout "out") (restore IO.stdout) \_ ->
        Exception.bracket (redirected IO.stderr "err") (restore IO.stderr) \_ -> void action
    (,) <$> Text.IO.readFile (directory </> "out") <*> Text.IO.readFile (directory </> "err")

branchNames :: IO [Text]
branchNames = fmap (\(Git.Rev name) -> name) <$> Git.branches

revCompletions :: String -> IO [(String, Maybe String)]
revCompletions partial = fmap (\(Completion text _ subject _) -> (text, subject)) <$> complete (Proxy @Git.Rev) partial

-- | The tests of the git.
tests :: Tasty.TestTree
tests =
    Tasty.dependentTestGroup
        "git"
        Tasty.AllFinish
        [ HUnit.testCase "local operations: add, commit, branches, switch, merge, reset, rm" $ inRepository \_ _ -> do
            Git.status >>= \status -> status.entries @?= []
            committed "a"
            Git.log >>= \commits -> fmap (.subject) commits @?= ["a"]
            Git.branch "feature"
            branchNames >>= (@?= ["feature", "main"])
            Git.switch "feature"
            committed "b"
            Git.diffRev "main" >>= \changes -> fmap (.path) changes @?= [Just "b"]
            Git.switch "main"
            Git.merge "feature"
            Files.exists "b" >>= (@?= True)
            writeFile "a" "changed"
            Git.diff >>= \changes -> fmap (.path) changes @?= [Just "a"]
            Git.commitAll "changed a"
            writeFile "c" "c"
            Git.addAll
            Git.diffStaged >>= \changes -> fmap (.path) changes @?= [Just "c"]
            Git.commit "c"
            Git.reset "HEAD~1"
            Git.add [Files.Path "c"]
            Git.resetHard "HEAD"
            Files.exists "c" >>= (@?= False)
            Git.rmCached [Files.Path "b"]
            Files.exists "b" >>= (@?= True)
            Git.add [Files.Path "b"]
            Git.rm [Files.Path "b"]
            Files.exists "b" >>= (@?= False)
            Git.checkout "HEAD"
        , HUnit.testCase "remotes: add, set and get the URL, push, fetch, pull, clone" $ inRepository \directory bare -> do
            committed "a"
            Git.remoteAdd "origin" "/nowhere"
            Git.remoteSetURL "origin" (Text.pack bare)
            Git.remoteGetURL "origin" >>= (@?= Text.pack bare)
            Git.push
            Git.clone (Text.pack bare) (Files.Path (directory </> "other"))
            Directory.withCurrentDirectory (directory </> "other") (committed "b" >> Git.push)
            Git.fetch
            Git.diffRev "origin/main" >>= \changes -> fmap (.path) changes @?= [Just "b"]
            Git.pull
            Files.exists "b" >>= (@?= True)
            Directory.withCurrentDirectory (directory </> "other") (committed "c" >> Git.push)
            Git.fetchRev "origin" "main"
            Git.pullRev "origin" "main"
            Files.exists "c" >>= (@?= True)
            Git.remoteRemove "origin"
            Git.push `failsWith` "fatal: No configured push destination."
        , HUnit.testCase "acting commands show git's stdout and stderr, and the data ones show nothing" $ inRepository \_ bare -> do
            committed "a"
            (out, _) <- withOutput (Git.commitAll "again" `Exception.catch` \(_ :: Git.GitFailure) -> pure ())
            HUnit.assertBool (Text.unpack out) ("nothing to commit" `Text.isInfixOf` out)
            (_, err) <- withOutput (Git.checkout "nope" `Exception.catch` \(_ :: Git.GitFailure) -> pure ())
            HUnit.assertBool (Text.unpack err) ("pathspec 'nope'" `Text.isInfixOf` err)
            Git.remoteAdd "origin" (Text.pack bare)
            (_, pushed) <- withOutput Git.push
            HUnit.assertBool (Text.unpack pushed) ("Writing objects" `Text.isInfixOf` pushed)
            withOutput (Git.branches >> Git.remoteGetURL "origin" >> Git.status >> Git.log >> Git.diff) >>= (@?= ("", ""))
        , HUnit.testCase "git is asked for colours only when the statement's output draws them" $ inRepository \_ _ -> do
            committed "a"
            Git.branch "feature"
            Git.switch "feature"
            writeFile "a" "changed"
            Git.commitAll "changed"
            Git.switch "main"
            let mergeThrough colours = do
                    heard <- IORef.newIORef ""
                    context <- Session.snapshot Session.defaultSession Nothing Nothing (Just Session.Sink{write = \_ bytes -> IORef.modifyIORef' heard (<> bytes), value = const (pure ()), colours, identity = 0})
                    Session.withContext context (Git.merge "feature")
                    Git.resetHard "HEAD~1"
                    IORef.readIORef heard
            drawn <- mergeThrough True
            plain <- mergeThrough False
            HUnit.assertBool (show drawn) ("\ESC[" `ByteString.isInfixOf` drawn && "a |" `ByteString.isInfixOf` drawn)
            HUnit.assertBool (show plain) (not ("\ESC[" `ByteString.isInfixOf` plain) && "a |" `ByteString.isInfixOf` plain)
        , HUnit.testCase "a rejected push draws git's colours when the output draws them" $ inRepository \directory bare -> do
            committed "a"
            Git.remoteAdd "origin" (Text.pack bare)
            Git.push
            Git.clone (Text.pack bare) (Files.Path (directory </> "other"))
            Directory.withCurrentDirectory (directory </> "other") (committed "b" >> Git.push)
            committed "c"
            heard <- IORef.newIORef ""
            context <- Session.snapshot Session.defaultSession Nothing Nothing (Just Session.Sink{write = \_ bytes -> IORef.modifyIORef' heard (<> bytes), value = const (pure ()), colours = True, identity = 0})
            Session.withContext context (Git.push `Exception.catch` \(_ :: Git.GitFailure) -> pure ())
            drawn <- IORef.readIORef heard
            HUnit.assertBool (show drawn) ("\ESC[31m!" `ByteString.isInfixOf` drawn && "\ESC[33mhint" `ByteString.isInfixOf` drawn)
        , HUnit.testCase "status, log and diff are values that show as a table of files, of commits and as a diff" $ inRepository \_ _ -> do
            committed "a"
            committed "b"
            ByteString.writeFile "bin" "\0\1"
            Git.add [Files.Path "bin"]
            Git.commit "bin"
            writeFile "a" "changed"
            writeFile "c" "c"
            ByteString.writeFile "bin" "\0\2"
            Process.callProcess "git" ["mv", "b", "d"]
            status <- Git.status
            status.branch @?= "main"
            status.entries
                @?= [ Git.StatusEntry Git.Unmodified Git.Modified (Files.Path "a") Nothing
                    , Git.StatusEntry Git.Unmodified Git.Modified (Files.Path "bin") Nothing
                    , Git.StatusEntry Git.Renamed Git.Unmodified (Files.Path "d") (Just (Files.Path "b"))
                    , Git.StatusEntry Git.Untracked Git.Untracked (Files.Path "c") Nothing
                    ]
            toDisplay status >>= (@?= Display.Stack [Display.Plain "main", Display.Table [[Display.Plain " M", Display.Plain "a"], [Display.Plain " M", Display.Plain "bin"], [Display.Plain "R ", Display.Plain "b -> d"], [Display.Plain "??", Display.Plain "c"]]])
            Git.log >>= \commits -> do
                fmap (.subject) commits @?= ["bin", "b", "a"]
                fmap (.refs) (take 1 commits) @?= ["HEAD -> main"]
                toDisplay commits >>= (@?= Display.Table [[Display.Plain commit.hash, Display.Plain commit.refs, Display.Plain commit.subject] | commit <- commits])
            changes <- Git.diff
            changes
                @?= [ Diff.FileDiff (Just "a") [Files.Hunk{oldStart = 1, oldCount = 1, newStart = 1, newCount = 1, Files.lines = [Files.Removed "a", Files.Added "changed"]}]
                    , Diff.FileDiff (Just "bin") []
                    ]
            toDisplay changes >>= \display -> Display.plain display @?= "a\n@@ -1,1 +1,1 @@\n-a\n+changed\nbin"
        , HUnit.testCase "rebase stops on a conflict, which continues or aborts" $ inRepository \_ _ -> do
            committed "a"
            Git.branch "other"
            writeFile "a" "main" >> Git.commitAll "main"
            Git.switch "other"
            writeFile "a" "other" >> Git.commitAll "other"
            Git.rebase "main" `failsWith` "error: could not apply"
            Git.rebaseAbort
            readFile "a" >>= (@?= "other")
            Git.rebase "main" `failsWith` "error: could not apply"
            writeFile "a" "resolved" >> Git.add [Files.Path "a"]
            Git.rebaseContinue
            readFile "a" >>= (@?= "resolved")
        , HUnit.testCase "a failed acting command says what git printed once: it is shown, and the failure only gives the exit code" $ inRepository \_ _ -> do
            failure <- IORef.newIORef ""
            (_, err) <- withOutput (Exception.try Git.push >>= either (\(thrown :: Git.GitFailure) -> IORef.writeIORef failure (Text.pack (Exception.displayException thrown))) pure)
            IORef.readIORef failure >>= \thrown -> HUnit.assertBool (Text.unpack thrown) (not ("No configured push destination" `Text.isInfixOf` thrown))
            HUnit.assertBool (Text.unpack err) ("No configured push destination" `Text.isInfixOf` err)
        , HUnit.testCase "a failure carries git's stderr" $ inRepository \_ _ -> do
            Git.checkout "nope" `failsWith` "error: pathspec 'nope' did not match"
        , HUnit.testCase "Rev completes branches, remote-tracking branches, tags and recent commits with their subjects" $ inRepository \directory bare -> do
            committed "first"
            Git.remoteAdd "origin" (Text.pack bare)
            Git.push
            Git.branch "agent/v2"
            Process.callProcess "git" ["tag", "v1"]
            Git.fetch
            hash <- Text.unpack . Text.strip . Text.pack <$> Process.readProcess "git" ["rev-parse", "--short", "HEAD"] ""
            revCompletions "" >>= (@?= [("agent/v2", Just "first"), ("main", Just "first"), ("origin/main", Just "first"), ("v1", Just "first"), (hash, Just "first")])
            revCompletions "or" >>= (@?= [("origin/main", Just "first")])
            revCompletions (take 3 hash) >>= (@?= [(hash, Just "first")])
            Directory.setCurrentDirectory directory
            revCompletions "" >>= (@?= [])
        , HUnit.testCase "a Rev argument completes inside the string, and G.c completes to Git.commit" $ inRepository \_ _ -> do
            committed "first"
            withREPL \repl _ -> do
                exec repl "import Replumb.Git qualified as Git" >>= \_ -> pure ()
                exec repl "x = (\\_ -> pure ()) :: Git.Rev -> IO ()" >>= \_ -> pure ()
                revisions <- Completion.suggestIn repl "x \"ma" >>= succeeded
                [candidate.replacement | candidate <- revisions.candidates] @?= ["\"main\" "]
                acronym <- Completion.suggestIn repl "G.c" >>= succeeded
                [candidate.label | candidate <- acronym.candidates] @?= ["Git.Commit", "Git.Copied", "Git.checkout", "Git.clone", "Git.commit", "Git.commitAll"]
                acronym' <- Completion.suggestIn repl "G.r" >>= succeeded
                ["Git.rebaseAbort" `elem` [candidate.label | candidate <- acronym'.candidates]] @?= [True]
        ]

failsWith :: IO a -> String -> IO ()
failsWith action expected = do
    failure <- IORef.newIORef (Nothing :: Maybe Git.GitFailure)
    (_, err) <- withOutput (Exception.try action >>= IORef.writeIORef failure . either Just (const Nothing))
    IORef.readIORef failure >>= \case
        Nothing -> HUnit.assertFailure ("expected: " <> expected)
        Just failure' -> let said = err <> Text.pack (Exception.displayException failure') in HUnit.assertBool (Text.unpack said) (Text.pack expected `Text.isInfixOf` said)
