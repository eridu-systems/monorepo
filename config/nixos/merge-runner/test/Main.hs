-- | The merge runner over a real bare repository, with the machine and CI as stand-ins.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception (IOException, try)
import Control.Monad (replicateM_, unless, void)
import Data.Foldable (for_)
import Data.IORef
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Deploys
import Facetious (Address (..), ConnectionFailure, identity, identityToText, loadKeyPair)
import Kushim (Entry (..), Ledger, Ref)
import Kushim qualified
import MergeRunner
import Merkavah.Agent (Agent (..), onBranch)
import Merkavah.Event (known, newEvent, timed)
import Merkavah.Fork (nameOf)
import Merkavah.Moment (now)
import System.Directory
import System.Environment (getEnv, setEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcess)
import System.Timeout (timeout)
import Tasks (Standing (..), Task (..), board, saidOf, taskEvent, tasksIn)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

data Stand = Stand
    { directory :: FilePath
    , ledger :: Ledger
    , environment :: Environment
    , live :: IORef Text
    , deploysOf :: IORef [Text]
    , outcome :: IORef Deployment
    , followsOf :: IORef [Text]
    , followed :: IORef Following
    }

git :: FilePath -> [String] -> IO Text
git directory arguments = Text.strip . Text.pack <$> readCreateProcess (proc "git" arguments){cwd = Just directory} ""

bareOf :: Stand -> FilePath
bareOf stand = stand.directory </> "eridu.git"

-- | Pushes a commit of the author's to the main line, a file with the contents.
push :: Stand -> String -> FilePath -> String -> IO Text
push stand author name contents = do
    let work = stand.directory </> "work"
    createDirectoryIfMissing True (takeDirectory (work </> name))
    writeFile (work </> name) contents
    _ <- git work ["add", "-A"]
    _ <- git work ["commit", "-q", "-m", "change", "--author", author <> " <a@example.org>"]
    _ <- git work ["push", "-q", "origin", "HEAD:main"]
    git work ["rev-parse", "HEAD"]

-- | A repository whose first commit runs, and a runner that has done nothing yet.
withNew :: (Stand -> IO a) -> IO a
withNew action = withSystemTempDirectory "merge-runner" \directory -> do
    for_ ["ci/eridu", "work"] (createDirectoryIfMissing True . (directory </>))
    writeFile (directory </> "ci/index.txt") ""
    _ <- git directory ["init", "-q", "--bare", "-b", "main", "eridu.git"]
    _ <- git (directory </> "work") ["init", "-q", "-b", "main"]
    _ <- git (directory </> "work") ["remote", "add", "origin", directory </> "eridu.git"]
    live <- newIORef ""
    deploysOf <- newIORef []
    outcome <- newIORef Deploying
    followsOf <- newIORef []
    followed <- newIORef Following
    Kushim.withLedger (directory </> "ledger.db") \ledger -> do
        let environment =
                Environment
                    { repositories = directory
                    , ciFile = \path -> Text.IO.readFile (directory </> "ci" </> path)
                    , ciURL = "https://ci.test"
                    , format = \_ _ -> pure ()
                    , running = readIORef live
                    , startDeploy = \commit -> modifyIORef deploysOf (<> [commit])
                    , deployment = \_ -> readIORef outcome
                    , startFollowing = \commit -> modifyIORef followsOf (<> [commit])
                    , following = \_ -> readIORef followed
                    , apart = 0
                    }
            stand = Stand{directory, ledger, environment, live, deploysOf, outcome, followsOf, followed}
        push stand "someone" "flake.nix" "{}" >>= writeIORef live
        action stand

-- | The same once the deploy that brought the runner has ended.
withStand :: (Stand -> IO a) -> IO a
withStand action = withNew \stand -> ending stand Ended >> action stand

ticks :: Stand -> IO ()
ticks stand = tick stand.environment stand.ledger

-- | Has the deploy that runs end so, and one tick see it.
ending :: Stand -> Deployment -> IO ()
ending stand how = writeIORef stand.outcome how >> ticks stand >> writeIORef stand.outcome Deploying

-- | What is to be told, with the authors that it is for, but for what the start says.
told :: Stand -> IO [([Text], Text)]
told stand = drop 1 . mapMaybe (\entry -> (,entry.event.text) . Text.lines <$> known "authors" entry) <$> onBranch stand.ledger branch (Kushim.query mempty)

standing :: Stand -> IO Text
standing stand = shownDeploys . deploysIn <$> onBranch stand.ledger branch (Kushim.query mempty)

-- | What `holdDeploys` and `allowDeploys` write.
says :: Stand -> Text -> Text -> IO ()
says stand kind text = now >>= \at -> void (Kushim.transact stand.ledger (Kushim.extend branch (newEvent kind (("by", "Patricia") : timed at) text)))

-- | Writes the results as CI does (../../ci), the newest first: each the repository, the commit and the checks that failed.
results :: Stand -> [(Text, Text, [Text])] -> IO ()
results stand newest = Text.IO.writeFile (stand.directory </> "ci/index.txt") (Text.unlines [Text.unwords (["1798023679", if null failed then "pass" else "fail", "full", "8", name, commit, "refs/ci/live"] <> failed) | (name, commit, failed) <- newest])

contains :: Text -> Text -> Assertion
contains needle haystack = unless (needle `Text.isInfixOf` haystack) (assertFailure (Text.unpack ("expected " <> needle <> " in:\n" <> haystack)))

deployed :: Stand -> [Text] -> Assertion
deployed stand expected = readIORef stand.deploysOf >>= (@?= expected)

main :: IO ()
main = withSystemTempDirectory "bin" \bin -> do
    writeFile (bin </> "ssh") "#!/bin/sh\nfor command; do :; done\nexec sh -c \"$command\"\n"
    getPermissions (bin </> "ssh") >>= setPermissions (bin </> "ssh") . setOwnerExecutable True
    getEnv "PATH" >>= setEnv "PATH" . ((bin <> ":") <>)
    for_ ["AUTHOR", "COMMITTER"] \who -> setEnv ("GIT_" <> who <> "_NAME") "test" >> setEnv ("GIT_" <> who <> "_EMAIL") "test@example.org"
    defaultMain $
        testGroup
            "the merge runner"
            [ testCase "the main line's newest commit is deployed, one deploy at a time, and once it is live CI has it to test and those who wrote it are told" $ withStand \stand -> do
                ticks stand
                deployed stand []
                _ <- push stand "lusab" "a" "1"
                commit <- push stand "lusab" "a" "2"
                ticks stand
                deployed stand [commit]
                standing stand >>= contains ("deploying " <> short commit)
                later <- push stand "lusab" "a" "3"
                replicateM_ 2 (ticks stand)
                deployed stand [commit]
                writeIORef stand.live commit
                ending stand Ended
                told stand >>= (@?= [(["lusab"], short commit <> " is live, with your commits.")])
                git (bareOf stand) ["rev-parse", liveRef] >>= (@?= commit)
                ticks stand
                deployed stand [commit, later]
            , testCase "a new runner waits for the deploy that brought it, and then says that it is live" $ withNew \stand -> do
                first <- readIORef stand.live
                next <- push stand "lusab" "a" "1"
                results stand [("eridu", first, ["replumb-spec"])]
                replicateM_ 2 (ticks stand)
                deployed stand []
                standing stand >>= contains "fails replumb-spec"
                ending stand Ended
                onBranch stand.ledger branch (Kushim.query (Kushim.ofKind "live")) >>= (@?= [(Just first, Just "")]) . map (\entry -> (known "commit" entry, known "authors" entry))
                ticks stand
                deployed stand [next]
            , testCase "the next deploy waits for its time after a switch, unless Patricia allows it, and one after a commit that didn't build doesn't" $ withStand \stand -> do
                says stand "allowed" ""
                let spaced = stand{environment = stand.environment{apart = 3600}}
                broken <- push stand "lusab" "a" "1"
                ticks spaced
                ending spaced (Broken "it doesn't build")
                first <- push stand "lusab" "a" "2"
                ticks spaced
                deployed stand [broken, first]
                writeIORef stand.live first
                ending spaced Ended
                next <- push stand "lusab" "a" "3"
                replicateM_ 2 (ticks spaced)
                deployed stand [broken, first]
                says stand "allowed" ""
                ticks spaced
                deployed stand [broken, first, next]
            , testCase "what the main line changed since the live commit is formatted in a commit on top, which is deployed" $ withStand \stand -> do
                old <- readIORef stand.live
                _ <- push stand "lusab" "a.hs" "a  =  1"
                let format directory commit = (commit @?= old) >> writeFile (directory </> "a.hs") "a = 1"
                ticks stand{environment = stand.environment{format}}
                git (bareOf stand) ["log", "--format=%s", "-2", "main"] >>= (@?= "format\nchange")
                git (bareOf stand) ["show", "main:a.hs"] >>= (@?= "a = 1")
                formatted <- git (bareOf stand) ["rev-parse", "main"]
                deployed stand [formatted]
            , testCase "a push that comes while the main line is formatted stays, and is deployed" $ withStand \stand -> do
                _ <- push stand "lusab" "a.hs" "a  =  1"
                let format directory _ = writeFile (directory </> "a.hs") "a = 1" >> void (push stand "lusab" "b" "1")
                ticks stand{environment = stand.environment{format}}
                later <- git (stand.directory </> "work") ["rev-parse", "HEAD"]
                git (bareOf stand) ["rev-parse", "main"] >>= (@?= later)
                deployed stand [later]
            , testCase "a hold that comes while the main line is formatted holds" $ withStand \stand -> do
                _ <- push stand "lusab" "a" "1"
                ticks stand{environment = stand.environment{format = \_ _ -> says stand "held" "wait"}}
                ticks stand
                deployed stand []
            , testCase "a deploy that was written down but never ran is started again" $ withStand \stand -> do
                commit <- push stand "lusab" "a" "1"
                ticks stand
                ending stand Ended
                deployed stand [commit, commit]
                told stand >>= (@?= [])
            , testCase "a deploy that was refused is told once, and tried again with the next commit or once Patricia allows it" $ withStand \stand -> do
                commit <- push stand "lusab" "a" "1"
                ticks stand
                ending stand (Refused "deploy@mattock can't be reached")
                replicateM_ 2 (ticks stand)
                [([], said)] <- told stand
                contains "deploy@mattock can't be reached" said
                deployed stand [commit]
                standing stand >>= contains ("not deployed: " <> short commit)
                says stand "allowed" ""
                ticks stand
                deployed stand [commit, commit]
                ending stand (Refused "deploy@mattock can't be reached")
                next <- push stand "lusab" "a" "2"
                ticks stand
                deployed stand [commit, commit, next]
            , testCase "a commit that doesn't build is for those who wrote what isn't live yet" $ withStand \stand -> do
                _ <- push stand "lusab" "a" "1"
                commit <- push stand "gone" "a" "2"
                ticks stand
                ending stand (Broken "it doesn't build")
                [(authors, said)] <- told stand
                authors @?= ["gone", "lusab"]
                contains (short commit <> " isn't deployed") said
                contains "it doesn't build (journalctl --unit=eridu-deploy@" said
            , testCase "a deploy that went back holds the next ones until Patricia allows them, and then the newest is deployed" $ withStand \stand -> do
                first <- push stand "lusab" "a" "1"
                ticks stand
                ending stand (WentBack "the health check failed")
                [([], said)] <- told stand
                contains "went back, as the health check failed" said
                contains "Deploys are held" said
                next <- push stand "lusab" "a" "2"
                replicateM_ 2 (ticks stand)
                deployed stand [first]
                standing stand >>= contains ("held: the deploy of " <> short first <> " went back")
                says stand "allowed" ""
                ticks stand
                deployed stand [first, next]
            , testCase "mattock follows what is live, which no deploy waits for, and is told of once per reason until it is switched" $ withStand \stand -> do
                first <- readIORef stand.live
                let follows expected = readIORef stand.followsOf >>= (@?= expected)
                    goesLive content = do
                        commit <- push stand "lusab" "a" content
                        ticks stand
                        writeIORef stand.live commit
                        ending stand Ended
                        pure commit
                    mattockEnds how = writeIORef stand.followed how >> ticks stand >> writeIORef stand.followed Following >> ticks stand
                follows [first]
                second <- goesLive "1"
                deployed stand [second]
                follows [first]
                mattockEnds (Waits ["kernel", "sound"])
                follows [first, second]
                standing stand >>= contains ("mattock is deploying " <> short second)
                mattockEnds (Waits ["sound", "network"])
                third <- goesLive "2"
                mattockEnds Away
                fourth <- goesLive "3"
                mattockEnds (Stayed (fourth <> " doesn't build"))
                fifth <- goesLive "4"
                mattockEnds (Stayed (fifth <> " doesn't build"))
                standing stand >>= contains ("mattock doesn't run " <> short fifth <> ": the commit doesn't build")
                sixth <- goesLive "5"
                mattockEnds Followed
                standing stand >>= contains ("mattock runs " <> short sixth)
                seventh <- goesLive "6"
                mattockEnds (Waits ["sound"])
                follows [first, second, third, fourth, fifth, sixth, seventh]
                filter ("mattock" `Text.isPrefixOf`) . map snd <$> told stand
                    >>= ( @?=
                            [ "mattock isn't switched to " <> short first <> ", which waits for its next boot: kernel; sound"
                            , "mattock isn't switched to " <> short second <> ", which waits for its next boot: network"
                            , "mattock doesn't run " <> short fourth <> ": the commit doesn't build"
                            , "mattock isn't switched to " <> short seventh <> ", which waits for its next boot: sound"
                            ]
                        )
            , testCase "mattock begins nothing while deploys are held, tries again once Patricia allows them, and a deploy of it that never ran is started again" $ withNew \stand -> do
                first <- readIORef stand.live
                says stand "held" "wait"
                ending stand Ended
                readIORef stand.followsOf >>= (@?= [])
                says stand "allowed" ""
                ticks stand
                writeIORef stand.followed Lost
                ticks stand
                readIORef stand.followsOf >>= (@?= [first, first])
                writeIORef stand.followed (Stayed "it went back")
                ticks stand
                standing stand >>= contains ("mattock doesn't run " <> short first <> ": it went back")
                ticks stand
                readIORef stand.followsOf >>= (@?= [first, first])
                says stand "allowed" ""
                ticks stand
                readIORef stand.followsOf >>= (@?= [first, first, first])
            , testCase "a check that begins to fail is told once, with the end of why, for who changed its project, and what already failed at first isn't" $ withStand \stand -> do
                old <- readIORef stand.live
                results stand [("eridu", old, ["replumb-spec"])]
                ticks stand
                _ <- push stand "lusab" "merkavah/a" "1"
                commit <- push stand "babab" "replumb/a" "1"
                results stand [("eridu", commit, ["merkavah-spec-core", "replumb-spec"]), ("eridu", old, ["replumb-spec"])]
                let why = "merkavah-spec-core:" : "\ESC[1;31m  a: FAIL\ESC[0m\r" : map Text.show [1 .. 40 :: Int]
                Text.IO.writeFile (stand.directory </> "ci/eridu" </> Text.unpack commit <> ".log") (Text.unlines (["building", "What failed, and why:"] <> why))
                replicateM_ 2 (ticks stand)
                told stand >>= (@?= [(["lusab"], Text.unlines (["eridu " <> short commit <> " fails merkavah-spec-core, which " <> short old <> " didn't. If your commits broke it, land the fix.", "https://ci.test/eridu/" <> commit <> ".log", "merkavah-spec-core:", "  a: FAIL"] <> map Text.show [1 .. 28 :: Int]))])
                standing stand >>= contains ("eridu " <> short commit <> " fails merkavah-spec-core replumb-spec")
                fix <- push stand "lusab" "merkavah/a" "2"
                results stand [("eridu", fix, [])]
                ticks stand
                standing stand >>= contains ("eridu " <> short fix <> " passes")
                again <- push stand "lusab" "merkavah/a" "3"
                results stand [("eridu", again, ["merkavah-spec-core"])]
                ticks stand
                map fst <$> told stand >>= (@?= [["lusab"], ["lusab"]])
            , testCase "a check whose project nobody changed is for everyone who changed anything" $ withStand \stand -> do
                old <- readIORef stand.live
                results stand [("eridu", old, [])]
                ticks stand
                _ <- push stand "lusab" "replumb/a" "1"
                commit <- push stand "babab" "dub/a" "1"
                results stand [("eridu", commit, ["merkavah-spec"])]
                ticks stand
                map fst <$> told stand >>= (@?= [["babab", "lusab"]])
            , testCase "another repository that CI checks is told of too, the first time it shows, with a result that names no check" $ withStand \stand -> do
                old <- readIORef stand.live
                results stand [("eridu", old, [])]
                ticks stand
                Text.IO.writeFile (stand.directory </> "ci/index.txt") ("1798023679 fail fast 8 www " <> old <> " refs/heads/main\n")
                replicateM_ 2 (ticks stand)
                [([], said)] <- told stand
                contains ("www " <> short old <> " fails nix flake check. ") said
            , testCase "what keeps it from going on is told once, until it goes on" $ withStand \stand -> do
                let failing = stand{environment = stand.environment{running = ioError (userError "no machine")}}
                replicateM_ 2 (ticks failing)
                ticks stand
                ticks failing
                map snd <$> told stand >>= (@?= replicate 2 "The merge runner can't go on: user error (no machine)")
            , testCase "the workers whose tasks still run are told, and Patricia if there is none, but not of what is live, once each, also by a runner that starts again" $ withStand \stand -> Kushim.withLedger (stand.directory </> "board.db") \shared -> do
                heard <- newIORef []
                running <- write shared "sow"
                done <- write shared "reap"
                stands shared running "begun"
                stands shared done "begun" >> stands shared done "done"
                let ears = Ears{worker = tellWorker shared, patricia = \text -> modifyIORef heard (<> [text])}
                    Agent start = telling ears
                    says' kind authors text = void (Kushim.transact stand.ledger (Kushim.extend branch (newEvent kind [("authors", Text.unlines authors)] text)))
                says' "refused" [nameOf running, nameOf done] "one"
                says' "refused" [nameOf done, "somebody"] "two"
                says' "live" [nameOf running] "three"
                says' "live" [nameOf done] "four"
                replicateM_ 2 (withAsync (start stand.ledger) \_ -> threadDelay 500_000)
                readIORef heard >>= (@?= ["two"])
                map (\it -> (it.standing, map (.event.text) it.untold)) . tasksIn <$> onBranch shared board (Kushim.query mempty) >>= (@?= [(Waiting, ["one", "three"]), (Done, [])])
            , testCase "Patricia's session holds and allows deploys, and nobody else's does" $ withNew \stand -> do
                let home name = stand.directory </> name </> "facetious"
                    being name = setEnv "XDG_DATA_HOME" (stand.directory </> name) >> setEnv "MERKAVAH_BRANCH" name >> setEnv "MERKAVAH_LEDGER" (stand.directory </> name <> ".db")
                    names = ["merge-runner", "Patricia", "tasks"]
                known' <- for' names \name -> (\keys -> Text.pack name <> " " <> identityToText (identity keys) <> (if name == "merge-runner" then " 127.0.0.1:17284" else "")) <$> loadKeyPair (home name </> "identity")
                for_ names \name -> Text.IO.writeFile (home name </> "known") (Text.unlines known')
                being "merge-runner"
                let Agent start = runner (TCP "127.0.0.1" "17284") 60 stand.environment Ears{worker = \_ _ -> pure False, patricia = \_ -> pure ()}
                    isRefused = try allowDeploys >>= either (\(_ :: ConnectionFailure) -> pure ()) (\() -> assertFailure "somebody else can allow deploys")
                    -- its own identity is one that it doesn't let in
                    listens = try isRefused >>= either (\(_ :: IOException) -> threadDelay 100_000 >> listens) pure
                withAsync (start stand.ledger) \_ -> do
                    timeout 60_000_000 listens >>= (@?= Just ())
                    being "Patricia"
                    holdDeploys "the operator is on it"
                    standing stand >>= contains "held: the operator is on it"
                    being "tasks"
                    isRefused
                    standing stand >>= contains "held: the operator is on it"
                    being "Patricia"
                    allowDeploys
                    standing stand >>= (@?= "")
            ]
  where
    for' = flip traverse

-- | A task that Patricia writes on the board.
write :: Ledger -> Text -> IO Ref
write shared text = now >>= \at -> Kushim.transact shared (Kushim.extend board (taskEvent "Patricia" [] at text))

stands :: Ledger -> Ref -> Text -> IO ()
stands shared ref kind = do
    at <- now
    tasks <- tasksIn <$> onBranch shared board (Kushim.query mempty)
    for_ (filter ((== ref) . (.ref)) tasks) \it -> Kushim.transact shared (Kushim.extend board (saidOf kind it "" at ""))
