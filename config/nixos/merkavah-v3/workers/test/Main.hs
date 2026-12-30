-- | A worker with a fake model.
module Main (main) where

import Announcing (announce)
import BuildingSpec qualified
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (poll, wait, withAsync)
import Control.Concurrent.STM
import Control.Monad (unless, when)
import Data.Aeson (Value, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (addUTCTime, utc, utcToZonedTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import FakeServer
import Haskcord qualified
import Kushim (Entry (..), Ledger, Mode (..), Ref, Transaction)
import Kushim qualified
import Merkavah
import Merkavah.Event (Ending (..), answered, asked, heldBack, newEvent, request, result, told, woken)
import Merkavah.Fork (nameOf)
import Merkavah.Inference (Stop (..))
import Merkavah.Memory.Folding qualified as Folding
import Merkavah.Moment (Moment (..), instant, now)
import Merkavah.Moment qualified as Moment
import Merkavah.Run (fork, tell)
import Merkavah.Tool qualified as Tool
import Merkavah.Watch (Opening)
import Network.HTTP.Types (status200)
import Network.Wai (responseLBS)
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Parse (FileInfo (..), lbsBackEnd, parseRequestBody)
import Pace (isHeld, keeping)
import Replumb.Command qualified as Command
import Secrets (secrets)
import Silence
import System.Environment (setEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Tasks
import Tasks.Files (carry, kept, whole)
import Tasks.Running (Workers (..), running)
import Test.Tasty (TestTree, defaultMain, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Usage (Account (..), Window (..), placesFor, room, usedUpAt, workersShare)
import Worker

main :: IO ()
main = defaultMain (localOption (mkTimeout 300_000_000) (testGroup "workers" [tests, BuildingSpec.tests]))

tests :: TestTree
tests =
    testGroup
        "worker"
        [ testCase "a finished task posts its report's first paragraph under its worker's name, with all of it as a file if there is more and up to ten files with its pictures, and one that can't is only logged" $ withLedger \shared -> withSystemTempDirectory "announcing" \directory -> do
            posted <- newEmptyTMVarIO
            let file = directory <> "/webhook"
            Warp.testWithApplication (pure (\asked' respond -> parseRequestBody lbsBackEnd asked' >>= atomically . putTMVar posted >> respond (responseLBS status200 [] ""))) \port -> do
                writeFile file ("http://127.0.0.1:" <> show port <> "\n")
                let posts report files = do
                        announce shared file "vovat" report
                        (fields, attached) <- atomically (takeTMVar posted)
                        [(field, Aeson.decodeStrict @Value value) | (field, value) <- fields] @?= [("payload_json", Just (Aeson.object ["username" .= ("vovat" :: Text), "content" .= ("The goat is counted." :: Text), "allowed_mentions" .= Aeson.object ["parse" .= ([] :: [Text])]]))]
                        [(field, info.fileName, info.fileContent) | (field, info) <- attached] @?= files
                posts "The goat\nis counted." []
                goats@(goat : _) <- traverse (\number -> Kushim.transact shared (Kushim.append Nothing (Haskcord.blob "image/png" (encodeUtf8 ("goat " <> Text.show number))))) [1 .. 11 :: Int]
                formulas <- Kushim.transact shared (Kushim.append Nothing (Haskcord.blob "application/pdf" "formulas"))
                let nameOf' ref = Text.take 8 (Text.drop 4 (Kushim.written ref)) <> ".png"
                    attachedAs from names = [(encodeUtf8 ("files[" <> Text.show number <> "]"), encodeUtf8 (nameOf' ref), Lazy.fromStrict (encodeUtf8 ("goat " <> Text.show which))) | (number, which, ref) <- zip3 [from :: Int ..] [1 :: Int ..] names]
                    whole' = Text.unwords (map (Haskcord.showing "goat") goats)
                posts ("The goat is counted.\n\n" <> Haskcord.showing "goat" goat) (attachedAs 0 [goat])
                posts ("The goat is counted.\n\n" <> whole') (attachedAs 0 (take 10 goats))
                posts
                    ("The goat is counted.\n\nSee [formulas](" <> Kushim.written formulas <> ").\n\n" <> Haskcord.showing "goat" goat)
                    (("files[0]", "report.md", Lazy.fromStrict (encodeUtf8 ("The goat is counted.\n\nSee [formulas].\n\n![goat](" <> nameOf' goat <> ")"))) : attachedAs 1 [goat])
                posts "The goat\nis counted.\n\nHow I know: I counted it twice." [("files[0]", "report.md", "The goat\nis counted.\n\nHow I know: I counted it twice.")]
            -- nobody listens there any more
            announce shared file "vovat" "The goose too."
        , testCase "the files that a report shows or links to come to whoever wrote the task" $
            withLedger \worker -> withLedger \shared -> withLedger \own -> do
                goat <- Kushim.transact worker (Kushim.append Nothing (Haskcord.blob "image/png" "a goat"))
                formulas <- Kushim.transact worker (Kushim.append Nothing (Haskcord.blob "application/pdf" "formulas"))
                let short ref = Text.take 12 (Kushim.written ref)
                report <- whole worker ("![the goat](" <> short goat <> "), [formulas](" <> short formulas <> ") and ![a goose](ref:00000000)")
                report @?= "![the goat](" <> Kushim.written goat <> "), [formulas](" <> Kushim.written formulas <> ") and ![a goose](ref:00000000) [no such event]"
                counting <- write shared [] "count"
                carry worker shared report
                say' shared counting "done" report
                let Agent hears = hearingFrom shared "Patricia"
                withAsync (hears own) \_ ->
                    eventually "the report" own (map (.event.text) <$> (Kushim.lookup "Patricia" >>= mapM_ Kushim.at >> Kushim.query (Kushim.ofKind "task"))) (== [report])
                traverse (Kushim.transact own . Kushim.get) [goat, formulas] >>= (@?= [Just ("image/png", "a goat"), Just ("application/pdf", "formulas")]) . map (Haskcord.blobIn . (.event))
        , testCase "a file that a report shows by its absolute path is in the ledger, and one that isn't there stays a path" $
            withLedger \worker -> withSystemTempDirectory "kept" \directory -> do
                let goat = directory </> "goat.txt"
                    lost = "![a goose](" <> Text.pack (directory </> "goose.png") <> ") ![](barley.png)"
                writeFile goat "a goat"
                report <- kept worker ("![the goat](" <> Text.pack goat <> ") " <> lost)
                [ref] <- pure (Kushim.refsIn report)
                report @?= Haskcord.showing "the goat" ref <> " " <> lost
                blob <- Kushim.transact worker (Kushim.get ref)
                fmap snd (Haskcord.blobIn blob.event) @?= Just "a goat"
        , testCase "secrets are printed, and commands have the fakes from then on" $
            Warp.testWithApplication (pure \_ respond -> respond (responseLBS status200 [] "[{\"name\":\"BARLEY_TOKEN\",\"sites\":[\"site.test\"],\"places\":[\"header authorization\"],\"fake\":\"ghp_x\"}]")) \port -> do
                setEnv "SECRETS" ("http://127.0.0.1:" <> show port)
                secrets
                Command.capture (Command.command "sh" ["-c", "echo $BARLEY_TOKEN"]) >>= \said -> said.stdout @?= "ghp_x\n"
        , testCase "it does what it is told and gives what it said, and goes on from there when it is told more" $
            withLedger \ledger -> withReplies echoing \url _ -> do
                tell ledger "worker" "a person" "dig" >> work ledger "worker" (answers url) >>= (@?= Said "did dig")
                tell ledger "worker" "a person" "sow" >> work ledger "worker" (answers url) >>= (@?= Said "did sow")
                work ledger "worker" (answers url) >>= (@?= Said "did sow")
        , testCase "shot again and again it goes on where it was, and its call runs once" $
            withLedger \ledger -> withReplies slowly \url _ -> do
                ran <- newIORef []
                -- a tenth longer each time, so that a slow machine gets somewhere
                let shoot after = timeout after (work ledger "worker" (calls url ran)) >>= maybe (shoot (after * 11 `div` 10)) pure
                tell ledger "worker" "a person" "dig"
                timeout 60_000_000 (shoot 50_000) >>= (@?= Just (Said "Done."))
                started <- readIORef ran
                assertBool "the call ran twice" (length started <= 1)
        , testCase "it isn't done while a fork of it works" $
            withLedger \ledger -> withReplies (\seen -> when ("sow" `Text.isInfixOf` shown seen.body) (threadDelay 2_000_000) >> echoing seen) \url _ -> do
                let forking' branch = answers url branch <> Agent \_ -> when (branch == "worker") (fork ledger branch Nothing "scout" "sow")
                tell ledger "worker" "a person" "dig"
                _ <- timeout 20_000_000 (work ledger "worker" forking')
                said <- Kushim.transact ledger (Kushim.lookup "scout" >>= mapM_ Kushim.at >> map (.event.text) <$> Kushim.query (Kushim.ofKind "said"))
                assertBool ("the fork said " <> show said) ("did sow" `elem` said)
        , testCase "a question since it was last told something is what it gives" $
            withLedger \ledger -> withReplies echoing \url _ -> do
                tell ledger "worker" "a person" "dig"
                at <- now
                _ <- Kushim.transact ledger (Kushim.extend "worker" (asked at "Which goose?"))
                work ledger "worker" (answers url) >>= (@?= Asked "Which goose?")
                tell ledger "worker" "a person" "sow"
                work ledger "worker" (answers url) >>= (@?= Said "did sow")
        , testCase "an answer that was refused is no end but a question" $
            withLedger \ledger -> withReplies (\_ -> pure (Stream (ending "refusal" []))) \url _ -> do
                tell ledger "worker" "a person" "dig"
                work ledger "worker" (answers url) >>= (@?= Asked "The provider's filter stopped my answer.")
        , testCase "a task begins once those that it waits for are done and there is room, and what came of it is on the board" $
            withLedger \shared -> do
                (gates, _, workers) <- pretending (pure Nothing)
                sowing <- write shared [] "sow"
                reaping <- write shared [sowing] "reap"
                plucking <- write shared [] "pluck"
                withAsync (running 0.05 workers (pure 1) shared) \_ -> do
                    until' shared [Begun, Waiting, Waiting]
                    finish gates sowing (Asked "Where?")
                    until' shared [Asking, Waiting, Begun]
                    say' shared sowing "told" "there"
                    until' shared [Begun, Waiting, Begun]
                    finish gates sowing (Said "sown")
                    until' shared [Done, Waiting, Begun]
                    finish gates plucking (Said "plucked")
                    until' shared [Done, Begun, Done]
                -- another program goes on with what was begun
                withAsync (running 0.05 workers (pure 0) shared) \_ -> do
                    finish gates reaping (Said "reaped")
                    until' shared [Done, Done, Done]
        , testCase "a report is posted once, also if the worker was silent before and so says it again" $
            withLedger \shared -> do
                silent <- newTVarIO Nothing
                (_, _, pretended) <- pretending (readTVarIO silent)
                done <- newTVarIO False
                posts <- newTVarIO []
                let run _ = Said "sown" <$ atomically (readTVar done >>= check)
                _ <- write shared [] "sow"
                withAsync (running 0.05 pretended{run, post = \_ report -> atomically (modifyTVar' posts (report :))} (pure 1) shared) \_ -> do
                    until' shared [Begun]
                    atomically (writeTVar silent (Just Silence{since = minutes 0, awaited = "a build"}))
                    eventually "silent" shared (map silentSince . tasksIn <$> (Kushim.lookup board >>= mapM_ Kushim.at >> Kushim.query mempty)) (== [Just (minutes 0)])
                    atomically (writeTVar done True)
                    until' shared [Done]
                    threadDelay 300_000
                    readTVarIO posts >>= (@?= ["sown"])
        , testCase "what is said to a task before it begins is for its worker to hear after the task itself, once those before it are done and there is room" $
            withLedger \shared -> do
                (gates, heard, workers) <- pretending (pure Nothing)
                places <- newTVarIO 0
                sowing <- write shared [] "sow"
                reaping <- write shared [sowing] "reap"
                say' shared reaping "told" "use the blue basket"
                say' shared reaping "told" "and the long knife"
                withAsync (running 0.05 workers (readTVarIO places) shared) \_ -> do
                    threadDelay 300_000
                    readTVarIO heard >>= (@?= mempty)
                    atomically (writeTVar places 1)
                    until' shared [Begun, Waiting]
                    threadDelay 300_000
                    readTVarIO heard >>= (@?= Map.fromList [(sowing, ["sow"])])
                    finish gates sowing (Said "sown")
                    until' shared [Done, Begun]
                    (Map.lookup reaping <$> readTVarIO heard) >>= (@?= Just ["reap", "use the blue basket", "and the long knife"])
        , testCase "what is said to a worker that has begun reaches it without room, also after a restart" $
            withLedger \shared -> do
                (_, _, workers) <- pretending (pure Nothing)
                sowing <- write shared [] "sow"
                withAsync (running 0.05 workers (pure 1) shared) \_ -> until' shared [Begun]
                say' shared sowing "told" "deeper"
                say' shared sowing "told" "and in rows"
                (gates, heard, workers') <- pretending (pure Nothing)
                withAsync (running 0.05 workers' (pure 0) shared) \_ -> do
                    until' shared [Begun]
                    readTVarIO heard >>= (@?= Map.fromList [(sowing, ["deeper", "and in rows"])])
                    finish gates sowing (Said "sown")
                    until' shared [Done]
        , testCase "a dropped task that is told something waits for its turn if it never began, and else goes on" $
            withLedger \shared -> do
                (_, heard, workers) <- pretending (pure Nothing)
                places <- newTVarIO 0
                sowing <- write shared [] "sow"
                say' shared sowing "dropped" ""
                say' shared sowing "told" "do it after all"
                withAsync (running 0.05 workers (readTVarIO places) shared) \_ -> do
                    threadDelay 300_000
                    readTVarIO heard >>= (@?= mempty)
                    atomically (writeTVar places 1)
                    until' shared [Begun]
                    atomically (writeTVar places 0)
                    say' shared sowing "dropped" ""
                    threadDelay 300_000
                    say' shared sowing "told" "go on"
                    until' shared [Begun]
                    readTVarIO heard >>= (@?= Map.fromList [(sowing, ["sow", "do it after all", "go on"])])
        , testCase "none works on a dropped task, also if its worker was just being started, or the drop came while nobody ran the tasks" $
            withLedger \shared -> do
                (_, _, pretended) <- pretending (pure Nothing)
                atWork <- newTVarIO []
                let
                    -- a worker goes on without who runs it, and can't be ended before it is there
                    run it = do
                        threadDelay 300_000
                        atomically (modifyTVar' atWork (it.ref :))
                        Said "" <$ atomically (readTVar atWork >>= check . notElem it.ref)
                    workers = pretended{run, end = \it -> atomically (modifyTVar' atWork (filter (/= it.ref)))}
                    becomes wanted = timeout 5_000_000 (atomically (readTVar atWork >>= check . (== wanted))) >>= (@?= Just ())
                sowing <- write shared [] "sow"
                withAsync (running 30 workers (pure 1) shared) \_ -> do
                    until' shared [Begun]
                    threadDelay 100_000
                    say' shared sowing "dropped" ""
                    becomes [sowing]
                    becomes []
                say' shared sowing "told" "go on"
                withAsync (running 30 workers (pure 0) shared) \_ -> becomes [sowing]
                say' shared sowing "dropped" ""
                withAsync (running 30 workers (pure 0) shared) \_ -> becomes []
                until' shared [Dropped]
        , testCase "whoever wrote a task is told once of each silence of its worker" $
            withLedger \shared -> withLedger \own -> do
                silent <- newTVarIO Nothing
                (_, _, workers) <- pretending (readTVarIO silent)
                _ <- write shared [] "sow"
                let Agent hears = hearingFrom shared "Patricia"
                    falls minute awaited = Just Silence{since = minutes minute, awaited}
                    becomes state = atomically (writeTVar silent state)
                    hasHeard wanted = eventually (show wanted) own (map (.event.text) <$> (Kushim.lookup "Patricia" >>= mapM_ Kushim.at >> Kushim.query (Kushim.ofKind "task"))) (== wanted)
                    isSilent wanted = eventually ("silent: " <> show wanted) shared (map silentSince . tasksIn <$> (Kushim.lookup board >>= mapM_ Kushim.at >> Kushim.query mempty)) (== [wanted])
                withAsync (running 0.05 workers (pure 1) shared) \_ -> withAsync (hears own) \_ -> do
                    until' shared [Begun]
                    becomes (falls 0 "a build")
                    hasHeard ["a build"]
                    threadDelay 300_000
                    hasHeard ["a build"]
                    isSilent (Just (minutes 0))
                    becomes Nothing
                    isSilent Nothing
                    threadDelay 300_000
                    hasHeard ["a build"]
                    becomes (falls 90 "a loop")
                    hasHeard ["a build", "a loop"]
                    threadDelay 300_000
                    hasHeard ["a build", "a loop"]
                    until' shared [Begun]
        , testCase "a worker is silent once nothing has happened in its ledger for so long, and what it waits for is there" $
            withLedger \ledger -> do
                let append = Kushim.transact ledger . Kushim.extend "worker"
                    silentAt minute = Kushim.transact ledger (silence 3600 (instant (minutes minute)))
                    asks minute = append (request (minutes minute) "claude" Medium [] 0 [])
                silentAt 600 >>= (@?= Nothing)
                first <- asks 0
                silentAt 59 >>= (@?= Nothing)
                silentAt 61 >>= (@?= Just Silence{since = minutes 0, awaited = "It waits for the answer to a request to claude."})
                call <- append (newEvent "call" [(".request", Kushim.written first), (".id", "a"), ("tool", "haskell")] "{\"code\": \"until false;\\n do sleep 1; done\"}")
                _ <- append (answered first (minutes 10) (Stopped Finished) Nothing Nothing)
                silentAt 61 >>= (@?= Nothing)
                silentAt 71 >>= (@?= Just Silence{since = minutes 10, awaited = "It waits for the result of a call, \"until false; do sleep 1; done\"."})
                _ <- append (result call "a" (minutes 80) False False [] "")
                silentAt 90 >>= (@?= Nothing)
        , testCase "a worker whose folds are refused again and again is silent, though its ledger isn't" $
            withLedger \ledger -> do
                let append branch = Kushim.transact ledger . Kushim.extend branch
                    silentAt minute = Kushim.transact ledger (silence 3600 (instant (minutes minute)))
                    refusedAt minute = append "worker/folds/kudur-1" (request (minutes minute) "claude" Medium [] 0 []) >>= \it -> append "worker/folds/kudur-1" (answered it (minutes minute) (Rejected "too tall") Nothing Nothing)
                mapM_ (refusedAt . fromIntegral) [0 .. 11 :: Int]
                silentAt 5 >>= (@?= Nothing)
                silentAt 11 >>= (@?= Just Silence{since = minutes 0, awaited = "Its model doesn't answer, however often it is asked: too tall"})
        , testCase "a worker whose next request is held back isn't silent, however long that is" $
            withLedger \ledger -> do
                let append = Kushim.transact ledger . Kushim.extend "worker"
                    silentAt minute = Kushim.transact ledger (silence 3600 (instant (minutes minute)))
                it <- append (told "Ada" (minutes 0) "dig")
                _ <- append (woken it)
                _ <- append (heldBack (minutes 1) "the plan's pace")
                silentAt 2 >>= (@?= Just Held{since = minutes 1, awaited = "the plan's pace"})
                silentAt 600 >>= (@?= Just Held{since = minutes 1, awaited = "the plan's pace"})
                _ <- append (request (minutes 601) "claude" Medium [] 0 [])
                silentAt 602 >>= (@?= Nothing)
                silentAt 700 >>= (@?= Just Silence{since = minutes 601, awaited = "It waits for the answer to a request to claude."})
        , testCase "the board says that a worker is held back, which nobody is told" $
            withLedger \shared -> withLedger \own -> do
                silent <- newTVarIO (Just Held{since = minutes 80, awaited = "the plan's pace"})
                (_, _, workers) <- pretending (readTVarIO silent)
                _ <- write shared [] "sow"
                let Agent hears = hearingFrom shared "Patricia"
                    states wanted = eventually (show wanted) shared ((\all' -> map (stateOf all') all') . tasksIn <$> (Kushim.lookup board >>= mapM_ Kushim.at >> Kushim.query mempty)) (== [wanted])
                withAsync (running 0.05 workers (pure 1) shared) \_ -> withAsync (hears own) \_ -> do
                    states ("waits for the plan's pace since " <> Text.takeEnd 5 (Moment.shown (minutes 80)))
                    threadDelay 300_000
                    Kushim.transact own (Kushim.lookup "Patricia") >>= (@?= Nothing)
                    atomically (writeTVar silent Nothing)
                    states "is worked on"
        , testCase "with room for one, the worker that began first goes on and the later one waits until there is room again, also over a restart, and a resident never waits" $
            withLedger \shared -> withLedger \early -> withLedger \late -> withLedger \residents -> withReplies echoing \url _ -> do
                digging <- write shared [] "dig"
                sowing <- write shared [] "sow"
                say' shared sowing "begun" ""
                say' shared digging "begun" ""
                accounts <- newTVarIO (unknown 1)
                let paced ref ledger = work ledger (Mark (nameOf ref)) (agentWith (\chosen -> chosen{before = keeping 0.02 (isHeld (readTVarIO accounts) (\act -> act shared) (nameOf ref))}) url \_ -> pure "")
                    waits = Kushim.transact late (map (.event.text) <$> Kushim.query (Kushim.ofKind ".held-back"))
                tell early (Mark (nameOf sowing)) "a person" "sow"
                tell late (Mark (nameOf digging)) "a person" "dig"
                timeout 10_000_000 (paced sowing early) >>= (@?= Just (Said "did sow"))
                timeout 1_000_000 (paced digging late) >>= (@?= Nothing)
                waits >>= (@?= ["the plan's pace"])
                atomically (writeTVar accounts (unknown 0))
                tell residents "nammu" "a person" "sow"
                timeout 10_000_000 (work residents "nammu" (answers url)) >>= (@?= Just (Said "did sow"))
                withAsync (paced digging late) \going -> do
                    threadDelay 500_000
                    waits >>= (@?= ["the plan's pace"])
                    poll going >>= assertBool "it didn't wait" . null
                    atomically (writeTVar accounts (unknown 2))
                    timeout 10_000_000 (wait going) >>= (@?= Just (Said "did dig"))
        , testCase "nobody is held if relayer or the board can't be asked, and with no room everyone is" $
            withLedger \shared -> do
                sowing <- write shared [] "sow"
                say' shared sowing "begun" ""
                let reach :: Opening
                    reach act = act shared
                    lost :: Opening
                    lost _ = ioError (userError "no way there")
                isHeld (pure (unknown 0)) reach (nameOf sowing) >>= (@?= True)
                isHeld (ioError (userError "no relayer")) reach (nameOf sowing) >>= (@?= False)
                isHeld (pure (unknown 0)) lost (nameOf sowing) >>= (@?= False)
        , testCase "workers leave a reserve of the week and of the five hours, but for what is left of it in the week's last hours" $ do
            let time = posixSecondsToUTCTime 1_000_000
                at five used hours = round' (room time [Account{name = "a", fiveHours = Just Window{used = five, resets = addUTCTime 3600 time}, week = Just Window{used, resets = addUTCTime (hours * 3600) time}}])
            at 0 0 168 @?= 1
            at 0 0.45 84 @?= 1
            at 0 workersShare 84 @?= 0
            at 0 0.95 84 @?= 0
            at 0 workersShare 12 @?= 0
            assertBool "nothing of what is left is spent" (at 0 0.95 3 > 1)
            at 0 1 1 @?= 0
            at workersShare 0 84 @?= 0
            -- one that is over its share takes nothing from another
            round' (room time [Account{name = name', fiveHours = Nothing, week = Just Window{used, resets = addUTCTime (84 * 3600) time}} | (name', used) <- [("a", 1), ("b", 0.45)]]) @?= 1
        , testCase "there is a place for one until there is room for less than half of one" $ do
            let time = posixSecondsToUTCTime 1_000_000
                -- half of a week is left
                at used = placesFor time [Account{name = "a", fiveHours = Nothing, week = Just Window{used, resets = addUTCTime (84 * 3600) time}}]
            map at [0.44, 0.46, 0.67, 0.68, 0.9] @?= [1, 1, 1, 0, 0]
            map at [0.23, 0.22] @?= [1, 2]
        , testCase "the workers' share of a week that is used faster than it passes ends before that does" $ do
            let time = posixSecondsToUTCTime 1_000_000
                week used left = Window{used, resets = addUTCTime (left * 24 * 3600) time}
            usedUpAt time (week 0.45 5) @?= Just (addUTCTime (2 * 24 * 3600) time)
            usedUpAt time (week 0.45 3) @?= Nothing
            usedUpAt time (week 0 7) @?= Nothing
            usedUpAt time (week 0.9 (-1)) @?= Nothing
        , testCase "there is room for a worker on an account that is where the week is, for more if much is left, and for none near the five hours' limit" $ do
            let time = posixSecondsToUTCTime 1_000_000
                week used left = Window{used, resets = addUTCTime (left * 7 * 24 * 3600) time}
                account five all' = Account{name = "a", fiveHours = Just Window{used = five, resets = addUTCTime 3600 time}, week = Just all'}
            round' (room time [account 0 (week 0.45 0.5)]) @?= 1
            round' (room time [account 0 (week 0.18 0.2), account 0 (week 0.81 0.5)]) @?= 4.2
            round' (room time [account 0.95 (week 0.2 0.2)]) @?= 0
            round' (room time [Account{name = "a", fiveHours = Nothing, week = Nothing}]) @?= 1
        ]
  where
    minutes count = Moment (utcToZonedTime utc (addUTCTime (60 * count) (posixSecondsToUTCTime 1_000_000)))
    -- an account whose windows are unknown has room for one
    unknown count = replicate count Account{name = "a", fiveHours = Nothing, week = Nothing}
    round' value = fromIntegral (round (10 * value) :: Int) / 10 :: Double

-- | Workers that each end when they are let, with what is given, and are as silent as this says; and what each was told.
pretending :: IO (Maybe Silence) -> IO (TVar (Map.Map Ref Outcome), TVar (Map.Map Ref [Text]), Workers)
pretending silence' = do
    gates <- newTVarIO mempty
    heard <- newTVarIO mempty
    let run it = atomically do
            ends <- readTVar gates
            outcome <- maybe retry pure (Map.lookup it.ref ends)
            outcome <$ writeTVar gates (Map.delete it.ref ends)
        hears it text = atomically (modifyTVar' heard (Map.insertWith (flip (<>)) it.ref [text]))
    pure (gates, heard, Workers{tell = hears, run, end = \_ -> pure (), silent = const silence', post = \_ _ -> pure ()})

finish :: TVar (Map.Map Ref Outcome) -> Ref -> Outcome -> IO ()
finish gates it outcome = atomically (modifyTVar' gates (Map.insert it outcome))

write :: Ledger -> [Ref] -> Text -> IO Ref
write shared after text = now >>= \at -> Kushim.transact shared (Kushim.extend board (taskEvent "Patricia" after at text))

say' :: Ledger -> Ref -> Text -> Text -> IO ()
say' shared ref kind text = do
    at <- now
    Kushim.transact shared (Kushim.lookup board >>= mapM_ Kushim.at >> filter ((== ref) . (.ref)) . tasksIn <$> Kushim.query mempty) >>= mapM_ \it -> Kushim.transact shared (Kushim.extend board (saidOf kind it "Patricia" at text))

-- | Waits until the tasks stand so.
until' :: Ledger -> [Standing] -> IO ()
until' shared wanted = eventually (show wanted) shared (map (.standing) . tasksIn <$> (Kushim.lookup board >>= mapM_ Kushim.at >> Kushim.query mempty)) (== wanted)

-- | Waits until what is read is so.
eventually :: String -> Ledger -> Transaction RO a -> (a -> Bool) -> IO ()
eventually what ledger reading isSo = do
    reached <- timeout 10_000_000 (Kushim.transact ledger (reading >>= \found -> unless (isSo found) Kushim.retry))
    assertBool ("it never came to this: " <> what) (isJust reached)

-- | Says that it did the last thing it was told.
echoing :: Seen -> IO Reply
echoing seen = pure (Stream (stream (saying ("did " <> lastTold (shown seen.body)))))
  where
    lastTold body = snd (maximum [(Text.length (fst (Text.breakOnEnd word body)), word) | word <- ["dig", "sow"], word `Text.isInfixOf` body])

-- | A call first, and then an end, each after a while.
slowly :: Seen -> IO Reply
slowly seen = do
    threadDelay 100_000
    pure (Stream (stream (if "tool_result" `Text.isInfixOf` shown seen.body then saying "Done." else callingTool)))

answers :: Text -> Mark -> Agent
answers url = agentOf url (\_ -> pure "")

calls :: Text -> IORef [()] -> Mark -> Agent
calls url ran = agentOf url \_ -> do
    atomicModifyIORef' ran (\earlier -> (() : earlier, ()))
    threadDelay 200_000
    pure "ok"

agentOf :: Text -> (Text -> IO Text) -> Mark -> Agent
agentOf = agentWith id

agentWith :: (Model -> Model) -> Text -> (Text -> IO Text) -> Mark -> Agent
agentWith changed url evaluate = prompt [("prompt", "You work.")] <> conversation chosen tool (prompted (Folding.past chosen))
  where
    chosen = changed (model Endpoint{url = url <> "/v1", key = NoKey, kind = Messages} "claude")
    tool = Tool.Tool{name = "haskell", description = "Runs code.", schema = Aeson.object ["type" .= ("object" :: Text)], whileRunning = \_ -> "Still running.", opened = \_ _ use -> use Tool.Calls{run = \_ arguments -> (\output -> Tool.Answer{failed = False, fields = [], output}) <$> evaluate (shown arguments), resume = \_ -> pure Nothing, forget = \_ _ -> pure ()}}

withLedger :: (Ledger -> IO a) -> IO a
withLedger action = withSystemTempDirectory "worker" \directory -> Kushim.withLedger (directory </> "ledger.db") action

shown :: (Aeson.ToJSON value) => value -> Text
shown = decodeUtf8 . Lazy.toStrict . Aeson.encode

saying :: Text -> [Value]
saying text =
    [ Aeson.object ["type" .= ("content_block_start" :: Text), "index" .= (0 :: Int), "content_block" .= Aeson.object ["type" .= ("text" :: Text), "text" .= text]]
    , Aeson.object ["type" .= ("content_block_stop" :: Text), "index" .= (0 :: Int)]
    ]

callingTool :: [Value]
callingTool =
    [ Aeson.object ["type" .= ("content_block_start" :: Text), "index" .= (0 :: Int), "content_block" .= Aeson.object ["type" .= ("tool_use" :: Text), "id" .= ("a" :: Text), "name" .= ("haskell" :: Text)]]
    , Aeson.object ["type" .= ("content_block_delta" :: Text), "index" .= (0 :: Int), "delta" .= Aeson.object ["type" .= ("input_json_delta" :: Text), "partial_json" .= ("{\"code\": \"go\"}" :: Text)]]
    , Aeson.object ["type" .= ("content_block_stop" :: Text), "index" .= (0 :: Int)]
    ]

stream :: [Value] -> [ByteString]
stream = ending "end_turn"

ending :: Text -> [Value] -> [ByteString]
ending reason blocks =
    Lazy.toStrict . Aeson.encode
        <$> [Aeson.object ["type" .= ("message_start" :: Text), "message" .= Aeson.object ["model" .= ("claude" :: Text), "usage" .= Aeson.object []]]]
            <> blocks
            <> [Aeson.object ["type" .= ("message_delta" :: Text), "delta" .= Aeson.object ["stop_reason" .= reason], "usage" .= Aeson.object ["output_tokens" .= (5 :: Int)]]]
