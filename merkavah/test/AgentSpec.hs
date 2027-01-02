-- | Agents on a ledger, with a fake model.
module AgentSpec (tests) where

import Control.Concurrent (mkWeakThreadId, myThreadId, threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Monad (guard, void, when)
import Data.Aeson (Value (..), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (for_, toList)
import Data.IORef (atomicModifyIORef', modifyIORef, newIORef, readIORef)
import Data.List (group, isPrefixOf, nub)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Time (LocalTime (..), NominalDiffTime, TimeOfDay (..), addUTCTime, dayOfWeek, defaultTimeLocale, formatTime, getCurrentTime, utcToLocalZonedTime, zonedTimeToLocalTime)
import Data.Word (Word64)
import FakeServer
import Goat
import Haskcord qualified
import Kushim (Entry (..), Event (..), Ledger, ofKind, written)
import Kushim qualified
import Merkavah
import Merkavah.Agent (awaitOn)
import Merkavah.Alarm qualified as Alarm
import Merkavah.Channel.Internal qualified as Channel
import Merkavah.Conversation (isResting)
import Merkavah.Discord.Internal qualified as Discord
import Merkavah.Event hiding (asked, ended, running)
import Merkavah.Event qualified as Event
import Merkavah.Inference qualified as Inference
import Merkavah.Inference.Metadata (CachePricing (..))
import Merkavah.KeepWarm (keepWarmAt, worthwhile)
import Merkavah.Listening qualified as Listening
import Merkavah.Me (meOn)
import Merkavah.Memory.Folding qualified as Folding
import Merkavah.Moment (Moment (..), instant, now)
import Merkavah.Moment qualified as Moment
import Merkavah.Picture (Blob (..), Files (..), filesIn)
import Merkavah.Replumb.Kept qualified as Kept
import Merkavah.Run (end, fork, tell)
import Merkavah.Tool qualified as Tool
import Merkavah.View qualified as View
import Network.HTTP.Types (status500)
import Replumb.Client (Snapshot (..))
import Replumb.Client qualified as Replumb
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Mem (performMajorGC)
import System.Mem.Weak (deRefWeak)
import System.Process (callProcess)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "agents"
        [ testCase "a turn calls the tool and ends with an answer, and each request has the one before it as it was" $
            withLedger \ledger ->
                answers [Stream (stream [calling "a" "6 * 7"]), Stream (stream [calling "b" "show 42"]), Stream (stream [saying "It's 42."])] >>= \replies -> withReplies replies \url seen ->
                    running ledger (nammu url (\_ -> pure "42")) do
                        tell ledger "nammu" "ninshubur" "What's 6 * 7?"
                        ended ledger "nammu" 3
                        -- a call runs from when it is there, so its answer may come before the end of the response
                        let endedFirst = \case
                                "result" : ".answered" : later -> ".answered" : "result" : endedFirst later
                                kind : later -> kind : endedFirst later
                                [] -> []
                        branchKinds ledger "nammu" >>= (@?= ["told", ".woken", ".request", "call", ".answered", "result", ".request", "call", ".answered", "result", ".request", "said", ".answered"]) . endedFirst
                        [first, second, third] <- map conversationOf <$> seen
                        assertBool "a request doesn't begin as the one before" (first `isPrefixOf` second && second `isPrefixOf` third)
                        assertBool "the tool's answer isn't in the second" ("42" `Text.isInfixOf` shown (drop (length first) second))
        , testCase "each title of a thought is on the ledger as it comes, and the model sees the thought alone" $
            withLedger \ledger -> do
                let titled index =
                        [ Aeson.object ["type" .= ("content_block_start" :: Text), "index" .= index, "content_block" .= Aeson.object ["type" .= ("thinking" :: Text), "thinking" .= ("" :: Text), "signature" .= ("" :: Text)]]
                        , delta index ["type" .= ("thinking_delta" :: Text), "thinking" .= ("Counting the goats.\n" :: Text)]
                        , delta index ["type" .= ("thinking_delta" :: Text), "thinking" .= ("" :: Text)]
                        , delta index ["type" .= ("thinking_delta" :: Text), "thinking" .= ("Counting the sacks.\n" :: Text)]
                        , delta index ["type" .= ("signature_delta" :: Text), "signature" .= ("sig" :: Text)]
                        , Aeson.object ["type" .= ("content_block_stop" :: Text), "index" .= index]
                        ]
                    delta index fields = Aeson.object ["type" .= ("content_block_delta" :: Text), "index" .= (index :: Int), "delta" .= Aeson.object fields]
                replies <- answers [Stream (stream [titled, calling "a" "1"]), Stream (stream [saying "Nine."])]
                withReplies replies \url seen -> running ledger (agentOf (small url){thoughts = Titles} (\_ -> pure "9")) do
                    tell ledger "nammu" "ninshubur" "How many goats?"
                    ended ledger "nammu" 2
                    onLedger ledger "nammu" (map (\entry -> (entry.event.kind, entry.event.text)) <$> Kushim.query (ofKinds [".thinking", "thought"]))
                        >>= (@?= [(".thinking", "Counting the goats."), (".thinking", "Counting the sacks."), ("thought", "Counting the goats.\nCounting the sacks.\n")])
                    requests <- map (shown . conversationOf) <$> seen
                    map (Text.count "Counting the goats") requests @?= [0, 1]
        , testCase "a request that failed is sent again" $
            withLedger \ledger -> do
                replies <- answers [Failure status500 "overloaded", Stream (stream [saying "Here."])]
                withReplies replies \url _ -> running ledger (nammu url (\_ -> pure "")) do
                    tell ledger "nammu" "ninshubur" "Are you there?"
                    ended ledger "nammu" 1
                    branchKinds ledger "nammu" >>= (@?= ["told", ".woken", ".request", ".failed", "said", ".answered"])
        , testCase "what comes before a request holds it back, which the ledger says once, also over a restart, while a call goes on" $
            withLedger \ledger -> do
                replies <- answers [Stream (stream [calling "a" "6 * 7"]), Stream (stream [saying "It's 42."])]
                isOpen <- newTVarIO True
                evaluated <- newEmptyMVar
                withReplies replies \url seen -> do
                    let held say = readTVarIO isOpen >>= \open -> when (not open) (say "the harvest" >> threadDelay 20_000 >> held say)
                        agent = agentOf (small url){before = held} \_ -> "42" <$ (atomically (writeTVar isOpen False) >> threadDelay 300_000 >> putMVar evaluated ())
                        waits = map (.event.text) <$> onLedger ledger "nammu" (Kushim.query (ofKind ".held-back"))
                        isWaiting = void (timeout 20_000_000 (awaitOn ledger "nammu" (listToMaybe <$> Kushim.query (ofKind ".held-back")))) >> threadDelay 200_000
                    running ledger agent do
                        tell ledger "nammu" "ninshubur" "What's 6 * 7?"
                        takeMVar evaluated
                        isWaiting
                        waits >>= (@?= ["the harvest"])
                    running ledger agent do
                        threadDelay 300_000
                        waits >>= (@?= ["the harvest"])
                        length <$> seen >>= (@?= 1)
                        atomically (writeTVar isOpen True)
                        ended ledger "nammu" 2
                        drop 6 <$> branchKinds ledger "nammu" >>= (@?= [".held-back", ".request", "said", ".answered"])
                        requests <- seen
                        map (Text.count "the harvest" . shown . conversationOf) requests @?= [0, 0]
        , testCase "a fold waits for what comes before a request too" $
            withLedger \ledger -> do
                count <- newTVarIO (0 :: Int)
                withReplies (\_ -> pure (Stream (stream [saying "Noted."]))) \url _ -> do
                    let held _ = atomically (modifyTVar' count (+ 1))
                        chosen = (small url){before = held}
                    running ledger (agentOf chosen (\_ -> pure "") <> Folding.writeFolds chosen) do
                        mapM_ (\turn -> tell ledger "nammu" "ninshubur" (Text.replicate 6 numbers) >> ended ledger "nammu" turn) [1 .. 3]
                        foldedOf ledger "nammu" 1
                        made <- readTVarIO count
                        assertBool ("only " <> show made <> " were held back") (made > 3)
        , testCase "what a mark in a message pointed at when it was said is in the request, and stays that" $
            withLedger \ledger ->
                withReplies (\_ -> pure (Stream (stream [saying "Noted."]))) \url seen -> running ledger (nammu url (\_ -> pure "")) do
                    let task text = Kushim.transact ledger (Kushim.append Nothing (newEvent "said" [("by", "Ada")] text) >>= Kushim.mark "tasks")
                    task "Enki feeds the goats."
                    tell ledger "nammu" "ninshubur" "Look: ![who's on what](mark:tasks)"
                    ended ledger "nammu" 1
                    task "Nobody feeds the goats."
                    tell ledger "nammu" "ninshubur" "And now?"
                    ended ledger "nammu" 2
                    requests <- map (shown . conversationOf) <$> seen
                    map (Text.count "said by=Ada\\n  Enki feeds the goats.") requests @?= [1, 1]
                    map (Text.count "Nobody feeds") requests @?= [0, 0]
        , testCase "at a usage limit an agent waits until it ends, and says so, or until it is woken" $
            withLedger \ledger -> do
                replies <- answers [Limit 3600, Stream (stream [saying "Here."]), Stream (stream [saying "Still here."])]
                withReplies replies \url seen -> running ledger (nammu url (\_ -> pure "")) do
                    tell ledger "nammu" "ninshubur" "Are you there?"
                    (_, failure) <- timeout 20_000_000 (awaitOn ledger "nammu" (listToMaybe <$> Kushim.query (ofKind ".failed"))) >>= maybe (assertFailure "it doesn't fail") pure
                    assertBool (Text.unpack failure.event.text) ("to be asked again at 2" `Text.isPrefixOf` failure.event.text && "used up" `Text.isSuffixOf` failure.event.text)
                    threadDelay 3_000_000
                    length <$> seen >>= (@?= 1)
                    tell ledger "nammu" "ninshubur" "And now?"
                    ended ledger "nammu" 2
        , testCase "a cache is kept warm by the last request, while that costs less than writing it, and the context isn't made anew" $
            withLedger \ledger -> do
                let reply = pure . Stream . cachedStream
                withReplies (\seen -> reply (if maxTokens seen == Just (Number 1) then [("cache_read_input_tokens", 30_000)] else [("cache_creation_input_tokens", 30_000)])) \url seen -> do
                    let chosen = (small url){cached = 5}
                        pricing = CachePricing{timeToLive = 5, writeMultiplier = 2, readMultiplier = 1}
                    running ledger (agentOf chosen (\_ -> pure "") <> keepWarmAt pricing chosen) do
                        tell ledger "nammu" "ninshubur" "Good night."
                        ended ledger "nammu" 1
                        void (timeout 20_000_000 (awaitOn ledger "nammu" (guard . (== 2) . length <$> Kushim.query (ofKind ".refreshed"))))
                        tell ledger "nammu" "ninshubur" "Good morning."
                        ended ledger "nammu" 2
                        first : later <- seen
                        let (refreshes, others) = splitAt 2 later
                        map withoutLimit refreshes @?= replicate 2 (withoutLimit first)
                        map maxTokens refreshes @?= replicate 2 (Just (Number 1))
                        map isRewritten <$> onLedger ledger "nammu" (Kushim.query (ofKind ".request")) >>= (@?= [True, False])
                        length others @?= 1
        , testCase "a cache is worth keeping until it has cost as much as writing it, and one that is lost twice isn't" do
            let pricing = CachePricing{timeToLive = 3600, writeMultiplier = 2, readMultiplier = 0.1}
                asked = Inference.Usage{input = 3, cacheRead = 90_000, cacheWrite = 10_000, output = 500}
                read' = Inference.Usage{input = 0, cacheRead = 100_000, cacheWrite = 0, output = 1}
                lost = read'{Inference.cacheRead = 0, Inference.cacheWrite = 100_000}
                worth = worthwhile pricing asked
            map (worth . (`replicate` read')) [0, 19, 20] @?= [True, True, False]
            worth (replicate 19 read' <> [lost]) @?= True
            worth [lost, read', lost] @?= False
            worthwhile pricing asked{Inference.cacheRead = 0, Inference.cacheWrite = 0} [] @?= False
        , testCase "an agent that was stopped in a request sends it again, and one that had begun to be answered goes on" $
            withLedger \ledger ->
                answers [Stream (stream [saying "On I go."])] >>= \replies -> withReplies replies \url seen -> do
                    tell ledger "nammu" "ninshubur" "Go."
                    at <- now
                    request' <- Kushim.transact ledger do
                        Kushim.extend "nammu" (request at "claude" Low [] 0 [])
                    void (Kushim.transact ledger (mapM_ (Kushim.extend "nammu") (output request' (Inference.Assistant [Inference.Text "I was"]))))
                    running ledger (nammu url (\_ -> pure "")) do
                        ended ledger "nammu" 2
                        [sent] <- seen
                        assertBool "it isn't told that it was broken off" ("broke off" `Text.isInfixOf` shown (conversationOf sent))
        , testCase "a call that was running when the agent stopped isn't run again" $
            withLedger \ledger -> do
                replies <- answers [Stream (stream [calling "a" "launch"]), Stream (stream [saying "Lost."])]
                withReplies replies \url seen -> do
                    begun <- newEmptyMVar
                    running ledger (nammu url (\_ -> putMVar begun () >> threadDelay 60_000_000 >> pure "")) do
                        tell ledger "nammu" "ninshubur" "Launch it."
                        takeMVar begun
                    running ledger (nammu url (\_ -> assertFailure "it ran again")) do
                        ended ledger "nammu" 2
                        requests <- seen
                        assertBool "the model isn't told that it's lost" ("its answer is lost" `Text.isInfixOf` shown (concatMap conversationOf (drop 1 requests)))
        , testCase "the calls of a past that was brought over aren't run, and the first of its own is" $
            withLedger \ledger -> do
                replies <- answers [Stream (stream [calling "a" "count the sacks"]), Stream (stream [saying "Seven."])]
                withReplies replies \url _ -> do
                    ran <- newIORef []
                    Kushim.transact ledger do
                        call <- Kushim.extend "nammu" (newEvent "call" [("tool", "haskell"), (".id", "v2-1")] "{\"code\": \"launch the goat\"}")
                        void (Kushim.extend "nammu" (newEvent "result" [(".call", written call), (".id", "v2-1")] "It flew."))
                    tell ledger "nammu" "ninshubur" "How many sacks?"
                    running ledger (nammu url (\code -> modifyIORef ran (code :) >> pure "7")) (ended ledger "nammu" 2)
                    readIORef ran >>= (@?= ["{\"code\":\"count the sacks\"}"])
        , testCase "an agent that is new on a ledger has nothing to do with the calls of another" $
            withLedger \ledger -> do
                replies <- answers [Stream (stream [calling "a" "launch"])]
                withReplies replies \url _ -> do
                    begun <- newEmptyMVar
                    running ledger (\_ -> nammu url (\_ -> putMVar begun () >> threadDelay 60_000_000 >> pure "") "other") do
                        tell ledger "other" "ninshubur" "Launch it."
                        takeMVar begun
                    running ledger (nammu url (\_ -> pure "")) (threadDelay 500_000)
                    branchKinds ledger "nammu" >>= (@?= [])
        , testCase "an agent that is spoken to while a call runs answers, and the call's answer wakes it later" $
            withLedger \ledger -> do
                replies <- answers [Stream (stream [calling "a" "launch"]), Stream (stream [saying "It's on its way."]), Stream (stream [saying "It landed."])]
                withReplies replies \url seen -> do
                    begun <- newEmptyMVar
                    landed <- newEmptyMVar
                    running ledger (nammu url (\_ -> putMVar begun () >> takeMVar landed)) do
                        tell ledger "nammu" "ninshubur" "Launch it."
                        takeMVar begun
                        tell ledger "nammu" "ninshubur" "How is it going?"
                        ended ledger "nammu" 2
                        putMVar landed "Touchdown."
                        ended ledger "nammu" 3
                        [_, second, third] <- map conversationOf <$> seen
                        assertBool "the call isn't said to be running" ("Still running." `Text.isInfixOf` shown second)
                        assertBool "the late answer isn't there" ("Touchdown." `Text.isInfixOf` shown (drop (length second) third) && second `isPrefixOf` third)
        , testCase "a model that takes late results waits for one by a call that ends its turn, and gets it as its call's own" $
            withLedger \ledger -> do
                replies <- answers [Stream (stream [calling "a" "launch"]), Stream (stream [callingTool "wait" "b" ""]), Stream (stream [saying "It landed."])]
                withReplies replies \url seen -> do
                    begun <- newEmptyMVar
                    landed <- newEmptyMVar
                    running ledger (agentOf (small url){lateResults = Native} (\_ -> putMVar begun () >> takeMVar landed)) do
                        tell ledger "nammu" "ninshubur" "Launch it."
                        takeMVar begun
                        tell ledger "nammu" "ninshubur" "How is it going?"
                        ended ledger "nammu" 2
                        putMVar landed "Touchdown."
                        ended ledger "nammu" 3
                        [_, second, third] <- map conversationOf <$> seen
                        assertBool "the call isn't said to be running" ("\"status\":\"running\"" `Text.isInfixOf` shown second)
                        assertBool "the late answer isn't its call's" (any (\block -> all (`Text.isInfixOf` shown block) ["Touchdown.", "tool_result"]) third)
        , testCase "a call that is to be answered later lets the model go on without a word from anyone" $
            withLedger \ledger -> do
                let launch = callingWith "haskell" "a" (Aeson.object ["code" .= ("launch" :: Text), "later" .= True])
                replies <- answers [Stream (stream [launch]), Stream (stream [saying "It's on its way."]), Stream (stream [saying "It landed."])]
                withReplies replies \url seen -> do
                    landed <- newEmptyMVar
                    running ledger (nammu url (\_ -> takeMVar landed)) do
                        tell ledger "nammu" "ninshubur" "Launch it."
                        ended ledger "nammu" 2
                        putMVar landed "Touchdown."
                        ended ledger "nammu" 3
                        [_, second, third] <- map conversationOf <$> seen
                        assertBool "the call isn't said to be running" ("Still running." `Text.isInfixOf` shown second)
                        assertBool "the late answer isn't there" ("Touchdown." `Text.isInfixOf` shown third)
        , testCase "calls side by side are answered in one request, once the slowest is done, and until then the agent doesn't rest" $
            withLedger \ledger -> do
                replies <- answers [Stream (stream [calling "a" "one", calling "b" "slow", calling "c" "three"]), Stream (stream [saying "Done."])]
                withReplies replies \url seen -> do
                    landed <- newEmptyMVar
                    running ledger (nammu url (\code -> if "slow" `Text.isInfixOf` code then takeMVar landed else pure "Quick.")) do
                        tell ledger "nammu" "ninshubur" "Go."
                        ended ledger "nammu" 1
                        happens ledger "result" 2
                        threadDelay 500_000
                        length <$> seen >>= (@?= 1)
                        onLedger ledger "nammu" isResting >>= (@?= False)
                        putMVar landed "Slow."
                        ended ledger "nammu" 2
                        onLedger ledger "nammu" isResting >>= (@?= True)
                        [_, second] <- map (shown . conversationOf) <$> seen
                        (Text.count "Quick." second, Text.count "Slow." second, Text.count "Still running." second) @?= (2, 1, 0)
        , testCase "a late result wakes the agent, also while another call of the same answer goes on" $
            withLedger \ledger -> do
                let build = callingWith "haskell" "b" (Aeson.object ["code" .= ("build" :: Text), "later" .= True])
                replies <- answers [Stream (stream [calling "a" "look", build]), Stream (stream [saying "I wait."]), Stream (stream [saying "I see."])]
                withReplies replies \url seen -> do
                    looked <- newEmptyMVar
                    running ledger (nammu url (\code -> if "look" `Text.isInfixOf` code then takeMVar looked else threadDelay 60_000_000 >> pure "")) do
                        tell ledger "nammu" "ninshubur" "Go."
                        ended ledger "nammu" 2
                        happens ledger "running" 2
                        putMVar looked "A goat."
                        ended ledger "nammu" 3
                        happens ledger "running" 2
                        [_, second, third] <- map conversationOf <$> seen
                        assertBool "the late answer isn't there" ("A goat." `Text.isInfixOf` shown (drop (length second) third) && second `isPrefixOf` third)
        , testCase "a late result that comes during an answer is in the request after it" $
            withLedger \ledger -> do
                replies <- answers [Stream (stream [calling "a" "launch"]), Stream (stream [saying "It's on its way."]), Stream (stream [saying "It landed."])]
                begun <- newEmptyMVar
                landed <- newEmptyMVar
                let during sent = do
                        reply <- replies sent
                        let isSecond = "Still running." `Text.isInfixOf` shown (conversationOf sent) && not ("Touchdown." `Text.isInfixOf` shown (conversationOf sent))
                        reply <$ when isSecond (putMVar landed "Touchdown." >> happens ledger "result" 1)
                withReplies during \url seen ->
                    running ledger (nammu url (\_ -> putMVar begun () >> takeMVar landed)) do
                        tell ledger "nammu" "ninshubur" "Launch it."
                        takeMVar begun
                        tell ledger "nammu" "ninshubur" "How is it going?"
                        ended ledger "nammu" 3
                        [_, second, third] <- map conversationOf <$> seen
                        assertBool "the late answer isn't there" ("Touchdown." `Text.isInfixOf` shown (drop (length second) third) && second `isPrefixOf` third)
        , testCase "a call that goes on while the agent is stopped is answered once, whether its stub was sent or not" $
            for_ [False, True] \isSent -> withLedger \ledger -> do
                replies <- answers ([Stream (stream [calling "a" "launch"])] <> [Stream (stream [saying "It's on its way."]) | isSent] <> [Stream (stream [saying "It landed."])])
                withReplies replies \url seen -> do
                    begun <- newEmptyMVar
                    landed <- newEmptyMVar
                    let before = if isSent then 2 else 1
                    running ledger (nammu url (\_ -> putMVar begun () >> threadDelay 60_000_000 >> pure "")) do
                        tell ledger "nammu" "ninshubur" "Launch it."
                        takeMVar begun
                        when isSent (tell ledger "nammu" "ninshubur" "How is it going?")
                        ended ledger "nammu" before
                    running ledger (agentUsing (Just <$> takeMVar landed) (Folding.past (small url)) (small url) (\_ -> assertFailure "it runs again")) do
                        threadDelay 500_000
                        length <$> seen >>= (@?= before)
                        putMVar landed "Touchdown."
                        ended ledger "nammu" (before + 1)
                    kinds <- branchKinds ledger "nammu"
                    (length (filter (== "running") kinds), length (filter (== "result") kinds)) @?= (if isSent then 1 else 0, 1)
                    assertBool "the answer isn't there" . ("Touchdown." `Text.isInfixOf`) . shown . conversationOf . last =<< seen
        , testCase "an agent that was stopped between a result and the request with it makes that once, whether the result is late or not" $
            for_ [(1, False), (2, True)] \(allowed, isLate) -> withLedger \ledger -> do
                replies <- answers ([Stream (stream [calling "a" "launch"])] <> [Stream (stream [saying "It's on its way."]) | isLate] <> [Stream (stream [saying "It landed."])])
                withReplies replies \url seen -> do
                    count <- newIORef (0 :: Int)
                    begun <- newEmptyMVar
                    landed <- newEmptyMVar
                    let held _ = atomicModifyIORef' count (\so -> (so + 1, so)) >>= \so -> when (so >= allowed) (threadDelay 60_000_000)
                    running ledger (agentOf (small url){before = held} (\_ -> putMVar begun () >> takeMVar landed)) do
                        tell ledger "nammu" "ninshubur" "Launch it."
                        takeMVar begun
                        when isLate (tell ledger "nammu" "ninshubur" "How is it going?")
                        ended ledger "nammu" allowed
                        putMVar landed "Touchdown."
                        happens ledger "result" 1
                    length <$> seen >>= (@?= allowed)
                    running ledger (nammu url (\_ -> assertFailure "it runs again")) do
                        ended ledger "nammu" (allowed + 1)
                        threadDelay 300_000
                        requests <- map (shown . conversationOf) <$> seen
                        map (Text.count "Touchdown.") requests @?= replicate allowed 0 <> [1]
        , testCase "a ledger whose last call got its stub before the request goes on with that" $
            withLedger \ledger -> do
                replies <- answers [Stream (stream [calling "a" "launch"]), Stream (stream [saying "It's on its way."]), Stream (stream [saying "It landed."])]
                withReplies replies \url seen -> do
                    begun <- newEmptyMVar
                    landed <- newEmptyMVar
                    running ledger (nammu url (\_ -> putMVar begun () >> threadDelay 60_000_000 >> pure "")) do
                        tell ledger "nammu" "ninshubur" "Launch it."
                        takeMVar begun
                        ended ledger "nammu" 1
                    [call] <- onLedger ledger "nammu" (Kushim.query (ofKind "call"))
                    at <- now
                    _ <- Kushim.transact ledger (Kushim.extend "nammu" (Event.running call.ref "a" at "Still running."))
                    running ledger (agentUsing (Just <$> takeMVar landed) (Folding.past (small url)) (small url) (\_ -> assertFailure "it runs again")) do
                        ended ledger "nammu" 2
                        putMVar landed "Touchdown."
                        ended ledger "nammu" 3
                    happens ledger "running" 1
                    map (Text.count "Touchdown." . shown . conversationOf) <$> seen >>= (@?= [0, 0, 1])
        , testCase "a model that takes no late results is asked again only once the call has ended" $
            withLedger \ledger -> do
                replies <- answers [Stream (stream [calling "a" "launch"]), Stream (stream [saying "It landed."])]
                withReplies replies \url seen -> do
                    begun <- newEmptyMVar
                    landed <- newEmptyMVar
                    running ledger (agentOf (small url){lateResults = Unsupported} (\_ -> putMVar begun () >> takeMVar landed)) do
                        tell ledger "nammu" "ninshubur" "Launch it."
                        takeMVar begun
                        tell ledger "nammu" "ninshubur" "How is it going?"
                        threadDelay 1_000_000
                        length <$> seen >>= (@?= 1)
                        putMVar landed "Touchdown."
                        ended ledger "nammu" 2
                        [_, second] <- map conversationOf <$> seen
                        assertBool "the answer and the question aren't there" (all (`Text.isInfixOf` shown second) ["Touchdown.", "How is it going?"])
        , testCase "a call that is asked to stop does" $
            withLedger \ledger -> do
                replies <- answers [Stream (stream [calling "a" "launch"]), Stream (stream [saying "Stopped."])]
                withReplies replies \url seen -> do
                    begun <- newEmptyMVar
                    running ledger (nammu url (\_ -> putMVar begun () >> threadDelay 60_000_000 >> pure "")) do
                        tell ledger "nammu" "ninshubur" "Launch it."
                        takeMVar begun
                        [call] <- onLedger ledger "nammu" (Kushim.query (ofKind "call"))
                        void (Kushim.transact ledger (Kushim.extend "nammu" (stop call.ref)))
                        ended ledger "nammu" 2
                        requests <- seen
                        assertBool "the model isn't told" ("It was stopped." `Text.isInfixOf` shown (concatMap conversationOf requests))
        , testCase "nothing is left of the thread of a call that was answered" $
            withLedger \ledger -> do
                replies <- answers [Stream (stream [calling "a" "launch"]), Stream (stream [saying "Done."])]
                withReplies replies \url _ -> do
                    answered' <- newEmptyMVar
                    let chosen = small url
                        tool = Tool.Tool{name = "haskell", description = "Runs code.", schema = Aeson.object ["type" .= ("object" :: Text)], whileRunning = \_ -> "", opened = \_ _ use -> use Tool.Calls{run = \_ _ -> pure (Tool.Answer False [] ""), resume = \_ -> pure Nothing, forget = \_ _ -> myThreadId >>= mkWeakThreadId >>= putMVar answered'}}
                        gone thread = performMajorGC >> deRefWeak thread >>= mapM_ (\_ -> threadDelay 100_000 >> gone thread)
                    running ledger (prompt [("prompt", "You are Nammu.")] <> conversation chosen tool (prompted (Folding.past chosen))) do
                        tell ledger "nammu" "ninshubur" "Launch it."
                        ended ledger "nammu" 2
                        takeMVar answered' >>= within . gone
        , testCase "a fork goes on from where it began, beside the original, until it is ended" $
            withLedger \ledger -> withReplies (\sent -> pure (Stream (stream [saying (if "count" `Text.isInfixOf` shown (conversationOf sent) then "Three." else "Hello.")]))) \url seen ->
                running ledger (withForks (nammu url (\_ -> pure ""))) do
                    tell ledger "nammu" "ninshubur" "Hello."
                    ended ledger "nammu" 1
                    fork ledger "nammu" Nothing "counter" "Please count the jars."
                    ended ledger "counter" 2
                    [first, second] <- map conversationOf <$> seen
                    assertBool "the fork's request doesn't begin as the original's" (first `isPrefixOf` second)
                    end ledger "counter"
                    tell ledger "counter" "ninshubur" "Still there?"
                    tell ledger "nammu" "ninshubur" "And you?"
                    ended ledger "nammu" 2
                    length <$> seen >>= (@?= 3)
        , testCase "alarms ring once, in the order they are due, and not once they are cancelled" $
            withLedger \ledger -> do
                time <- getCurrentTime
                Alarm.set (meOn ledger "nammu") "late" (addUTCTime -3600 time) "It's late."
                Alarm.set (meOn ledger "nammu") "tea" (addUTCTime 1 time) "Tea."
                Alarm.set (meOn ledger "nammu") "never" (addUTCTime 0.5 time) "Never."
                Alarm.cancel (meOn ledger "nammu") "never"
                running ledger (Alarm.ringing <> Alarm.ringing) do
                    threadDelay 2_000_000
                    map (.event.text) <$> onLedger ledger "nammu" (Kushim.query (ofKind "alarm")) >>= (@?= ["It's late.", "Tea."])
                    length <$> onLedger ledger "nammu" (Kushim.query (ofKind ".woken")) >>= (@?= 2)
        , testCase "a weekly alarm rings on its day, and not on another" $
            withLedger \ledger -> do
                due <- zonedTimeToLocalTime <$> (utcToLocalZonedTime . addUTCTime 2 =<< getCurrentTime)
                let today = dayOfWeek due.localDay
                    agent branch = Alarm.weekly today due.localTimeOfDay "Feed the goat." branch <> Alarm.weekly (succ today) due.localTimeOfDay{todSec = 0} "Shear the sheep." branch
                tell ledger "nammu" "ninshubur" "Good morning."
                running ledger agent (threadDelay 4_000_000)
                rung <- onLedger ledger "nammu" (Kushim.query (ofKind "alarm"))
                map (.event.text) rung @?= ["Feed the goat."]
        , testCase "a name after an @ is one's own only if it is whole" $
            [Channel.mentions name (Entry{ref = Kushim.Ref "", parent = Nothing, event = newEvent "said" [] text}) | (name, text) <- [("Nammu", "@nammu, hi"), ("Nammu", "hi @Nammu"), ("Nammu", "Nammu"), ("Nammu", "@Nammus"), ("Opus-5", "@Opus 5?"), ("Opus-5", "@Opus-5"), ("Opus-5", "@Opus 55")]] @?= [True, True, False, False, True, True, False]
        , testCase "an agent that can't hear a place is told once, and again only once it has heard something from there" $
            withLedger \ledger -> do
                let deaf = Listening.deaf ledger "nammu" "board" (ofKind "heard") "The road is flooded."
                    toldOf = length <$> onLedger ledger "nammu" (Kushim.query (ofKind "deaf"))
                deaf >> deaf
                toldOf >>= (@?= 1)
                _ <- Kushim.transact ledger (Kushim.extend "nammu" (newEvent "heard" [] "The goats are out."))
                deaf >> deaf
                toldOf >>= (@?= 2)
        , testCase "an agent that is called by an answer is told of the message of the thread that it wasn't shown, before it answers" $
            withLedger \ledger -> withReplies (\_ -> pure (Stream (stream [saying "Noted."]))) \url seen -> do
                onDiscord ledger "#barley" 40 1 "Ada" Nothing "Nine sacks came."
                onDiscord ledger "#barley" 35 2 "Ada" (Just 1) "Ten, I counted again."
                onDiscord ledger "#barley" 0 3 "Enki" (Just 1) "Nammu, are nine enough?"
                running ledger (onItsDiscord url) (ended ledger "nammu" 1)
                branchKinds ledger "nammu" >>= (@?= ["discord", "discord", ".woken", "unread", ".request", "said", ".answered"])
                unreadOf ledger >>= (@?= ["#barley: 1, by Ada"])
                requests <- map (shown . conversationOf) <$> seen
                map (Text.count "unread\\n- #barley: 1 since ") requests @?= [1]
        , testCase "no message is counted twice, nor one that the agent is shown later or said itself" $
            withLedger \ledger -> withReplies (\_ -> pure (Stream (stream [saying "Noted."]))) \url _ -> running ledger (onItsDiscord url) do
                onDiscord ledger "#barley" 40 1 "Ada" Nothing "Nine sacks came."
                caughtUp ledger
                tell ledger "nammu" "ninshubur" "Good morning."
                ended ledger "nammu" 1
                tell ledger "nammu" "ninshubur" "Good evening."
                ended ledger "nammu" 2
                unreadOf ledger >>= (@?= ["#barley: 1, by Ada"])
                onDiscord ledger "#goats" 2 2 "Ada" Nothing "They got out."
                caughtUp ledger
                onDiscord ledger "#goats" 1 3 "Enki" Nothing "Nammu, where are they?"
                ended ledger "nammu" 3
                onDiscord ledger "#wool" 0 4 "nammu" Nothing "Six fleeces."
                onDiscord ledger "#barley" 0 5 "Enki" Nothing "Ask Nammus."
                caughtUp ledger
                tell ledger "nammu" "ninshubur" "Good night."
                ended ledger "nammu" 4
                unreadOf ledger >>= (@?= ["#barley: 1, by Ada", "#barley: 1, by Enki"])
        , testCase "what an agent has read isn't counted, and what came there after that is, as is what came elsewhere" $
            withLedger \ledger -> withReplies (\_ -> pure (Stream (stream [saying "Noted."]))) \url _ -> running ledger (onItsDiscord url) do
                _ <- Kushim.transact ledger (Kushim.extend "nammu" (newEvent ".discord-joined" [("mirror", "nammu/discord")] ""))
                onDiscord ledger "#barley" 40 1 "Ada" Nothing "Nine sacks came."
                onDiscord ledger "#goats" 40 2 "Ada" Nothing "They got out."
                caughtUp ledger
                length <$> Discord.unread ledger "nammu" "#barley" >>= (@?= 1)
                onDiscord ledger "#barley" 35 3 "Enki" Nothing "Ten."
                caughtUp ledger
                tell ledger "nammu" "ninshubur" "Good morning."
                ended ledger "nammu" 1
                unreadOf ledger >>= (@?= ["#barley: 1, by Enki\n#goats: 1, by Ada"])
        , testCase "what comes during a turn that an agent isn't shown is told once something wakes it again, not before the next request" $
            withLedger \ledger -> do
                replies <- answers [Stream (stream [calling "a" "1"]), Stream (stream [calling "b" "2"]), Stream (stream [saying "Done."]), Stream (stream [saying "Noted."])]
                let missing number = onDiscord ledger "#barley" 0 number "Ada" Nothing "A sack came." >> caughtUp ledger >> pure ""
                    agent url = agentOf (small url) (\arguments -> missing (if "1" `Text.isInfixOf` arguments then 2 else 3)) <> Discord.passing (20 * 60) (const False)
                withReplies replies \url _ -> running ledger (agent url) do
                    void (missing 1)
                    tell ledger "nammu" "ninshubur" "Count them."
                    ended ledger "nammu" 3
                    unreadOf ledger >>= (@?= ["#barley: 1, by Ada"])
                    tell ledger "nammu" "ninshubur" "And now?"
                    ended ledger "nammu" 4
                    unreadOf ledger >>= (@?= ["#barley: 1, by Ada", "#barley: 2, by Ada"])
        , testCase "what an agent wasn't shown wakes it neither when it comes nor when it is counted, and outlasts a restart" $
            withLedger \ledger -> withReplies (\_ -> pure (Stream (stream [saying "Noted."]))) \url _ -> do
                onDiscord ledger "#barley" 40 1 "Ada" Nothing "Nine sacks came."
                running ledger (onItsDiscord url) (caughtUp ledger >> threadDelay 1_000_000)
                branchKinds ledger "nammu" >>= (@?= [])
                onDiscord ledger "#barley" 35 2 "Enki" Nothing "Ten."
                running ledger (onItsDiscord url) do
                    caughtUp ledger
                    tell ledger "nammu" "ninshubur" "Good morning."
                    ended ledger "nammu" 1
                running ledger (onItsDiscord url) (threadDelay 1_000_000)
                branchKinds ledger "nammu" >>= (@?= ["told", ".woken", "unread", ".request", "said", ".answered"])
                unreadOf ledger >>= (@?= ["#barley: 2, by Ada and Enki"])
        , testCase "a board that is gone holds nobody up, and what was said there before is counted" $
            withLedger \ledger -> withReplies (\_ -> pure (Stream (stream [saying "Noted."]))) \url _ -> do
                let granary = Channel.ledgerOf "granary"
                    called = Channel.mentions "Nammu"
                withLedger \board -> do
                    let says by text = now >>= \at -> Kushim.transact board (Kushim.extend "general" (Channel.said by Nothing at text))
                    _ <- says "Ada" "The barley came in."
                    running ledger (Channel.copying board granary (20 * 60) called) do
                        within (Kushim.transact ledger (Kushim.lookup "nammu/hears/granary" >>= maybe Kushim.retry (\_ -> pure ())))
                        out <- says "Ada" "The goats are out."
                        _ <- Kushim.transact board (Kushim.append (Just out) (newEvent "said" [("by", "Enki"), ("answers", written out)] "🐐"))
                        latest <- says "Enki" "Has Nammu seen them?"
                        within (Kushim.transact ledger (Kushim.lookup "nammu/hears/granary" >>= traverse Kushim.get >>= \reached -> waitUnless (reached >>= linked ".to") (Just latest)))
                running ledger (nammu url (\_ -> pure "") <> Channel.copyFrom granary (20 * 60) called) do
                    tell ledger "nammu" "ninshubur" "Good morning."
                    ended ledger "nammu" 1
                unreadOf ledger >>= (@?= ["general on granary: 2, by Ada and Enki, 1 with your name in them"])
        , testCase "a feed comes with what wakes an agent, not in the middle of a turn, and wakes it by itself never" $
            withLedger \ledger -> do
                -- it is there once the turn goes on
                let ready _ = "" <$ Kushim.transact ledger (Kushim.extend "nammu/channel-folds" (newEvent ".fold" [("in", "barley"), ("from", "2026-12-25 12:00"), (".messages", "1 Ada\n")] "Nine sacks came."))
                replies <- answers [Stream (stream [calling "a" "1"]), Stream (stream [saying "Done."]), Stream (stream [saying "Noted."]), Stream (stream [saying "Bye."])]
                withReplies replies \url _ -> running ledger (nammu url ready) do
                    tell ledger "nammu" "ninshubur" "Count them."
                    ended ledger "nammu" 2
                    threadDelay 500_000
                    tell ledger "nammu" "ninshubur" "And now?"
                    ended ledger "nammu" 3
                    tell ledger "nammu" "ninshubur" "Bye."
                    ended ledger "nammu" 4
                    filter (`elem` [".woken", "feed", ".request"]) <$> branchKinds ledger "nammu" >>= (@?= [".woken", ".request", ".request", ".woken", "feed", ".request", ".woken", ".request"])
        , testCase "of what an agent wasn't shown the places that name it come first, then the newest, and at most eight" $ do
            today <- now
            let Moment time = today
            earlier <- Moment <$> utcToLocalZonedTime (addUTCTime (-3 * 24 * 3600) (instant today))
            let passing at place by named = Entry{ref = Kushim.Ref "", parent = Nothing, event = newEvent ".missed" ([("place", place), ("by", by)] <> [("named", "yes") | named] <> timed at) ""}
                clock = Text.pack (formatTime defaultTimeLocale "%H:%M" time)
                unread = [passing earlier "#a\nb" "Ada" False, passing today "#a\nb" "Ada" True] <> [passing today "#busy" by False | by <- ["Ada", "Enki", "Nanna", "Enlil", "Ada"]] <> [passing today ("#" <> Text.show number) "Enki" False | number <- [1 .. 8 :: Int]]
            Text.lines (Listening.unreadIn today unread)
                @?= ["#a b: 2 since " <> Moment.shown earlier <> ", by Ada, 1 with your name in them"]
                <> ["#" <> Text.show number <> ": 1 since " <> clock <> ", by Enki" | number <- reverse [2 .. 8 :: Int]]
                <> ["and 2 more places"]
            Listening.unreadIn today (take 7 unread) @?= "#a b: 2 since " <> Moment.shown earlier <> ", by Ada, 1 with your name in them\n#busy: 5 since " <> clock <> ", by Ada, Enki, Nanna and 1 more"
        , testCase "of a ledger with channels one hears what calls one on any mark, with what was said on that line before it and for a while after it, once, and what came while one was down" $
            withLedger \ledger -> withLedger \board -> do
                start <- getCurrentTime
                let says mark minutes by text = do
                        at <- Moment <$> utcToLocalZonedTime (addUTCTime (60 * minutes) start)
                        Kushim.transact board (Kushim.extend mark (newEvent "said" (("by", by) : timed at) text))
                    called = Channel.mentions "Nammu"
                    agent = Channel.copying board (Channel.ledgerOf "board") (20 * 60) called <> Channel.wakeWhen called
                    heard = map (\message -> (known "in" message, message.event.text)) <$> onLedger ledger "nammu" (Kushim.query (ofKind "heard"))
                    hearing count = void (timeout 20_000_000 (awaitOn ledger "nammu" (guard . (>= count) . length <$> Kushim.query (ofKind "heard"))) >>= maybe (assertFailure "it isn't heard") pure)
                    goats = Just "board/goats"
                _ <- says "general" (-30) "Ada" "The barley came in."
                running ledger agent (threadDelay 1_000_000)
                out <- says "general" (-10) "Ada" "The goats are out."
                Kushim.transact board (Kushim.mark "goats" out)
                _ <- says "general" (-9) "Ada" "All of them."
                _ <- says "goats" (-8) "Ada" "Who feeds them?"
                kid <- Kushim.transact board (Kushim.append Nothing asBase64)
                _ <- says "goats" (-7) "Ada" ("@Nammu, is it you? " <> Haskcord.showing "a kid" kid)
                running ledger agent do
                    hearing 3
                    -- it listens to that line now, and to no other
                    _ <- says "general" (-6) "Ada" "They're back."
                    _ <- says "goats" (-5) "Ada" "It's all right if so."
                    hearing 4
                    hen <- Kushim.transact ledger (Kushim.append Nothing asBytes)
                    Channel.find ledger "nammu" "is it you" >>= mapM_ \message -> now >>= \at -> Channel.post board ledger (Channel.said "nammu" (Just message.ref) at ("It isn't me. " <> Haskcord.showing "a hen" hen)) (Kushim.extend message.channel)
                    _ <- says "goats" 15 "Ada" "Then it's Enki."
                    hearing 5
                    _ <- says "goats" 60 "Ada" "It was Enki."
                    threadDelay 1_000_000
                -- what is said right off its own words it hears however late, and no other's
                Just own <- listToMaybe <$> Kushim.transact board (Kushim.query (Kushim.field "by" "nammu"))
                late <- Moment <$> utcToLocalZonedTime (addUTCTime (600 * 60) start)
                let off ref text = Kushim.transact board (Kushim.append (Just ref) (Channel.said "Ada" (Just ref) late text))
                running ledger agent do
                    _ <- off out "🐐"
                    thumb <- off own.ref "👍"
                    _ <- off thumb "Not to Nammu."
                    hearing 6
                    threadDelay 1_000_000
                -- the files that are shown come along, both ways
                for_ [ledger, board] \either' -> mapMaybe (Haskcord.blobIn . (.event)) <$> Kushim.transact either' (Kushim.query (ofKind ".blob")) >>= (@?= replicate 2 ("image/png", goat))
                heard >>= (@?= [(goats, text) | text <- ["The goats are out.", "Who feeds them?", "@Nammu, is it you? " <> Haskcord.showing "a kid" kid, "It's all right if so.", "Then it's Enki.", "👍"]])
                map (known "answers") . drop 5 <$> onLedger ledger "nammu" (Kushim.query (ofKind "heard")) >>= (@?= [Just "It isn't me. ![a hen]"])
                length <$> onLedger ledger "nammu" (Kushim.query (ofKind ".woken")) >>= (@?= 1)
                map (.event.text) <$> onLedger board "general" (Kushim.query (ofKind "said")) >>= (@?= ["The barley came in.", "The goats are out.", "All of them.", "They're back."])
        , testCase "what comes right after an agent's words on a channel or a fork from it wakes it, unless it is to somebody else or a reaction" $
            withLedger \ledger -> withLedger \board -> do
                at <- now
                yesterday <- Moment <$> utcToLocalZonedTime (addUTCTime (-24 * 3600) (instant at))
                let says by text = Kushim.transact board (Kushim.extend "general" (Channel.said by Nothing at text))
                    off ref by text = Kushim.append (Just ref) (Channel.said by (Just ref) at text)
                    agent = Channel.copying board (Channel.ledgerOf "board") (20 * 60) (Channel.mentions "Nammu") <> Channel.wakeOnNext
                    -- how often it was woken by then, each time before a request
                    wakesBy latest = do
                        within (Kushim.transact ledger (Kushim.lookup "nammu/hears/board" >>= traverse Kushim.get >>= \reached -> waitUnless (reached >>= linked ".to") (Just latest)))
                        threadDelay 500_000
                        _ <- Kushim.transact ledger (Kushim.extend "nammu" (request at "claude" Low [] 0 []))
                        length <$> onLedger ledger "nammu" (Kushim.query (ofKind ".woken"))
                own <- Kushim.transact board (Kushim.extend "general" (Channel.said "nammu" Nothing yesterday "Nine sacks came."))
                running ledger agent do
                    within (Kushim.transact ledger (Kushim.lookup "nammu/hears/board" >>= maybe Kushim.retry (\_ -> pure ())))
                    says "Enki" "Good." >>= wakesBy >>= (@?= 1)
                    says "Ada" "Very." >>= wakesBy >>= (@?= 1)
                    Kushim.transact board (off own "Ada" "Of what?" >>= \ref -> ref <$ Kushim.mark "sacks" ref) >>= wakesBy >>= (@?= 2)
                    Kushim.transact board (off own "Ada" "👍") >>= wakesBy >>= (@?= 2)
                    _ <- says "nammu" "Of barley."
                    says "Ada" "@Enki, is it dry?" >>= wakesBy >>= (@?= 2)
                    _ <- says "nammu" "It is."
                    says "Ada" ". thanks" >>= wakesBy >>= (@?= 2)
        , testCase "a fork's Haskell session begins as the original's was, and the changes apply in their own order" $
            withLedger \ledger -> do
                let bound names = Snapshot{definitions = Map.empty, allSettings = Map.empty, scope = Map.fromList [(Replumb.hashOf name, Set.singleton (Replumb.Value name)) | name <- names], settings = Nothing, place = Replumb.empty.place, number = length (names :: [Text])}
                    changing before after = void (Kushim.transact ledger (Kushim.extend "nammu" (newEvent ".session-began" (Kept.changeWritten (Replumb.difference (bound before) (bound after)) Map.empty) "")))
                    namesOn branch = Set.toList . Set.unions . Map.elems . (.snapshot.scope) <$> onLedger ledger branch Kept.kept
                changing ["a", "b"] ["a", "b", "c"]
                changing [] ["a"]
                changing ["a"] ["a", "b"]
                fork ledger "nammu" Nothing "scout" "Look."
                changing ["a", "b", "c"] ["a", "b", "c", "d"]
                namesOn "scout" >>= (@?= map Replumb.Value ["a", "b", "c"])
                namesOn "nammu" >>= (@?= map Replumb.Value ["a", "b", "c", "d"])
        , testCase "an agent that starts with another prompt is told what is different, once, and has the prompt itself when its context is made anew" $
            withLedger \ledger -> withReplies (\_ -> pure (Stream (stream [saying "Noted."]))) \url seen -> do
                let with text chosen = prompt [("prompt", text)] <> conversation chosen Tool.Tool{name = "haskell", description = "Runs code.", schema = Aeson.object ["type" .= ("object" :: Text)], whileRunning = \_ -> "", opened = \_ _ use -> use Tool.Calls{run = \_ _ -> pure (Tool.Answer False [] ""), resume = \_ -> pure Nothing, forget = \_ _ -> pure ()}} (prompted (Folding.past chosen))
                    asked count text agent = running ledger agent do
                        void (awaitOn ledger "nammu" ((\newest -> guard (map (.event.text) newest == [text])) <$> Kushim.query (Kushim.newest 1 (ofKind "part"))))
                        tell ledger "nammu" "ninshubur" "Go on."
                        ended ledger "nammu" count
                        last . map (shown . (.body)) <$> seen
                    old = "You are Nammu.\nYou count barley."
                    new = "You are Nammu.\nYou count wool."
                    change = "- You count barley.\\n+ You count wool."
                    times text whole = Text.count text whole
                _ <- asked 1 old (with old (small url))
                second <- asked 2 new (with new (small url))
                (times "You count barley." second, times change second) @?= (2, 1)
                third <- asked 3 new (with new (small url))
                times change third @?= 1
                -- another model has nothing in its cache
                fourth <- asked 4 new (with new (model (endpointAt url) "claude-other"))
                (times "You count barley." fourth, times "You count wool." fourth) @?= (0, 1)
        , testCase "what is told anew takes the place of what was told of it before, and of the folds of that" $
            withLedger \ledger -> do
                at <- now
                let said text = Kushim.extend "nammu" (told "ninshubur" at text)
                    leaf first final text = Kushim.extend "nammu" (folded at 1 Events{first, last = final, stretches = pure 1_000_000} Nothing Nothing Nothing text)
                    over folds text = Kushim.extend "nammu" (folded at 2 (Folds folds) Nothing Nothing Nothing text)
                    remembered = shown . View.messages mempty 0 <$> onLedger ledger "nammu" (Folding.past (small "http://localhost") [])
                    has texts = map (`Text.isInfixOf` texts) ["the goats", "the wool", "the whole of it", "goats and geese", "six sheep", "the rest"]
                Kushim.transact ledger do
                    events <- mapM said ["one", "two", "three", "four", "five", "six sheep"]
                    case events of
                        [one, two, three, four, five, six] -> do
                            goats <- leaf one two "the goats"
                            wool <- leaf three four "the wool"
                            _ <- over (goats NonEmpty.:| [wool]) "the whole of it"
                            _ <- leaf five six "the barley"
                            pure ()
                        _ -> pure ()
                    _ <- said "the rest"
                    _ <- leaf (events !! 0) (events !! 1) "goats and geese"
                    pure ()
                has <$> remembered >>= (@?= [False, True, False, True, True, True])
        , testCase "a context that is full is made anew from folds and the recent past" $
            withLedger \ledger -> do
                let reply sent
                        | "leave them more than the work" `Text.isInfixOf` shown (conversationOf sent) = Stream (stream [saying "I counted barley."])
                        | otherwise = Stream (stream [saying "Noted."])
                withReplies (pure . reply) \url seen ->
                    running ledger (nammu url (\_ -> pure "") <> Folding.writeFolds (small url)) do
                        let lines' = Text.unlines (replicate 1000 "Twenty-nine thousand measures of barley, in the granary by the canal.")
                            talk count = tell ledger "nammu" "ninshubur" (Text.pack (show count) <> lines') >> ended ledger "nammu" count
                        -- each turn makes a fold once the next has begun
                        mapM_ (\count -> talk count >> foldedOf ledger "nammu" (count - 1)) [1 .. 5]
                        requests <- map conversationOf <$> seen
                        assertBool "no request has a fold" (any (("I counted barley." `Text.isInfixOf`) . shown) requests)
                        said <- onLedger ledger "nammu" (map (linked ".said") <$> Kushim.query (ofKind "folded"))
                        words' <- Kushim.transact ledger (traverse (fmap (.event.text) . Kushim.get) (catMaybes said))
                        assertBool (show said) (not (null said) && all (== "I counted barley.") words' && length words' == length said)
                        -- what is asked for a fold begins as a request of the agent's own did, but for the last message
                        let asksForFold = ("leave them more than the work" `Text.isInfixOf`) . shown
                            cached one = any (\other -> not (asksForFold other) && take (length one - 1) other == take (length one - 1) one) requests
                        assertBool "a fold's request isn't in the cache" (all cached (take 2 (filter asksForFold requests)))
                        rewritten <- onLedger ledger "nammu" (length . filter isRewritten <$> Kushim.query (ofKind ".request"))
                        assertBool ("rewritten " <> show rewritten <> " times") (rewritten > 1)
        , testCase "a picture is in each request, and in a fold, whether the ledger has it as bytes or in Base64" $
            withLedger \ledger -> do
                [kid, grown] <- mapM (Kushim.transact ledger . Kushim.append Nothing) [asBase64, asBytes]
                let short ref = Text.take 12 (written ref)
                    isFold = ("leave them more than the work" `Text.isInfixOf`) . shown . conversationOf
                    reply sent = Stream (stream [saying (if isFold sent then "I saw ![a kid|2](" <> short kid <> ") and ![a goat|2](" <> short grown <> ")." else "Noted.")])
                withReplies (pure . reply) \url seen ->
                    running ledger (nammu url (\_ -> pure "") <> Folding.writeFolds (small url)) do
                        tell ledger "nammu" "ninshubur" ("Look: " <> Haskcord.showing "a kid" kid <> " " <> Haskcord.showing "a goat" grown <> numbers)
                        ended ledger "nammu" 1
                        mapM_ (\count -> tell ledger "nammu" "ninshubur" (Text.pack (show count) <> numbers) >> ended ledger "nammu" count) [2 .. 4]
                        foldedOf ledger "nammu" 1
                        requests <- seen
                        [Text.count goat64 (shown (conversationOf sent)) | sent <- take 1 requests <> take 1 (filter isFold requests)] @?= [2, 2]
                        folds <- map (.event.text) <$> onLedger ledger "nammu" (Kushim.query (Kushim.oldest 1 (ofKind "folded")))
                        folds @?= ["I saw " <> Haskcord.showing "a kid|2" kid <> " and " <> Haskcord.showing "a goat|2" grown <> "."]
                        files <- filesIn ledger folds
                        [Map.keys blob.narrow | blob <- Map.elems files.blobs] @?= [[2], [2]]
        , testCase "a picture that is too large for a request is a copy in each, and in a fold's" $
            withLedger \ledger -> withSystemTempDirectory "tall" \directory -> do
                let path = directory </> "tall.png"
                    isFold = ("leave them more than the work" `Text.isInfixOf`) . shown . conversationOf
                    -- how a PNG and a WebP begin in Base64
                    kinds sent = [Text.count beginning (shown (conversationOf sent)) | beginning <- ["iVBORw0KGgo", "UklGR"]]
                callProcess "ffmpeg" ["-loglevel", "error", "-f", "lavfi", "-i", "testsrc=size=1280x4800", "-frames:v", "1", path]
                tall <- Kushim.transact ledger . Kushim.append Nothing . Haskcord.blob "image/png" =<< ByteString.readFile path
                withReplies (\_ -> pure (Stream (stream [saying "Noted."]))) \url seen ->
                    running ledger (nammu url (\_ -> pure "") <> Folding.writeFolds (small url)) do
                        tell ledger "nammu" "ninshubur" ("Look: " <> Haskcord.showing "a wall" tall <> numbers)
                        ended ledger "nammu" 1
                        mapM_ (\count -> tell ledger "nammu" "ninshubur" (Text.pack (show count) <> numbers) >> ended ledger "nammu" count) [2 .. 4]
                        foldedOf ledger "nammu" 1
                        requests <- seen
                        map kinds (take 1 requests <> take 1 (filter isFold requests)) @?= [[0, 1], [0, 1]]
        , testCase "folds that are written once the context is full are written together, and it is made anew once with them" $
            withLedger \ledger -> do
                let reply sent
                        | "leave them more than the work" `Text.isInfixOf` shown (conversationOf sent) = Stream (stream [saying "I counted barley."])
                        | otherwise = Stream (streamOf (Just (Text.length (shown (conversationOf sent)) `div` 3)) [saying "Noted."])
                    chosen url = small url
                    lazy url branch = (agentWith (Folding.pastUntilFull (chosen url)) (chosen url) (\_ -> pure "") <> Folding.foldWhenFull (chosen url)) branch
                withReplies (pure . reply) \url _ ->
                    running ledger (lazy url) do
                        let talk count = tell ledger "nammu" "ninshubur" (Text.pack (show count) <> Text.unlines (replicate 200 "Twenty-nine measures of barley, in the granary by the canal.")) >> ended ledger "nammu" count
                            kinds = map (.event.kind) <$> onLedger ledger "nammu" (Kushim.query (ofKinds ["folded", ".request"]))
                        mapM_ talk [1 .. 25]
                        anew <- onLedger ledger "nammu" (map isRewritten <$> Kushim.query (ofKind ".request"))
                        tokens <- onLedger ledger "nammu" (mapMaybe (fmap (.input) . usageOf) <$> Kushim.query (ofKind ".answered"))
                        runs <- map length . filter ((== ["folded"]) . take 1) . group <$> kinds
                        let seen = show (runs, zip anew tokens)
                        assertBool seen (maximum tokens <= (chosen url).limit)
                        assertBool seen (not (null runs) && maximum runs > 1)
                        -- no more than once for each time that it was full
                        length (filter id (drop 1 anew)) @?= length runs
        , testCase "where the model refuses to write a fold, it has the beginnings of what was said, and nothing is asked twice" $
            withLedger \ledger -> do
                let isFold = ("leave them more than the work" `Text.isInfixOf`) . shown . conversationOf
                    refusal =
                        [ "{\"type\":\"message_start\",\"message\":{\"model\":\"claude\",\"usage\":{}}}"
                        , "{\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"refusal\"},\"usage\":{\"output_tokens\":0}}"
                        , "{\"type\":\"message_stop\"}"
                        ]
                withReplies (\sent -> pure (Stream (if isFold sent then refusal else stream [saying "Noted."]))) \url seen ->
                    running ledger (nammu url (\_ -> pure "") <> Folding.writeFolds (small url)) do
                        let talk count = tell ledger "nammu" "ninshubur" (Text.pack (show count) <> " geese. " <> Text.replicate 400 "They honk by the canal. ") >> ended ledger "nammu" count
                        mapM_ talk [1 .. 3]
                        (_, fold) <- awaitOn ledger "nammu" (fmap (.event.text) . listToMaybe <$> Kushim.query (Kushim.oldest 1 (ofKind "folded")))
                        assertBool (Text.unpack fold) ("1 geese. They honk" `Text.isInfixOf` fold && Text.length fold < 8_000)
                        asked <- filter isFold <$> seen
                        length asked @?= length (nub (map (shown . conversationOf) asked))
        , testCase "a context that is made anew has room again, also where the text is of more tokens than estimated" $
            withLedger \ledger -> do
                let reply sent = Stream (streamOf (Just (Text.length (shown (conversationOf sent)))) [saying "Noted."])
                withReplies (pure . reply) \url _ ->
                    running ledger (nammu url (\_ -> pure "") <> Folding.writeFolds (small url)) do
                        -- three turns make a fold, and the last is still going on
                        let talk count = tell ledger "nammu" "ninshubur" (Text.pack (show count) <> numbers) >> ended ledger "nammu" count >> foldedOf ledger "nammu" ((count - 1) `div` 3)
                        mapM_ talk [1 .. 40]
                        anew <- onLedger ledger "nammu" (map isRewritten <$> Kushim.query (ofKind ".request"))
                        tokens <- onLedger ledger "nammu" (mapMaybe (fmap (.input) . usageOf) <$> Kushim.query (ofKind ".answered"))
                        let seen = "made anew: " <> show (zip anew tokens)
                        -- a turn is of some 3,600 tokens
                        assertBool seen (maximum tokens < (small url).limit + 5_000)
                        assertBool seen (or (drop 1 anew) && length (filter id anew) * 3 < length anew)
        , testCase "folds that come late, all in one turn, take the place of what they tell and of nothing else" $
            withLedger \ledger -> do
                late <- newEmptyMVar
                let reply sent = do
                        when ("leave them more than the work" `Text.isInfixOf` shown (conversationOf sent)) (readMVar late)
                        pure (Stream (streamOf (Just (Text.length (shown (conversationOf sent)))) [saying "Noted."]))
                withReplies reply \url _ ->
                    running ledger (nammu url (\_ -> pure "") <> Folding.writeFolds (small url)) do
                        let talk count = tell ledger "nammu" "ninshubur" (Text.pack (show count) <> numbers) >> ended ledger "nammu" count
                        mapM_ talk [1 .. 20]
                        putMVar late ()
                        foldedOf ledger "nammu" 6
                        mapM_ (\count -> talk count >> foldedOf ledger "nammu" ((count - 1) `div` 3)) [21 .. 40]
                        tokens <- onLedger ledger "nammu" (mapMaybe (fmap (.input) . usageOf) <$> Kushim.query (ofKind ".answered"))
                        -- of the newest turns, of some 3,600 tokens, eight are always raw
                        assertBool (show tokens) (length tokens == 40 && minimum (drop 8 tokens) > 25_000)
        ]
  where
    isRewritten entry = known ".keep" entry == Just "0"

-- | Mirrors a message on the agent's Discord, so many minutes old, by its number, who said it, and which other it answers.
onDiscord :: Ledger -> Text -> NominalDiffTime -> Word64 -> Text -> Maybe Word64 -> Text -> IO ()
onDiscord ledger place minutes number by answered' text = do
    at <- getCurrentTime >>= utcToLocalZonedTime . addUTCTime (negate (60 * minutes))
    let person = Haskcord.Person{id = Haskcord.UserID 1, name = by, who = if by == "nammu" then Haskcord.You else Haskcord.Human}
        channel = Haskcord.Channel{id = Haskcord.ChannelID (fromIntegral (Text.length place)), name = place, server = Nothing, within = Nothing}
        said = Haskcord.Said{text, answers = (\it -> Haskcord.Answered{message = Haskcord.MessageID it, by = Just person, text = Nothing}) <$> answered', forwarded = False, pings = False, addressed = False, attachments = []}
    void (Kushim.transact ledger (Kushim.extend "nammu/discord" (Haskcord.recorded Haskcord.Event{channel, message = Haskcord.MessageID number, by = Just person, at, what = said, before = Nothing})))

-- | An agent with that mirror, which its name wakes.
onItsDiscord :: Text -> Mark -> Agent
onItsDiscord url = nammu url (\_ -> pure "") <> Discord.passing (20 * 60) called <> wakeWhen "discord" (maybe False called . Haskcord.happening . (.event))
  where
    called = Discord.names "Nammu"

-- | Waits until all that is mirrored was passed on or not.
caughtUp :: Ledger -> IO ()
caughtUp ledger = within (Kushim.transact ledger (Kushim.lookup "nammu/discord" >>= \mirrored -> Kushim.lookup "nammu/discord/passed-on" >>= waitUnless mirrored))

waitUnless :: (Eq a) => a -> a -> Kushim.Transaction mode ()
waitUnless one other = when (one /= other) Kushim.retry

within :: IO a -> IO a
within action = timeout 20_000_000 action >>= maybe (assertFailure "it takes too long") pure

-- | What the agent was told that it wasn't shown, without since when.
unreadOf :: Ledger -> IO [Text]
unreadOf ledger = map (Text.intercalate "\n" . map untimed . Text.lines . (.event.text)) <$> onLedger ledger "nammu" (Kushim.query (ofKind "unread"))
  where
    untimed line = let (before, since) = Text.breakOn " since " line in before <> snd (Text.breakOn ", by" since)

withLedger :: (Ledger -> IO a) -> IO a
withLedger action = withSystemTempDirectory "agent" \directory -> Kushim.withLedger (directory </> "ledger.db") action

endpointAt :: Text -> Endpoint
endpointAt url = Endpoint{url = url <> "/v1", key = NoKey, kind = Messages}

-- | A model whose context is soon full.
small :: Text -> Model
small url = (model (endpointAt url) "claude"){limit = 50_000}

nammu :: Text -> (Text -> IO Text) -> Mark -> Agent
nammu url = agentOf (small url)

agentOf :: Model -> (Text -> IO Text) -> Mark -> Agent
agentOf chosen = agentWith (Folding.past chosen) chosen

agentWith :: Projection -> Model -> (Text -> IO Text) -> Mark -> Agent
agentWith = agentUsing (pure Nothing)

-- | The same, with what a call that an earlier run began comes to.
agentUsing :: IO (Maybe Text) -> Projection -> Model -> (Text -> IO Text) -> Mark -> Agent
agentUsing resumed remembered chosen evaluate = prompt [("prompt", "You are Nammu.")] <> conversation chosen tool (prompted remembered)
  where
    tool = Tool.Tool{name = "haskell", description = "Runs code.", schema = Aeson.object ["type" .= ("object" :: Text)], whileRunning = \_ -> "Still running.", opened = \_ _ use -> use Tool.Calls{run = \_ arguments -> (Tool.Answer False []) <$> evaluate (shown arguments), resume = \_ -> fmap (Tool.Answer False []) <$> resumed, forget = \_ _ -> pure ()}}

running :: Ledger -> (Mark -> Agent) -> IO a -> IO a
running ledger agent action = let Agent start = agent "nammu" in withAsync (start ledger) \_ -> action

onLedger :: Ledger -> Mark -> Kushim.Transaction Kushim.RO a -> IO a
onLedger ledger branch reading = Kushim.transact ledger (Kushim.lookup branch >>= mapM_ Kushim.at >> reading)

-- | The kinds of its events, but for what it is made of.
branchKinds :: Ledger -> Mark -> IO [Text]
branchKinds ledger branch = filter (`notElem` ["part", ".tool"]) . map (.event.kind) <$> onLedger ledger branch (Kushim.query mempty)

-- | Waits until the branch has so many events of the kind.
happens :: Ledger -> Text -> Int -> IO ()
happens ledger kind count = void (within (awaitOn ledger "nammu" (guard . (== count) . length <$> Kushim.query (ofKind kind))))

-- | Waits until so many requests on the branch have been answered and the agent rests.
ended :: Ledger -> Mark -> Int -> IO ()
ended ledger branch count = timeout 20_000_000 waiting >>= maybe (branchKinds ledger branch >>= assertFailure . ("it waits after " <>) . show) pure
  where
    waiting = Kushim.transact ledger do
        Kushim.lookup branch >>= mapM_ Kushim.at
        endings <- Kushim.query (ofKind ".answered")
        if length endings < count then Kushim.retry else pure ()

-- | Waits until the branch has so many folds of its events.
foldedOf :: Ledger -> Mark -> Int -> IO ()
foldedOf ledger branch count = timeout 20_000_000 waiting >>= maybe (branchKinds ledger branch >>= assertFailure . ("it waits after " <>) . show) pure
  where
    waiting = Kushim.transact ledger do
        Kushim.lookup branch >>= mapM_ Kushim.at
        folds <- Kushim.query (ofKind "folded" <> Kushim.field ".level" "1")
        if length folds < count then Kushim.retry else pure ()

-- | Some 3,600 characters whose tokens are far more than one would estimate.
numbers :: Text
numbers = Text.unlines (replicate 50 "29086 30174 18822 90021 77410 11092 65529 40018 73311 29960 10077 41")

maxTokens :: Seen -> Maybe Value
maxTokens seen = case seen.body of
    Object fields -> KeyMap.lookup "max_tokens" fields
    _ -> Nothing

withoutLimit :: Seen -> Value
withoutLimit seen = case seen.body of
    Object fields -> Object (KeyMap.delete "max_tokens" fields)
    other -> other

-- | Answers each request with the next of the answers.
answers :: [Reply] -> IO (Seen -> IO Reply)
answers replies =
    ( \left _ -> atomicModifyIORef' left \case
        next : later -> (later, next)
        [] -> ([], Failure status500 "nothing more to say")
    )
        <$> newIORef replies

-- | The messages of a request without the marks of where to cache, which move.
conversationOf :: Seen -> [Value]
conversationOf seen = case seen.body of
    Object fields | Just (Array messages) <- KeyMap.lookup "messages" fields -> concatMap blocks (toList messages)
    _ -> []
  where
    blocks = \case
        Object message | Just (Array content) <- KeyMap.lookup "content" message -> [Aeson.toJSON (KeyMap.lookup "role" message, unmarked block) | block <- toList content]
        other -> [other]
    unmarked = \case
        Object fields -> Object (KeyMap.delete "cache_control" fields)
        other -> other

shown :: (Aeson.ToJSON value) => value -> Text
shown = decodeUtf8 . Lazy.toStrict . Aeson.encode

saying :: Text -> Int -> [Value]
saying text index =
    [ Aeson.object ["type" .= ("content_block_start" :: Text), "index" .= index, "content_block" .= Aeson.object ["type" .= ("text" :: Text), "text" .= text]]
    , Aeson.object ["type" .= ("content_block_stop" :: Text), "index" .= index]
    ]

calling :: Text -> Text -> Int -> [Value]
calling = callingTool "haskell"

callingTool :: Text -> Text -> Text -> Int -> [Value]
callingTool called name code = callingWith called name (Aeson.object ["code" .= code])

callingWith :: Text -> Text -> Value -> Int -> [Value]
callingWith called name arguments index =
    [ Aeson.object ["type" .= ("content_block_start" :: Text), "index" .= index, "content_block" .= Aeson.object ["type" .= ("tool_use" :: Text), "id" .= name, "name" .= called]]
    , Aeson.object ["type" .= ("content_block_delta" :: Text), "index" .= index, "delta" .= Aeson.object ["type" .= ("input_json_delta" :: Text), "partial_json" .= shown arguments]]
    , Aeson.object ["type" .= ("content_block_stop" :: Text), "index" .= index]
    ]

stream :: [Int -> [Value]] -> [ByteString]
stream = streamOf Nothing

-- | The answer to a request, with how many tokens that had.
streamOf :: Maybe Int -> [Int -> [Value]] -> [ByteString]
streamOf input = streamWith [("input_tokens", tokens) | Just tokens <- [input]]

-- | An answer to a request of which the cache read or wrote so many tokens.
cachedStream :: [(Key.Key, Int)] -> [ByteString]
cachedStream counts = streamWith (("input_tokens", 1) : counts) [saying "Yes."]

streamWith :: [(Key.Key, Int)] -> [Int -> [Value]] -> [ByteString]
streamWith counts blocks =
    Lazy.toStrict . Aeson.encode
        <$> [Aeson.object ["type" .= ("message_start" :: Text), "message" .= Aeson.object ["model" .= ("claude" :: Text), "usage" .= Aeson.object [name .= tokens | (name, tokens) <- counts]]]]
            <> concat (zipWith ($) blocks [0 ..])
            <> [Aeson.object ["type" .= ("message_delta" :: Text), "delta" .= Aeson.object ["stop_reason" .= ("end_turn" :: Text)], "usage" .= Aeson.object ["output_tokens" .= (5 :: Int)]]]
