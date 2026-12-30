-- | An agent's first hour in a few minutes, with a real model behind relayer: `merkavah-live MODEL LEDGER [short]`. It has a calculation, a kill in the middle of a call and one in the middle of an answer, a word said while a call runs, a context that fills up and is made anew, and a fork, and then says of each request what the cache had of it.
--
-- It runs itself as the agent (`merkavah-live MODEL LEDGER agent`), so that it can kill that. It asks the relayer of `config/`, on port 8200 of this machine, whose key is in `/data/relayer/api-key`.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (modifyMVar_, newMVar, withMVar)
import Control.Exception (finally)
import Control.Monad (forM_, guard, void)
import Data.Foldable (for_)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Kushim (Entry (..), Ledger, ofKind)
import Kushim qualified
import Merkavah
import Merkavah.Agent (awaitOn, onBranch)
import Merkavah.Event hiding (note, stop)
import Merkavah.Inference (Usage (..))
import Merkavah.Memory.Folding qualified as Folding
import Merkavah.Moment (now, shown)
import Merkavah.Replumb qualified as Replumb
import Merkavah.Run (tell, withOwnLedger)
import Merkavah.Standing (Doing (..), Standing (..), standing)
import System.Environment (getArgs, getExecutablePath, setEnv)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process (getPid, spawnProcess, waitForProcess)
import System.Timeout (timeout)

main :: IO ()
main =
    getArgs >>= \case
        [name, file, "agent"] -> setEnv "MERKAVAH_LEDGER" file >> Replumb.tool "import Merkavah.Calls\nimport Merkavah.Fork (fork)\nimport Merkavah.Talk\nimport Merkavah.Web" ["reply", "tell", "fork"] >>= \haskell -> merkavah (withForks (trial haskell (Text.pack name)) "trial")
        [name, file, "short"] -> trying name file [calculation, interruptedCall]
        [name, file] -> trying name file [calculation, interruptedCall, interruptedAnswer, aside, fullContext, forking]
        _ -> ioError (userError "usage: merkavah-live MODEL LEDGER [short]")

trial :: Tool -> Text -> Mark -> Agent
trial haskell name =
    prompt [("prompt", "You are Enkidu, an agent that is being tried out. You act by your haskell tool. Do what you are told, briefly. When there is nothing left to do, end your turn.")]
        <> conversation small haskell (prompted (Folding.past small))
        <> Folding.writeFolds small
  where
    -- soon full, so that it is made anew
    small = (model Endpoint{url = "http://127.0.0.1:8200/v1", key = KeyFile "/data/relayer/api-key", kind = Messages} name){limit = 60_000, lateResults = if any (`Text.isPrefixOf` name) ["claude-opus-5", "gpt-6"] then Native else Emulated}

-- | What a step has: the ledger, and what kills the agent and starts it again.
data World = World {ledger :: Ledger, kill :: IO ()}

trying :: String -> FilePath -> [World -> IO ()] -> IO ()
trying name file steps = do
    hSetBuffering stdout LineBuffering
    self <- getExecutablePath
    withOwnLedger file \ledger -> do
        let start = spawnProcess self [name, file, "agent"]
            stop process = getPid process >>= mapM_ (signalProcess sigKILL) >> void (waitForProcess process)
        agent <- start >>= newMVar
        let kill = modifyMVar_ agent \process -> stop process >> note "killed" >> threadDelay 2_000_000 >> start
        (mapM_ (\step -> step World{ledger, kill}) steps >> report ledger) `finally` withMVar agent stop

calculation, interruptedCall, interruptedAnswer, aside, fullContext, forking :: World -> IO ()
calculation world = do
    note "a calculation"
    ask world "In your session, let share = 29086 `div` 37, and tell me what it is."
interruptedCall world = do
    note "a kill in the middle of a call"
    calls <- countOf world "call"
    say world "Run one statement that waits 20 seconds with threadDelay (import Control.Concurrent) and then prints share * 2. Tell me the number."
    until' world "a call" do
        (> calls) . length <$> Kushim.query (ofKind "call")
    threadDelay 5_000_000
    world.kill
    rest world
interruptedAnswer world = do
    note "a kill in the middle of an answer"
    ends <- countOf world ".request"
    say world "Without your tool, write the story of the granary by the canal in about 600 words."
    until' world "a request" ((> ends) . length <$> Kushim.query (ofKind ".request"))
    threadDelay 6_000_000
    world.kill
    rest world
aside world = do
    note "a word while a call runs"
    calls <- countOf world "call"
    say world "Run one statement that waits 40 seconds with threadDelay and then prints \"the tablets are dry\". Tell me when they are."
    until' world "a call" ((> calls) . length <$> Kushim.query (ofKind "call"))
    threadDelay 3_000_000
    say world "Meanwhile: which city was Gilgamesh king of?"
    until' world "a late answer" (any ((/= Nothing) . known "call") <$> Kushim.query (ofKind "result"))
    rest world
fullContext world = do
    note "a context that fills up"
    forM_ [1 .. 12 :: Int] \month -> do
        -- people leave more time for the folds
        until' world "a fold" ((>= (month - 1) `div` 5) . length <$> Kushim.query (ofKind "folded"))
        ask world ("The tablets of month " <> Text.pack (show month) <> ". Answer in one sentence: how much did Kushim sign for on day " <> Text.pack (show (month * 11)) <> "?\n" <> Text.unlines [tablet month day | day <- [1 .. 260]])
    until' world "the last fold" ((>= 2) . length <$> Kushim.query (ofKind "folded"))
    ask world "From memory: what was `share`, what did you wait for with threadDelay, and what did Kushim sign for on day 11 of month 1?"
forking world = do
    note "a fork"
    ask world "With your tool, fork yourself under the name \"scribe\", to compute 2 ^ 64 in its session and tell \"trial\" the number. End your turn, and tell me the number when you have it."
    until' world "the fork's word" (any ((== Just "scribe") . known "by") <$> Kushim.query (ofKind "told"))
    rest world

tablet :: Int -> Int -> Text
tablet month day = "Day " <> Text.pack (show day) <> ": Kushim signed for " <> Text.pack (show ((month * 7919 + day * 104_729) `mod` 9973)) <> " measures of barley at gate " <> Text.pack (show ((month + day) `mod` 7)) <> "."

say :: World -> Text -> IO ()
say world text = note ("> " <> Text.take 160 text) >> tell world.ledger "trial" "ninshubur" text

-- | Says it, and waits for the end of the turn.
ask :: World -> Text -> IO ()
ask world text = say world text >> rest world

-- | Waits until the agent has nothing to do, and shows what it said last.
rest :: World -> IO ()
rest world = do
    until' world "rest" do
        end <- Kushim.lookup "trial"
        doing <- maybe (pure Nothing) (fmap (fmap (.doing)) . standing (const True)) end
        pure case doing of
            Just Resting -> True
            Just (Asking _) -> True
            _ -> False
    said <- onBranch world.ledger "trial" (Kushim.query (Kushim.newest 1 (ofKind "said")))
    for_ (map (.event.text) said) (note . ("< " <>) . Text.take 300)

until' :: World -> Text -> Kushim.Transaction Kushim.RO Bool -> IO ()
until' world what holds = timeout 600_000_000 (void (awaitOn world.ledger "trial" (guard <$> holds))) >>= maybe (report world.ledger >> ioError (userError ("no " <> Text.unpack what <> " in ten minutes"))) pure

countOf :: World -> Text -> IO Int
countOf world kind = length <$> onBranch world.ledger "trial" (Kushim.query (ofKind kind))

-- | Of each request: when it was sent, whether anew, how it ended, its tokens, and what the cache had of the last request and its answer.
report :: Ledger -> IO ()
report ledger = forM_ ["trial", "scribe"] \branch -> do
    note ("the requests of " <> branch.name)
    (requests, ends, failures, folds) <- onBranch ledger branch ((,,,) <$> Kushim.query (ofKind ".request") <*> Kushim.query (ofKind ".answered") <*> Kushim.query (ofKind ".failed") <*> Kushim.query (ofKind "folded"))
    let rows = [(sent, [end | end <- ends, linked ".request" end == Just sent.ref]) | sent <- requests]
    forM_ (zip rows (Nothing : map (listToMaybe . snd) rows)) \((sent, ends'), before) -> do
        let usage = listToMaybe ends' >>= usageOf
            whole = (\one -> one.input + one.cacheRead + one.cacheWrite) <$> usage
            earlier = before >>= usageOf >>= \one -> Just (one.input + one.cacheRead + one.cacheWrite)
        Text.IO.putStrLn . Text.unwords $
            [ maybe "" shown (timeOf sent)
            , if known ".keep" sent == Just "0" then "anew    " else "appended"
            , Text.pack (maybe "no end" show (listToMaybe ends' >>= endingOf))
            , "tokens=" <> number whole
            , "of the cache=" <> number ((.cacheRead) <$> usage)
            , "last request=" <> number earlier
            , "written=" <> number ((.output) <$> usage)
            ]
    note (Text.pack (show (length failures) <> " failed tries, " <> show (length folds) <> " folds"))
  where
    number = maybe "?" (Text.pack . show)

note :: Text -> IO ()
note text = now >>= \at -> Text.IO.putStrLn ("— " <> shown at <> " " <> Text.replace "\n" " ⏎ " text)
