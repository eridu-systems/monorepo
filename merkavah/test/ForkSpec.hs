-- | Forks that are asked for on the branch.
module ForkSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Kushim (Entry (..), Ledger, Ref (..), ofKind)
import Kushim qualified
import Merkavah
import Merkavah.Event hiding (running)
import Merkavah.Fork
import Merkavah.Moment (now)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "forks that are asked for"
        [ testCase "one begins at the event and is told the words, and is made once, however often the agent starts" $ withLedger \agent -> do
            first <- say agent "nammu" "one"
            _ <- say agent "nammu" "two"
            name <- ask agent "nammu" first "Go on."
            running agent (made agent "nammu" 1 >>= (@?= [name]))
            running agent (threadDelay 500_000)
            made agent "nammu" 1 >>= (@?= [name])
            toldOn agent (Mark name) >>= (@?= [("scout", "one"), ("ada", "Go on.")])
        , testCase "a fork makes those that it is asked for, and not again those of its original" $ withLedger \agent -> do
            first <- say agent "nammu" "one"
            early <- ask agent "nammu" first "Go on."
            second <- say agent "nammu" "two"
            late <- ask agent "nammu" second "And on."
            running agent do
                made agent "nammu" 2 >>= (@?= sort [early, late]) . sort
                inner <- ask agent late second "Further."
                made agent (Mark late) 1 >>= (@?= [inner])
                threadDelay 500_000
                branches agent >>= (@?= Set.fromList ["nammu", early, late, inner])
        , testCase "there is none from what isn't on the branch, and the agent goes on" $ withLedger \agent -> do
            first <- say agent "nammu" "one"
            hidden <- say agent "diary" "nobody else's"
            mapM_ (\from -> ask agent "nammu" from "Tell me what was said.") [hidden, Ref (Text.replicate 64 "7")]
            name <- ask agent "nammu" first "Go on."
            running agent (made agent "nammu" 1 >>= (@?= [name]))
            branches agent >>= (@?= Set.fromList ["nammu", "diary", name])
        ]

withLedger :: (Ledger -> IO a) -> IO a
withLedger action = withSystemTempDirectory "forks" \directory -> Kushim.withLedger (directory </> "ledger.db") action

running :: Ledger -> IO a -> IO a
running ledger action = let Agent start = withForks forking "nammu" in withAsync (start ledger) \_ -> action

say :: Ledger -> Mark -> Text -> IO Ref
say ledger branch text = now >>= \at -> Kushim.transact ledger (Kushim.extend branch (told "scout" at text))

-- | The name that the fork will have.
ask :: Ledger -> Text -> Ref -> Text -> IO Text
ask ledger branch from text = now >>= \at -> nameOf <$> Kushim.transact ledger (Kushim.extend (Mark branch) (forkAsked "ada" at from text))

-- | The forks of the branch, once there are so many.
made :: Ledger -> Mark -> Int -> IO [Text]
made ledger branch count = timeout 20_000_000 waiting >>= maybe (assertFailure "not so many forks") pure
  where
    waiting = Kushim.transact ledger do
        Kushim.lookup branch >>= maybe Kushim.retry Kushim.at
        forks <- mapMaybe (known "branch") <$> Kushim.query (ofKind ".forked")
        if length forks < count then Kushim.retry else pure forks

toldOn :: Ledger -> Mark -> IO [(Text, Text)]
toldOn ledger branch = Kushim.transact ledger (Kushim.lookup branch >>= mapM_ Kushim.at >> map (\entry -> (foldMap id (known "by" entry), entry.event.text)) <$> Kushim.query (ofKind "told"))

-- | But for the marks of readers.
branches :: Ledger -> IO (Set.Set Text)
branches ledger = Set.filter (not . Text.elem '/') . Set.map (.name) . Map.keysSet <$> Kushim.transact ledger Kushim.marks
