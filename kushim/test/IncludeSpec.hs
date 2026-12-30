-- | Tests of events that come from another ledger.
module IncludeSpec (tests) where

import Control.Exception (try)
import Kushim (Entry (..), Ledger, LedgerError (..), Ref)
import Kushim qualified
import Support hiding (withTestLedger)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: Opening -> TestTree
tests withTestLedger =
    testGroup
        "include"
        [ testCase "an event keeps its ref, moves no mark, and is found by what links to it" $ withTestLedger \board -> withTestLedger \own -> do
            [_, said] <- mapM (transact board . Kushim.extend "general" . note) ["before", "said"]
            entry <- taken board said
            heard <- transact own (Kushim.extend "main" (note "mine") >> Kushim.include entry >> Kushim.extend "main" (reply said))
            transact own (Kushim.get said) >>= (@?= entry)
            transact own (Kushim.query (Kushim.links "to" said)) >>= (@?= [heard]) . map ((.ref) :: Entry -> Ref)
            transact own (Kushim.at heard >> Kushim.query notes') >>= (@?= ["mine"]) . texts
            transact own (Kushim.query notes') >>= (@?= ["mine", "said"]) . texts
        , testCase "what it follows may be missing, and may come after it" $ withTestLedger \board -> withTestLedger \own -> do
            [first, second, third] <- mapM (transact board . Kushim.extend "general" . note) ["first", "second", "third"]
            let bring ref = taken board ref >>= transact own . Kushim.include
                asOf ref = texts <$> transact own (Kushim.at ref >> Kushim.query mempty)
            bring second >> bring first >> bring third
            transact own (Kushim.get second) >>= (@?= Just first) . (.parent)
            asOf first >>= (@?= ["first"])
            asOf third >>= (@?= ["second", "third"])
        , testCase "it is there once, however often it is included" $ withTestLedger \board -> withTestLedger \own -> do
            entry <- transact board (Kushim.extend "general" (note "said")) >>= taken board
            transact own (Kushim.include entry >> Kushim.include entry) >> transact own (Kushim.include entry)
            transact own (Kushim.query mempty) >>= (@?= ["said"]) . texts
        , testCase "one that says something else than its ref does is refused" $ withTestLedger \board -> withTestLedger \own -> do
            entry <- transact board (Kushim.extend "general" (note "said")) >>= taken board
            try (transact own (Kushim.include entry{event = note "never said"})) >>= (@?= Left (Forged entry.ref))
            try (transact own (Kushim.include entry{parent = Just entry.ref})) >>= (@?= Left (Forged entry.ref))
            transact own (Kushim.query mempty) >>= (@?= []) . texts
        ]

taken :: Ledger -> Ref -> IO Entry
taken ledger ref = transact ledger (Kushim.get ref)
