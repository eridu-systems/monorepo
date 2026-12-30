-- | The agents of a ledger, of which this process runs some.
module RosterSpec (tests) where

import Control.Monad (void)
import Kushim qualified
import Merkavah.Event (newEvent)
import Merkavah.Roster
import Merkavah.Run (end, fork, tell)
import System.Directory (getCurrentDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "the agents of a ledger"
        [ testCase "the newest is first, and a fork runs where its original does, until it is ended" $ withLedger \ledger -> do
            here <- getCurrentDirectory
            tell ledger "goose" "ada" "Count the eggs."
            enlist ledger "nammu"
            tell ledger "nammu" "ada" "Count the jars."
            fork ledger "nammu" Nothing "scout" "Look in the cellar."
            fork ledger "scout" Nothing "mouse" "Look behind the jars."
            fork ledger "goose" Nothing "gosling" "Look in the nest."
            seen ledger >>= (@?= [("gosling", Nothing, False), ("mouse", Just here, True), ("scout", Just here, True), ("nammu", Just here, True), ("goose", Nothing, False)])
            end ledger "mouse"
            map (.name) <$> roster ledger >>= (@?= ["gosling", "scout", "nammu", "goose"])
        , testCase "one that nobody has spoken to is there while it runs" $ withLedger \ledger -> do
            void (Kushim.transact ledger (Kushim.extend "nammu" (newEvent ".opened" [] "")))
            roster ledger >>= (@?= [])
            enlist ledger "nammu"
            map (\one -> (one.name, one.runs)) <$> roster ledger >>= (@?= [("nammu", True)])
        ]
  where
    withLedger action = withSystemTempDirectory "roster" \directory -> Kushim.withLedger (directory </> "ledger.db") action
    seen ledger = map (\one -> (one.name, one.directory, one.runs)) <$> roster ledger
