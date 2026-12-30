{-# OPTIONS_GHC -fdefer-type-errors -Wno-deferred-type-errors #-}

-- | A read-only transaction has no way to write. Type errors of this module are left to run time, where a test can catch them.
module ModeSpec (tests) where

import Control.Exception (TypeError (..), try)
import Data.List (isInfixOf)
import Kushim (Mode (..), Transaction)
import Kushim qualified
import Support
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "modes"
        [ testCase "append in RO is a type error" $ refused appendInRO
        , testCase "mark in RO is a type error" $ refused markInRO
        , testCase "at in RW is a type error" $ refused atInRW
        , testCase "query, lookup and retry are in both" $ withTestLedger \ledger -> do
            let both = (,) <$> Kushim.query mempty <*> Kushim.lookup "main"
            transact ledger (readOnly both) >>= (@?= ([], Nothing))
            transact ledger (readWrite both) >>= (@?= ([], Nothing))
        ]

-- Each a definition of its own, so that its error is thrown when it is run and not when the tests are listed.

appendInRO :: Transaction RO ()
appendInRO = () <$ Kushim.extend "main" (note "refused")

markInRO :: Transaction RO ()
markInRO = Kushim.mark "main" (Kushim.Ref "")

atInRW :: Transaction RW ()
atInRW = Kushim.at (Kushim.Ref "")

readOnly :: Transaction RO a -> Transaction RO a
readOnly = id

readWrite :: Transaction RW a -> Transaction RW a
readWrite = id

refused :: Transaction mode () -> IO ()
refused transaction = withTestLedger \ledger -> do
    try (transact ledger transaction) >>= \case
        Left (TypeError message) -> assertBool message ("RO" `isInfixOf` message && "RW" `isInfixOf` message)
        Right () -> assertFailure "it ran"
    transact ledger (Kushim.query mempty) >>= (@?= [])
