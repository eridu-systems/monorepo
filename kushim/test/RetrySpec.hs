-- | Tests of retry: what wakes a transaction that waits.
module RetrySpec (tests, fileTests) where

import Control.Concurrent.Async (concurrently, race, withAsync)
import Control.Concurrent.Async qualified as Async
import Control.Monad (forM_, void, when)
import Data.Text qualified as Text
import Kushim (Transaction)
import Kushim qualified
import Support hiding (withTestLedger)
import System.Process (readCreateProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: Opening -> TestTree
tests withTestLedger =
    testGroup
        "retry"
        [ testCase "an append through the same ledger wakes it" $ withTestLedger \ledger ->
            pingPong ledger ledger
        , testCase "a mark that moves wakes it" $ withTestLedger \ledger -> do
            first <- transact ledger (Kushim.extend "main" (note "first"))
            let marked = Kushim.lookup "reader" >>= maybe Kushim.retry pure
            (_, found) <- concurrently (transact ledger (Kushim.mark "reader" first)) (transact ledger marked)
            found @?= first
        , testCase "what it wrote before it waited is undone, and it holds nobody up" $ withTestLedger \ledger -> do
            let waiting = do
                    _ <- Kushim.extend "waiter" (note "waiter")
                    others <- Kushim.lookup "main"
                    when (others == Nothing) Kushim.retry
            withAsync (transact ledger waiting) \waiter -> do
                transact ledger (Kushim.query mempty) >>= (@?= []) . texts
                _ <- transact ledger (Kushim.extend "main" (note "main"))
                Async.wait waiter
            transact ledger (Kushim.query mempty) >>= (@?= ["main", "waiter"]) . texts
        , testCase "a wait can be cancelled" $ withTestLedger \ledger -> do
            result <- race (transact ledger (Kushim.retry :: Transaction mode ())) (transact ledger (Kushim.extend "main" (note "one")))
            either (const "waited") (const "cancelled") result @?= ("cancelled" :: String)
        ]

fileTests :: TestTree
fileTests =
    testGroup
        "retry on a file"
        [ testCase "an append through another ledger on the file wakes it" $ withFile \path ->
            Kushim.withLedger path \one -> Kushim.withLedger path \other -> pingPong one other
        , testCase "an append by another process wakes it" $ withFile \path -> Kushim.withLedger path \ledger -> do
            (_, found) <- concurrently (helper ["append", path, "note", "3"] >>= (`readCreateProcess` "")) (transact ledger (atLeast 3))
            found @?= 3
        ]

atLeast :: Int -> Transaction mode Int
atLeast number = do
    found <- length <$> Kushim.query mempty
    if found >= number then pure found else Kushim.retry

-- | Two sides that each append only once they have seen the other's last note, so a wake-up that is lost stops both.
pingPong :: Kushim.Ledger -> Kushim.Ledger -> IO ()
pingPong one other = do
    let side ledger turns = forM_ turns \turn -> do
            void (transact ledger (atLeast turn))
            transact ledger (Kushim.extend "main" (note (Text.pack (show turn))))
    void (concurrently (side one [0, 2 .. 198]) (side other [1, 3 .. 199]))
    transact one (Kushim.query mempty) >>= (@?= map (Text.pack . show) [0 .. 199 :: Int]) . texts
