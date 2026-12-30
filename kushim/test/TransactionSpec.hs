-- | Tests of transactions: what they leave behind, and many at once.
module TransactionSpec (tests, fileTests, appender) where

import Control.Concurrent.Async (forConcurrently_)
import Control.Exception (throw, try)
import Control.Monad (forM_, replicateM_, void)
import Data.List (sort)
import Data.Text qualified as Text
import Kushim (Entry (..), LedgerError (..), Ref (..))
import Kushim qualified
import Support hiding (withTestLedger)
import System.IO (hFlush, stdout)
import System.Process (readCreateProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: Opening -> TestTree
tests withTestLedger =
    testGroup
        "transactions"
        [ testCase "an append is read back, and is where the mark points" $ withTestLedger \ledger -> do
            first <- transact ledger (Kushim.extend "main" (note "first"))
            second <- transact ledger (Kushim.extend "main" (note "second"))
            transact ledger (Kushim.lookup "main") >>= (@?= Just second)
            transact ledger (Kushim.query mempty)
                >>= (@?= [Entry{ref = first, parent = Nothing, event = note "first"}, Entry{ref = second, parent = Just first, event = note "second"}])
            transact ledger (Kushim.get second) >>= (@?= note "second") . (.event)
        , testCase "a transaction reads what it wrote" $ withTestLedger \ledger -> do
            read' <- transact ledger (Kushim.extend "main" (note "first") >> Kushim.query mempty)
            texts read' @?= ["first"]
        , testCase "a transaction that throws leaves nothing, and the ledger goes on" $ withTestLedger \ledger -> do
            failed <- try (transact ledger (Kushim.extend "main" (note "undone") >> Kushim.get nowhere))
            failed @?= Left (UnknownRef nowhere)
            thrown <- try (transact ledger (Kushim.extend "main" (note "undone") >> throw (OtherSchema 9)))
            thrown @?= (Left (OtherSchema 9) :: Either LedgerError ())
            transact ledger ((,) <$> Kushim.lookup "main" <*> Kushim.query mempty) >>= (@?= (Nothing, []))
            void (transact ledger (Kushim.extend "main" (note "kept")))
            transact ledger (Kushim.query mempty) >>= (@?= ["kept"]) . texts
        , testCase "a ref is the hash of the parent and of what the event says" $ withTestLedger \ledger -> do
            let append name event = transact ledger (Kushim.extend name event)
            first <- append "one" (note "same")
            append "two" (note "same") >>= (@?= first)
            second <- append "one" (note "same")
            (second == first) @?= False
            append "two" (note "same") >>= (@?= second)
            -- Of the lengths and bytes of "", "note" and "same", as b3sum has it.
            first @?= Ref "18532950188b798de5fb9f21431cd848e7a3e8e8722eb53c1b487a888f816c1f"
        , testCase "threads that write at once lose nothing" $ withTestLedger \ledger -> do
            forConcurrently_ [1 .. 8 :: Int] \thread -> replicateM_ 25 (transact ledger (Kushim.extend "main" (note (Text.pack (show thread)))))
            unbroken ledger 200
        , testCase "a transaction overtaken by a writer runs again on what that wrote" $ withTestLedger \ledger -> do
            let increment = do
                    counted <- Kushim.query mempty
                    void (Kushim.extend "main" (note (Text.pack (show (length counted)))))
            forConcurrently_ [1 .. 8 :: Int] \_ -> replicateM_ 10 (transact ledger increment)
            numbers <- texts <$> transact ledger (Kushim.query mempty)
            numbers @?= map (Text.pack . show) [0 .. 79 :: Int]
        ]

fileTests :: TestTree
fileTests =
    testGroup
        "transactions on a file"
        [ testCase "the ledger is there when the file is opened again" $ withFile \path -> do
            ref <- Kushim.withLedger path \ledger -> transact ledger (Kushim.extend "main" (note "kept"))
            Kushim.withLedger path \ledger -> transact ledger (Kushim.lookup "main") >>= (@?= Just ref)
        , testCase "processes that open a new file and write at once lose nothing" $ withFile \path -> do
            forConcurrently_ ["a", "b", "c", "d"] \name -> helper ["append", path, name, "25"] >>= (`readCreateProcess` "")
            Kushim.withLedger path (`unbroken` 100)
        ]

nowhere :: Ref
nowhere = Ref (Text.replicate 64 "0")

-- | Appends so many notes to the mark `main`, each in a transaction of its own, and prints each one's text once it is there.
appender :: FilePath -> String -> Int -> IO ()
appender path name number = Kushim.withLedger path \ledger ->
    forM_ [1 .. number] \index -> do
        let text = name <> "/" <> show index
        _ <- transact ledger (Kushim.extend "main" (note (Text.pack text)))
        putStrLn text >> hFlush stdout

-- | There are so many notes, and each follows the one before it.
unbroken :: Kushim.Ledger -> Int -> IO ()
unbroken ledger number = do
    entries <- transact ledger (Kushim.query mempty)
    length entries @?= number
    drop 1 (map (.parent) entries) @?= map (Just . (.ref)) (take (number - 1) entries)
    length (sort (texts entries)) @?= number
