-- | Tests of following a branch, across restarts of the reader too.
module FollowSpec (tests, fileTests, replier) where

import Control.Concurrent.Async (concurrently)
import Control.Exception (bracket)
import Control.Monad (forM_, forever, void)
import Data.Maybe (listToMaybe)
import Data.Text qualified as Text
import Kushim (Entry (..), Ledger, Mark, SQLData (..), Where (..))
import Kushim qualified
import Kushim.Stream (Stream (..), withStream)
import Support hiding (withTestLedger)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process (ProcessHandle, createProcess, getPid, terminateProcess, waitForProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (choose, forAll, ioProperty, testProperty, (===), (==>))

tests :: Opening -> TestTree
tests withTestLedger =
    testGroup
        "follow"
        [ testCase "it gives what is there and then what comes" $ withTestLedger \ledger -> do
            append ledger "main" ["a", "b"]
            (_, seen) <- concurrently (append ledger "main" ["c", "d"]) (notes 4 ledger "main" "reader")
            seen @?= ["a", "b", "c", "d"]
        , testCase "it keeps to its kind, its condition and its branch" $ withTestLedger \ledger -> do
            append ledger "main" ["a", "b"]
            Just second <- transact ledger (Kushim.lookup "main")
            transact ledger (Kushim.mark "fork" second)
            append ledger "fork" ["b"]
            _ <- transact ledger (Kushim.extend "main" (reply second))
            append ledger "main" ["c", "b"]
            seen <- takeAll 2 (Kushim.follow ledger "main" "reader" (notes' <> Where "body = ?" [SQLText "b"]))
            map (.ref) (take 1 seen) @?= [second]
            transact ledger (Kushim.lookup "main") >>= (@?= map Just (drop 1 (map (.ref) seen))) . pure
        , testCase "a branch that moves to another line gives that line's events, and none again" $ withTestLedger \ledger -> do
            append ledger "main" ["a"]
            Just start <- transact ledger (Kushim.lookup "main")
            transact ledger (Kushim.mark "other" start)
            append ledger "other" ["x", "y"]
            append ledger "main" ["b"]
            withStream (Kushim.follow ledger "main" "reader" mempty) \stream -> do
                let next = maybe "ended" (.event.text) <$> stream.next
                    move ref = transact ledger (Kushim.mark "main" ref)
                Just end <- transact ledger (Kushim.lookup "other")
                (,) <$> next <*> next >>= (@?= ("a", "b"))
                move end
                (,) <$> next <*> next >>= (@?= ("x", "y"))
                -- Back where it has been: only what is appended there is new.
                move start
                append ledger "main" ["c"]
                next >>= (@?= "c")
        , testCase "after an event that the reader names, it gives what follows, with no mark" $ withTestLedger \ledger -> do
            append ledger "main" ["a", "b", "c"]
            seen <- takeAll 3 (Kushim.followAfter ledger "main" Nothing mempty)
            takeAll 2 (Kushim.followAfter ledger "main" ((.ref) <$> listToMaybe seen) mempty) >>= (@?= drop 1 seen)
        , testProperty "from any event to any other of a tree, it gives those on the way to the one that aren't on the way to the other" $
            forAll tree \parents ->
                not (null parents) ==> forAll ((,) <$> choose (0, length parents - 1) <*> choose (0, length parents - 1)) \(from, to) -> ioProperty $ withTestLedger \ledger -> do
                    entries <- grow ledger parents
                    let (handled, before) = entries !! from
                        (end, path) = entries !! to
                    transact ledger (Kushim.mark "reader" handled >> Kushim.mark "main" end >> () <$ Kushim.extend "main" (note "end"))
                    let expected = filter (`notElem` before) path <> ["end"]
                    seen <- notes (length expected) ledger "main" "reader"
                    pure (seen === expected)
        , testCase "it waits for a branch that isn't there yet" $ withTestLedger \ledger -> do
            append ledger "main" ["a"]
            (_, seen) <- concurrently (append ledger "later" ["b"]) (notes 1 ledger "later" "reader")
            seen @?= ["b"]
        ]

fileTests :: TestTree
fileTests =
    testGroup
        "follow on a file"
        [ testCase "it starts after the reader's mark when the ledger is opened again" $ withFile \path -> do
            Kushim.withLedger path \ledger -> do
                append ledger "main" ["a", "b", "c"]
                withStream (Kushim.follow ledger "main" "reader" mempty) \stream -> do
                    Just first <- stream.next
                    transact ledger (Kushim.mark "reader" first.ref)
                    -- Read, but not marked as handled.
                    Just second <- stream.next
                    texts [first, second] @?= ["a", "b"]
            Kushim.withLedger path \ledger -> do
                append ledger "main" ["d"]
                notes 3 ledger "main" "reader" >>= (@?= ["b", "c", "d"])
        , testCase "a reader that is killed as it goes answers each event once" $ withFile \path -> Kushim.withLedger path \ledger -> do
            let asked = 60
            append ledger "main" (map (Text.pack . show) [1 .. asked])
            let answered number = transact ledger do
                    there <- Kushim.query replies
                    if length there >= number then pure there else Kushim.retry
            forM_ [10, 20 .. asked - 10] \number -> do
                command <- helper ["reply", path]
                bracket (createProcess command) (\(_, _, _, process) -> kill process >> waitForProcess process) \_ -> void (answered number)
            command <- helper ["reply", path]
            answers <- bracket (createProcess command) (\(_, _, _, process) -> terminateProcess process >> waitForProcess process) \_ -> answered asked
            questions <- transact ledger (Kushim.query notes')
            map (.event) answers @?= map (reply . (.ref)) questions
        ]

append :: Ledger -> Mark -> [Text.Text] -> IO ()
append ledger name = mapM_ (transact ledger . Kushim.extend name . note)

notes :: Int -> Ledger -> Mark -> Mark -> IO [Text.Text]
notes number ledger branch reader = texts <$> takeAll number (Kushim.follow ledger branch reader mempty)

kill :: ProcessHandle -> IO ()
kill process =
    getPid process >>= mapM_ (signalProcess sigKILL)

-- | Answers each note on `main` with a reply on `replies`, for as long as it runs.
replier :: FilePath -> IO ()
replier path = Kushim.withLedger path \ledger ->
    withStream (Kushim.follow ledger "main" "replier" mempty) \stream -> forever do
        stream.next >>= mapM_ \question ->
            transact ledger (Kushim.extend "replies" (reply question.ref) >> Kushim.mark "replier" question.ref)
