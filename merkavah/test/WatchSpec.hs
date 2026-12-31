-- | A ledger as someone outside of its agents sees it, in a file and over a service that goes away.
module WatchSpec (tests) where

import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM
import Control.Exception (bracket)
import Control.Monad (forM_, void)
import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text qualified as Text
import Facetious (Address (UnixSocket), Listener (..), connect, dial, identity, listenAt, newKeys, serve)
import Kushim (Entry (..), Event (..))
import Kushim qualified
import Kushim.Internal.Remote (serveLedgerWithin, withRemoteLedgerWithin)
import Kushim.Remote (Access (Writing))
import Merkavah.Event
import Merkavah.Moment (now)
import Merkavah.Run (tell)
import Merkavah.Standing
import Merkavah.Watch
import Network.Socket qualified as Socket
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "watching a ledger"
        [ testCase "a long branch is there whole, in order, and goes on" $ withSystemTempDirectory "watch" \directory -> do
            let open :: Opening
                open = Kushim.withLedger (directory </> "ledger.db")
            at <- now
            open \ledger -> do
                Kushim.transact ledger (forM_ [1 .. 1500 :: Int] \number -> Kushim.extend "nammu" (told "ada" at (Text.show number)))
                watchBranch open "nammu" mempty \branch -> do
                    await branch ((== map Text.show [1 .. 1500 :: Int]) . texts)
                    tell ledger "nammu" "ada" "and one"
                    await branch ((== ["1500", "and one"]) . drop 1499 . texts)
        , testCase "a branch that is moved back is what it is then" $ withSystemTempDirectory "watch" \directory -> do
            let open :: Opening
                open = Kushim.withLedger (directory </> "ledger.db")
                say text = now >>= \at -> open \ledger -> Kushim.transact ledger (Kushim.extend "nammu" (told "ada" at text))
            first <- say "one"
            void (say "two")
            watchBranch open "nammu" mempty \branch -> do
                await branch ((== ["one", "two"]) . texts)
                open \ledger -> Kushim.transact ledger (Kushim.mark "nammu" first)
                await branch ((== ["one"]) . texts)
                void (say "three")
                await branch ((== ["one", "three"]) . texts)
        , testCase "over a service, what a person sees of an agent is behind while that is gone, and then goes on" $ withSystemTempDirectory "watch" \directory -> do
            [service, person] <- mapM (const newKeys) [1, 2 :: Int]
            let address = UnixSocket (directory </> "socket")
                served :: IO a -> IO a
                served action = Kushim.withLedger (directory </> "ledger.db") \ledger -> bracket (listenAt address) Socket.close \socket -> withAsync (serve Listener{keys = service, socket} (pure . Just) \_ -> serveLedgerWithin 1 Writing ledger) (const action)
                asPerson :: Opening
                asPerson = withRemoteLedgerWithin 1 (dial address >>= connect person (== identity service))
            at <- now
            served $ asPerson \ledger -> Kushim.transact ledger (void (Kushim.extend "nammu" (told "scout" at "Wake up.")))
            watchBranch asPerson "nammu" mempty \branch -> watchAgents asPerson \agents -> do
                served do
                    asPerson \ledger -> tell ledger "nammu" "ada" "Count the jars."
                    await branch ((== ["Wake up.", "Count the jars."]) . texts)
                    await agents (\found -> fmap (\stands -> (stands.on, stands.doing)) (Map.lookup "nammu" found) == Just (Just "Count the jars.", Working))
                    awaitThat branch (not . isJust . (.behind))
                awaitThat branch (isJust . (.behind))
                (.latest) <$> atomically branch >>= (@?= ["Wake up.", "Count the jars."]) . texts
                served do
                    asPerson \ledger -> tell ledger "nammu" "ada" "And the lids."
                    await branch ((== ["Wake up.", "Count the jars.", "And the lids."]) . texts)
                    await agents (\found -> ((.on) =<< Map.lookup "nammu" found) == Just "And the lids.")
        ]
  where
    texts entries = [entry.event.text | entry <- toList entries, entry.event.kind == "told"]
    await watched right = awaitThat watched (right . (.latest))

awaitThat :: STM (Watched value) -> (Watched value -> Bool) -> IO ()
awaitThat watched right = timeout 60_000_000 (atomically (watched >>= check . right)) >>= maybe (assertFailure "it doesn't come to that") pure
