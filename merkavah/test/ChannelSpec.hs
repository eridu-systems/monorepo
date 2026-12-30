-- | What agents say to each other over a ledger that one of them serves.
module ChannelSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Monad (guard, unless, void)
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import Facetious (identity, identityToText, loadKeyPair, userDirectory)
import Kushim (Entry (..), Ledger, Where, ofKind)
import Kushim qualified
import Merkavah
import Merkavah.Agent (awaitOn, onBranch)
import Merkavah.Channel.Internal (Message (..))
import Merkavah.Channel.Internal qualified as Channel
import Merkavah.Event (known)
import Merkavah.Feed (Happenings (..))
import Merkavah.Feed.Talk qualified as Talk
import System.Directory (doesPathExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: TestTree
tests = testCase "on a served ledger one is answered and hears reactions, which move no mark and wake only by one's name" $ withSystemTempDirectory "channel" \directory ->
    Kushim.withLedger (directory </> "board.db") \shared -> Kushim.withLedger (directory </> "ledger.db") \ledger -> do
        let socket = directory </> "socket"
            board = Channel.ledgerOf "board"
            says by = Channel.say ledger by board "general"
            newest =
                onBranch shared "general" (Kushim.query (Kushim.newest 1 (ofKind "said"))) >>= \case
                    [entry] -> pure Message{served = board, channel = "general", ref = entry.ref}
                    _ -> assertFailure "nothing is said there"
            called = Channel.mentions "nammu"
        home <- userDirectory
        keys <- loadKeyPair (home </> "identity")
        Text.IO.appendFile (home </> "known") ("board " <> identityToText (identity keys) <> " " <> Text.pack socket <> "\n")
        running shared (openTo (UnixSocket socket) ["board"]) "board" do
            within (untilThere socket)
            says "Ada" "The barley came in."
            running ledger (Channel.copyFrom board (20 * 60) called <> Channel.wakeWhen called) "nammu" do
                -- it hears from here on
                within (void (Kushim.transact ledger (Kushim.lookup "nammu/hears/board" >>= maybe Kushim.retry pure)))
                says "Ada" "@Nammu, nine sacks?"
                hearing ledger "heard" 2
                question <- Channel.find ledger "nammu" "nine sacks" >>= maybe (assertFailure "it isn't found") pure
                newest >>= (@?= question)
                Channel.reply ledger "nammu" question "It was ten, says @Nammu."
                answer <- newest
                Channel.react ledger "Enki" question "🐐"
                Channel.react ledger "nammu" question "🌾"
                Channel.react ledger "Ada" answer "👍"
                hearing ledger "heard" 4
                Channel.forkAfter ledger "nammu" question "goats" "And the goats?"
                threadDelay 1_000_000
                reactions <- drop 2 <$> of' ledger "nammu" (ofKind "heard")
                [(known "in" entry, known "by" entry, known "answers" entry, entry.event.text) | entry <- reactions] @?= [(Just "board/general", Just "Enki", Just "@Nammu, nine sacks?", "🐐"), (Just "board/general", Just "Ada", Just "It was ten, says @Nammu.", "👍")]
                newest >>= (@?= answer)
                length <$> of' ledger "nammu" (ofKind ".woken") >>= (@?= 1)
                off <- Kushim.transact shared (Kushim.query (ofKind "said"))
                [(known "by" entry, entry.parent, entry.event.text) | entry <- off, entry.event.text `elem` ["🐐", "🌾", "👍"]] @?= [(Just "Enki", Just question.ref, "🐐"), (Just "nammu", Just question.ref, "🌾"), (Just "Ada", Just answer.ref, "👍")]
                -- where it has said nothing yet, it hears nothing by itself
                Channel.say ledger "Ada" board "wool" "Enki shears the sheep."
                unread <- Channel.unread ledger "nammu" board "wool"
                [(known "in" entry, known "by" entry, entry.event.text) | entry <- unread] @?= [(Just "board/wool", Just "Ada", "Enki shears the sheep.")]
                Channel.unread ledger "nammu" board "wool" >>= (@?= 0) . length
                Channel.say ledger "Ada" board "wool" "With what?"
                map (.event.text) <$> Channel.unread ledger "nammu" board "wool" >>= (@?= ["With what?"])
                Channel.find ledger "nammu" "Enki shears" >>= (@?= Nothing)
                missed <- Channel.findMissed ledger "nammu" "enki  shears" >>= maybe (assertFailure "what it wasn't shown isn't found") pure
                Channel.reply ledger "nammu" missed "Thanks."
                map (\entry -> (entry.event.text, known "answers" entry)) . drop 2 <$> of' shared "wool" (ofKind "said") >>= (@?= [("Thanks.", Just (Kushim.written missed.ref))])
                Channel.findMissed ledger "nammu" "Thanks" >>= (@?= Nothing)
                Channel.unread ledger "nammu" board "general" >>= (@?= 0) . length
                map (.event.text) <$> Channel.around ledger "nammu" missed >>= (@?= ["Enki shears the sheep.", "With what?", "Thanks."])
                let Happenings talk = Channel.talk board
                (happenings, Happenings later) <- talk ledger "nammu"
                sort [(message.place, message.text, message.isOwn) | Talk.Said message <- happenings, message.by /= "Enki"]
                    @?= sort ([("general on board", text, False) | text <- ["The barley came in.", "@Nammu, nine sacks?"]] <> [("general on board", "It was ten, says @Nammu.", True), ("goats on board", "And the goats?", True)] <> [("wool on board", text, False) | text <- ["Enki shears the sheep.", "With what?"]] <> [("wool on board", "Thanks.", True)])
                [message | Talk.Reacted message <- happenings] @?= map Kushim.written [question.ref, question.ref, answer.ref]
                Channel.say ledger "Ada" board "wool" "Bye."
                (new, _) <- later ledger "nammu"
                [message.text | Talk.Said message <- new] @?= ["Bye."]
                map (.event.text) <$> of' shared "goats" (ofKind "said") >>= (@?= ["The barley came in.", "@Nammu, nine sacks?", "And the goats?"])
  where
    of' :: Ledger -> Mark -> Where -> IO [Entry]
    of' ledger branch = onBranch ledger branch . Kushim.query
    running :: Ledger -> (Mark -> Agent) -> Mark -> IO a -> IO a
    running ledger agent branch action = let Agent start = agent branch in withAsync (start ledger) \_ -> action
    hearing :: Ledger -> Text -> Int -> IO ()
    hearing ledger kind count = within (void (awaitOn ledger "nammu" (guard . (>= count) . length <$> Kushim.query (ofKind kind))))
    within action = timeout 20_000_000 action >>= maybe (assertFailure "it isn't heard") pure
    untilThere path = doesPathExist path >>= \there -> unless there (threadDelay 50_000 >> untilThere path)
