-- | What an agent is at, as its branch says it.
module StandingSpec (tests) where

import Control.Monad (void)
import Data.Aeson (object, (.=))
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time (LocalTime (..), TimeOfDay (..), ZonedTime (..), fromGregorian, utc)
import Kushim (Entry (..), Ledger, Mark, Mode (..), Ref, Transaction)
import Kushim qualified
import Merkavah.Event hiding (answered, asked, ended, forked)
import Merkavah.Event qualified
import Merkavah.Inference (Call (..), Effort (..), Message (..), Part (..), Stop (..))
import Merkavah.Moment (Moment (..))
import Merkavah.Run (end, fork, tell)
import Merkavah.Standing
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "what an agent is at"
        [ testCase "one that is told something works until it has answered" $ withLedger \ledger -> do
            stands ledger "nammu" >>= (@?= Nothing)
            tell ledger "nammu" "ninshubur" "Count the jars."
            doingOf ledger "nammu" >>= (@?= Just Working)
            sent <- Kushim.transact ledger (asked "nammu" (clock 9 0))
            doingOf ledger "nammu" >>= (@?= Just Working)
            [call] <- Kushim.transact ledger (answered "nammu" sent (clock 9 1) [ToolCall Call{callID = "one", tool = "haskell", arguments = object ["code" .= ("length jars" :: Text)]}])
            doingOf ledger "nammu" >>= (@?= Just Working)
            Kushim.transact ledger do
                void (Kushim.extend "nammu" (result call "one" (clock 9 2) False False [] "41"))
                next <- asked "nammu" (clock 9 2)
                void (answered "nammu" next (clock 9 3) [saying "There are 41."])
            doingOf ledger "nammu" >>= (@?= Just Resting)
            fmap (.on) <$> stands ledger "nammu" >>= (@?= Just (Just "Count the jars."))
            fmap (fmap (.event.text) . (.latest)) <$> stands ledger "nammu" >>= (@?= Just (Just "There are 41."))
        , testCase "one that ends its answer to a person with a question waits for them" $ withLedger \ledger -> do
            tell ledger "nammu" "ninshubur" "Count the jars."
            says ledger "nammu" "I found two stores.\n\nWhich of them?"
            doingOf ledger "nammu" >>= (@?= Just (Asking "Which of them?"))
            tell ledger "nammu" "ninshubur" "Both."
            doingOf ledger "nammu" >>= (@?= Just Working)
        , testCase "one that asks waits until a person answers, whatever it does meanwhile" $ withLedger \ledger -> do
            tell ledger "nammu" "ninshubur" "Go."
            void (Kushim.transact ledger (Kushim.extend "nammu" (Merkavah.Event.asked (clock 9 0) "May I?")))
            tell ledger "nammu" "scout" "I'm there."
            doingOf ledger "nammu" >>= (@?= Just (Asking "May I?"))
            tell ledger "nammu" "ninshubur" "Yes."
            doingOf ledger "nammu" >>= (@?= Just Working)
        , testCase "one whose question is to another agent waits for no person" $ withLedger \ledger -> do
            tell ledger "nammu" "scout" "I'm there."
            says ledger "nammu" "Is it cold?"
            doingOf ledger "nammu" >>= (@?= Just Resting)
        , testCase "one whose model doesn't answer is stuck, until it does" $ withLedger \ledger -> do
            tell ledger "nammu" "ninshubur" "Go."
            sent <- Kushim.transact ledger do
                sent <- asked "nammu" (clock 9 0)
                sent <$ Kushim.extend "nammu" (failed sent (clock 9 1) "overloaded")
            doingOf ledger "nammu" >>= (@?= Just (Stuck "overloaded"))
            void (Kushim.transact ledger (mapM_ (Kushim.extend "nammu") (output sent (saying "Here."))))
            doingOf ledger "nammu" >>= (@?= Just Working)
        , testCase "one whose next request is held back waits, since then, until that is there" $ withLedger \ledger -> do
            tell ledger "nammu" "ninshubur" "Go."
            void (Kushim.transact ledger (Kushim.extend "nammu" (heldBack (clock 9 0) "the harvest")))
            tell ledger "nammu" "ninshubur" "Go on."
            doingOf ledger "nammu" >>= (@?= Just (Waiting (clock 9 0) "the harvest"))
            sent <- Kushim.transact ledger (asked "nammu" (clock 9 5))
            doingOf ledger "nammu" >>= (@?= Just Working)
            void (Kushim.transact ledger (answered "nammu" sent (clock 9 6) [saying "Here."]))
            doingOf ledger "nammu" >>= (@?= Just Resting)
        , testCase "a fork is on what it was made for, until it is ended" $ withLedger \ledger -> do
            tell ledger "nammu" "ninshubur" "Count the jars."
            says ledger "nammu" "Yes."
            fork ledger "nammu" Nothing "scout" "Look in the cellar."
            tell ledger "scout" "nammu" "Thank you."
            fmap (\standing' -> (standing'.original, standing'.on)) <$> stands ledger "scout" >>= (@?= Just (Just "nammu", Just "Look in the cellar."))
            end ledger "scout"
            stands ledger "scout" >>= (@?= Nothing)
        ]
  where
    withLedger action = withSystemTempDirectory "standing" \directory -> Kushim.withLedger (directory </> "ledger.db") action
    clock hour minute = Moment (ZonedTime (LocalTime (fromGregorian 2026 12 24) (TimeOfDay hour minute 0)) utc)
    saying text = Assistant [Text text]
    says ledger branch text = Kushim.transact ledger (asked branch (clock 9 0) >>= \sent -> void (answered branch sent (clock 9 1) [saying text]))
    doingOf ledger branch = fmap (.doing) <$> stands ledger branch

asked :: Mark -> Moment -> Transaction RW Ref
asked branch at = Kushim.extend branch (request at "claude" Low [] 0 [])

-- | A whole answer to a request.
answered :: Mark -> Ref -> Moment -> [Message] -> Transaction RW [Ref]
answered branch sent at messages = do
    outputs <- mapM (Kushim.extend branch) (mapMaybe (output sent) messages)
    outputs <$ Kushim.extend branch (Merkavah.Event.answered sent at (Stopped Finished) Nothing Nothing)

stands :: Ledger -> Mark -> IO (Maybe Standing)
stands ledger branch = Kushim.transact ledger (Kushim.lookup branch >>= maybe (pure Nothing) (standing (`elem` ["nammu", "scout"])))
