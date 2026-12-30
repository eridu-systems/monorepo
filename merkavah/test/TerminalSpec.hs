-- | What a terminal shows of an agent's branch.
module TerminalSpec (tests) where

import Control.Monad (void)
import Data.Aeson (object, (.=))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (LocalTime (..), TimeOfDay (..), ZonedTime (..), fromGregorian, utc)
import Kushim (Entry (..), Ref (..))
import Kushim qualified
import Merkavah.Event hiding (asked, ended, output, told)
import Merkavah.Event qualified
import Merkavah.Inference (Call (..), Effort (Low), Message (..), Part (Text), Stop (Finished), Thought (..), ThoughtForm (Summarised))
import Merkavah.Moment (Moment (..))
import Merkavah.Terminal
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "the terminal"
        [ testCase "shows what was said, what the agent thinks of doing, and why there is no answer" do
            line (told (clock 24 9 0) "Count the jars.") @?= Just (Said (Just "ada") "Count the jars.")
            output (Assistant [Text "Three."]) @?= Just (Said Nothing "Three.")
            output (thought "**Counting the jars**\n\nI look in the store first. Then the cellar.") @?= Just (Does "Counting the jars")
            output (thought "I look in the store first. Then the cellar.") @?= Just (Does "I look in the store first")
            line (entry (Merkavah.Event.asked (clock 24 9 0) "Which jars?")) @?= Just (Said Nothing "Which jars?")
            line (entry (ended here (clock 24 9 0) (Rejected "no such model"))) @?= Just (Trouble "no such model")
        , testCase "leaves out code, and thoughts that the API keeps to itself" do
            output (ToolCall counting) @?= Nothing
            output (thought "") @?= Nothing
        , testCase "says when it was, on another day and after an hour" do
            let said = Said (Just "ada")
            snd (dated (Nothing, Nothing) [told (clock 24 9 0) "One.", told (clock 24 9 30) "Two.", told (clock 24 10 45) "Three.", told (clock 25 0 10) "Four."])
                @?= [At (clock 24 9 0), said "One.", said "Two.", At (clock 24 10 45), said "Three.", At (clock 25 0 10), said "Four."]
        , testCase "knows since when the agent thinks, and since when its code runs" $ withSystemTempDirectory "terminal" \directory -> do
            Kushim.withLedger (directory </> "ledger.db") \ledger -> do
                let isBusy = Kushim.transact ledger (Kushim.lookup "nammu" >>= maybe (pure Nothing) (\end -> Kushim.at end >> busy))
                    append = Kushim.transact ledger . Kushim.extend "nammu"
                    asked at = append (request at "claude" Low [] 0 [])
                void (append (Merkavah.Event.told "ada" (clock 24 9 0) "Count the jars."))
                isBusy >>= (@?= Nothing)
                first <- asked (clock 24 9 1)
                call <- maybe (pure first) append (Merkavah.Event.output first (ToolCall counting))
                isBusy >>= (@?= Just (Answering, clock 24 9 1))
                void (append (ended first (clock 24 9 2) (Stopped Finished)))
                isBusy >>= (@?= Just (Running, clock 24 9 2))
                void (append (result call "a" (clock 24 9 3) False False [] "3"))
                next <- asked (clock 24 9 3)
                isBusy >>= (@?= Just (Answering, clock 24 9 3))
                void (append (ended next (clock 24 9 4) (Stopped Finished)))
                isBusy >>= (@?= Nothing)
                void (asked (clock 24 9 5))
                void (append (died (clock 24 9 6) 1 "It stopped."))
                isBusy >>= (@?= Nothing)
        ]
  where
    here = Ref (Text.replicate 64 "0")
    output message = line . entry =<< Merkavah.Event.output here message
    thought text = Thinking Thought{text, form = Summarised, signature = Nothing}
    counting = Call{callID = "a", tool = "haskell", arguments = object ["code" .= ("length jars" :: Text)]}
    ended sent at ending = answered sent at ending Nothing Nothing
    told at text = entry (Merkavah.Event.told "ada" at text)
    clock day hour minute = Moment (ZonedTime (LocalTime (fromGregorian 2026 12 day) (TimeOfDay hour minute 0)) utc)
    entry event = Entry{ref = here, parent = Nothing, event}
