-- | Writes a made-up ledger, a day of an agent and of its fork, for programs that show one: `demo-ledger FILE`.
module Main (main) where

import Control.Monad (forM_, void)
import Data.Aeson (object, (.=))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (LocalTime (..), ZonedTime (..), addLocalTime, fromGregorian, hoursToTimeZone, midday)
import Kushim (Event, Ledger, Mark, Ref (..))
import Kushim qualified
import Merkavah.Event hiding (asked, request, running)
import Merkavah.Event qualified as Event
import Merkavah.Inference (Call (..), CallID (..), Effort (..), Message (..), Part (..), Stop (..), Thought (..), ThoughtForm (..), Usage (..))
import Merkavah.Moment (Moment (..))
import System.Environment (getArgs)

main :: IO ()
main =
    getArgs >>= \case
        [file] -> Kushim.withLedger file day
        _ -> ioError (userError "usage: demo-ledger FILE")

day :: Ledger -> IO ()
day ledger = do
    void (say (part "prompt" "You are Nammu. You keep the barley accounts."))
    start <- say (told "ninshubur" (at 0) "Good morning, Nammu. The granary by the canal needs counting before the boats come.")
    wake start
    first <- request 1 0 [start]
    think first "The tablets of the canal granary are in `granary/`. I'll count what they say before I promise anything."
    counting <- call first "c1" "sum <$> (traverse readTablet =<< ls \"granary/*.tablet\")"
    ends first 2 (Usage 1200 0 1180 90)
    counted <- say (result counting "c1" (at 3) False False [] "29086")
    second <- request 3 1 [counted]
    speak second "The canal granary holds **29,086** measures of barley, over 37 months:\n\n- 28,000 of the last harvest\n- 1,086 of seed grain, which stays\n\nI've signed the tablet."
    ends second 4 (Usage 40 2380 60 120)
    from <- say (folded (at 5) 1 (Events start second (1200 :| [300])) (Just "2026-12-24 12:00") (Just "2026-12-24 12:04") Nothing "ninshubur asked for the canal granary before the boats. I counted 29,086 measures and signed the tablet.")
    asked <- say (newEvent "heard" ([("in", "board/general"), ("by", "Kushim"), (".name", Kushim.written (Ref (Text.replicate 64 "7")))] <> timed (at 60)) "@Nammu does that include the seed grain? The brewers ask for 14,000.")
    wake asked
    third <- request 61 2 [asked]
    think third "Kushim wants beer. The seed grain isn't for that."
    answering <- call third "c2" "reply \"seed grain\" \"It does: 1,086 of it is seed, and stays.\""
    failing <- call third "c3" "brewers <- readTablet \"brewery/orders\""
    ends third 62 (Usage 80 2560 70 200)
    void (say (result answering "c2" (at 63) False False [] ""))
    void (say (result failing "c3" (at 63) False True [] "brewery/orders: does not exist (No such file or directory)"))
    fourth <- request 63 3 []
    speak fourth "Answered. The brewers' orders aren't here, so I can't say if 14,000 is right."
    ends fourth 64 (Usage 60 2900 40 60)
    fork from
    rang <- say (newEvent "alarm" (("name", "boats") : timed (at 180)) "The boats should be at the quay.")
    wake rang
    fifth <- request 180 3 []
    void (say (failed fifth (at 180) "the API answered 529: overloaded"))
    speak fifth "Three boats are in. I"
    void (say (answered fifth (at 181) (BrokeOff "the agent stopped") Nothing Nothing))
  where
    say = on "nammu"
    on :: Mark -> Event -> IO Ref
    on branch = Kushim.transact ledger . Kushim.extend branch
    wake = void . say . woken
    request minute keep new = say (Event.request (at minute) "claude-opus-5-6" Medium [] keep new)
    think sent text = mapM_ say (output sent (Thinking (Thought text Summarised Nothing)))
    speak sent text = mapM_ say (output sent (Assistant [Text text]))
    call sent name code = maybe (pure sent) say (output sent (ToolCall (Call (CallID name) "haskell" (object ["code" .= (code :: Text)]))))
    ends sent minute usage = void (say (answered sent (at minute) (Stopped Finished) (Just usage) (Just 0.02)))
    fork from = do
        Kushim.transact ledger (Kushim.mark "scribe" from)
        void (on "scribe" (began "scribe" "nammu" (at 70)))
        task <- on "scribe" (told "nammu" (at 70) "Copy the canal tablets for the temple, and tell me when they are dry.")
        void (on "scribe" (woken task))
        sent <- on "scribe" (Event.request (at 70) "claude-opus-5-6" Medium [] 3 [task])
        forM_ ["Twelve tablets, copied.", "They dry until evening."] \text -> mapM_ (on "scribe") (output sent (Assistant [Text text]))
        void (on "scribe" (answered sent (at 75) (Stopped Finished) (Just (Usage 50 2400 60 30)) Nothing))
        void (say (forked "scribe" from))

-- | So many minutes after noon.
at :: Int -> Moment
at minutes = Moment (ZonedTime (addLocalTime (fromIntegral (60 * minutes)) (LocalTime (fromGregorian 2026 12 24) midday)) (hoursToTimeZone -8))
