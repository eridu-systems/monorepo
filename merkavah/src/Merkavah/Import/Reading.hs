-- | What an agent of Merkavah 2 knew of an event of its ledger.
module Merkavah.Import.Reading (Imported (..), eventFrom) where

import Control.Applicative ((<|>))
import Data.Aeson (Value (..))
import Data.Aeson.Key (Key)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Text (encodeToLazyText)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Kushim (Event, Ref, written)
import Merkavah.Event (newEvent, timed)
import Merkavah.Inference (Call (..), CallID (..), Part (Text), Result (..), inWords)
import Merkavah.Moment (Moment)

-- | An event as Merkavah 2 kept it, whole: the number it had in its ledger, the ref it was shown by, what it was and how it was handled, what the model read of it, and its own JSON.
data Imported = Imported {number :: Int64, at :: Moment, shownAs :: Text, was :: Text, handling :: Text, notice :: Bool, body :: Value, payload :: Value}

-- | What the model read of an imported event, with a word for each file that was there.
wordsOf :: Imported -> Text
wordsOf this = case this.body of
    Array elements -> foldMap element elements
    _ -> ""
  where
    element = \case
        Object fields | Just (String "PlainText") <- KeyMap.lookup "tag" fields, Just (String text') <- KeyMap.lookup "contents" fields -> text'
        Object fields | Just (String what) <- KeyMap.lookup "tag" fields -> "[" <> Text.toLower what <> "]"
        _ -> ""

-- | It as an event of today, given the calls that have no result yet, by the ID that they had there, each with the ref and the ID that it has here. A call that wasn't the agent's tool's, or a result without a call, is told as something that happened. @.number@ is the one that it had, and @.was@ its name there.
eventFrom :: Map Text (Ref, Text) -> Imported -> (Event, Maybe Text)
eventFrom open this = case readingOf this of
    Said text' -> (made "said" [] text', Nothing)
    Called call
        | call.tool == "haskell" -> (made "call" [("tool", call.tool), (".id", ownID)] (json call.arguments), Just (idOf call.callID))
        | otherwise -> (made "called" [("tool", call.tool)] (json call.arguments), Nothing)
    Answered result
        | Just (call, name) <- Map.lookup (idOf result.callID) open -> (made "result" ([(".call", written call), (".id", name)] <> failing result) (textIn result), Nothing)
        | otherwise -> (made "answered" (failing result) (textIn result), Nothing)
    Reached what about text' -> (made what about text', Nothing)
    Unread -> (made ".unread" [(".kind", this.was)] (json this.payload), Nothing)
  where
    made kind fields = newEvent kind (fields <> [(".number", number), (".was", this.shownAs)] <> timed this.at)
    number = Text.show this.number
    ownID = "v2-" <> number
    failing result = [("failed", "yes") | result.failed]
    textIn result = inWords result.output
    idOf (CallID name) = name
    json :: Value -> Text
    json = Lazy.toStrict . encodeToLazyText

data Reading
    = Said Text
    | -- | A call or a result has the ID that it had there, which later ones have again.
      Called Call
    | Answered Result
    | -- | Something from outside: what it was, what is known of it, and its text.
      Reached Text [(Text, Text)] Text
    | -- | It never read it, or it was a note of the harness, or a record of what a call of its own did.
      Unread

readingOf :: Imported -> Reading
readingOf this = case this.was of
    "Merkavah.Model.Event.Said" -> Said (wordsOf this)
    "Merkavah.Model.Event.ToolCall" | Just call <- callIn -> Called call
    "Merkavah.Model.Event.ToolResult" | Just result <- resultIn -> Answered result
    _
        | this.notice || this.handling == "Drop" -> Unread
        | Text.null said -> Reached (kindWord this.was) (whereAndWho <> marks) (fromMaybe "" note)
        | otherwise -> Reached (kindWord this.was) (whereAndWho <> marks <> [("note", about) | isNothing (field "marks" this.payload), Just about <- [note]]) said
  where
    callIn = do
        call <- field "call" this.payload
        callID <- text "callID" call
        tool <- text "tool" call
        Call (CallID callID) tool <$> field "arguments" call
    resultIn = do
        result <- field "result" this.payload
        callID <- text "callID" result
        output <- text "output" result
        pure Result{callID = CallID callID, failed = text "tag" result == Just "Failed", output = [Text output]}
    whereAndWho = [("in", place) | Just place <- [text "source" this.payload <|> text "placeName" this.payload]] <> [("by", who) | Just who <- [text "speaker" this.payload <|> sender]]
    marks = case field "marks" this.payload of
        Just (Object found) -> [(Key.toText name, mark) | (name, String mark) <- KeyMap.toList found]
        _ -> []
    sender = text "senderName" this.payload <|> text "sender" this.payload
    note = text "note" this.payload
    -- its text began with what the header says
    said = fromMaybe (wordsOf this) (afterLead <|> (sender >>= \who -> Text.stripPrefix (who <> ": ") (wordsOf this)))
    afterLead = do
        rest <- text "lead" this.payload >>= (`Text.stripPrefix` wordsOf this)
        pure (Text.replace "\n  " "\n" (fromMaybe rest (Text.stripPrefix ": " rest <|> Text.stripPrefix " " rest)))

-- | The kind, as its header there had it.
kindWord :: Text -> Text
kindWord was
    | Just heard <- Text.stripPrefix "Merkavah.Discord.Heard<Merkavah.Discord." was = "discord" <> changed heard
    | "Merkavah.Chat.Heard<" `Text.isPrefixOf` was = "chat"
    | "Merkavah.Job." `Text.isPrefixOf` was = "job"
    | otherwise = case was of
        "Merkavah.Message.Event.Received" -> "message"
        "Merkavah.Alarm.Rang" -> "alarm"
        _ -> Text.replace "Merkavah." "" was
  where
    changed heard
        | "Edited" `Text.isPrefixOf` heard = "-edit"
        | "Deleted" `Text.isPrefixOf` heard = "-delete"
        | "Reaction" `Text.isInfixOf` heard = "-reaction"
        | otherwise = ""

field :: Key -> Value -> Maybe Value
field name = \case
    Object fields -> KeyMap.lookup name fields
    _ -> Nothing

text :: Key -> Value -> Maybe Text
text name value = case field name value of
    Just (String found) -> Just found
    _ -> Nothing
