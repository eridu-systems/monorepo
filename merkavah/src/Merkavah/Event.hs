-- | What an agent's ledger says of its conversation with the model. A branch of the ledger is the whole state of the agent on it: what to do next is read from these.
--
-- An event is of a kind, and has a header and a body. It is what the model is shown: the kind and the header in a line, and the body under it, but for the kinds that an API has words of its own for, which are @said@, @thought@, @call@ and @result@. A kind or a field that begins with a dot is for programs, and no model sees it. A ref is written where it belongs, in a header or a body, and so are a picture's bytes.
--
-- Each kind is made by the function of its name here, or in the module that it is about, and nothing else writes one.
--
-- Of a call of the model there is a 'heldBack' if it waited, a 'request', then a 'thinking' for each title of a thought that goes on, a 'said', 'thought' or 'call' for each message that the model finishes, as it does, and an 'answered'. Nothing else that is unfinished is ever in the ledger.
module Merkavah.Event (
    -- * Any event
    newEvent,
    known,
    linked,
    ofRef,
    timed,
    timeOf,
    ofKinds,
    isHidden,
    textOf,

    -- * Calls of the model
    request,
    heldBack,
    output,
    outputKinds,
    thinking,
    callIn,
    answered,
    Ending (..),
    endingOf,
    usageIn,
    usageOf,
    failed,
    toolDeclared,
    toolIn,

    -- * The prompt
    part,
    note,

    -- * Tools
    result,
    running,
    stop,

    -- * Turns
    woken,
    told,
    asked,

    -- * Memory
    Folded (..),
    Covered (..),
    folded,
    foldedIn,

    -- * Forks
    forked,
    began,
    ended,

    -- * The process
    died,
) where

import Data.Aeson qualified as Aeson
import Data.Aeson.Text (encodeToLazyText)
import Data.Foldable (toList)
import Data.List (intersperse)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Lazy qualified as Lazy
import Haskcord qualified
import Kushim (Entry (..), Event (..), Ref (..), SQLData (..), Where (..), refsIn, written)
import Kushim qualified
import Merkavah.Inference (Call (..), CallID (..), Effort, Message (..), Stop (..), Thought (..), Tool (..), Usage (..), inWords)
import Merkavah.Moment (Moment (..), shown)
import Merkavah.Word (word)
import Text.Read (readMaybe)

-- | An event of the kind, with these fields and this text.
newEvent :: Text -> [(Text, Text)] -> Text -> Event
newEvent kind fields body = Event{kind, header = Map.fromList fields, body = Kushim.Text body}

-- | The field of the event's header, if it has it.
known :: Text -> Entry -> Maybe Text
known field entry = Map.lookup field entry.event.header

-- | The event with this ref.
ofRef :: Ref -> Where
ofRef (Ref hash) = Where "ref = ?" [SQLText hash]

-- | The ref in the field of the event's header.
linked :: Text -> Entry -> Maybe Ref
linked field entry = known field entry >>= listToMaybe . refsIn

-- | The fields that say when something happened.
timed :: Moment -> [(Text, Text)]
timed (Moment time) = Haskcord.timed time

-- | When it happened, if the event says so.
timeOf :: Entry -> Maybe Moment
timeOf entry = Moment <$> Haskcord.timeOf entry.event.header

ofKinds :: [Text] -> Where
ofKinds kinds = Where (foldr (<>) ")" ("kind IN (" : intersperse ", " ["?" | _ <- kinds])) (map SQLText kinds)

-- | Whether it is for programs alone.
isHidden :: Entry -> Bool
isHidden entry = "." `Text.isPrefixOf` entry.event.kind

-- | What it says, with a picture as its name.
textOf :: Entry -> Text
textOf entry = Haskcord.inWords entry.event.text

-- | A request, written before it is sent, with the events that it shows: so many of those that the last one did, and these after them. It is appended right after the last event that it takes into account, so what it knows of is the branch up to its parent.
request :: Moment -> Text -> Effort -> [Ref] -> Int -> [Ref] -> Event
request at model effort tools keep new = newEvent ".request" ([("model", model), ("effort", Text.show effort), (".tools", Text.unwords (map written tools)), (".keep", Text.show keep)] <> timed at) (Text.unlines (map written new))

-- | The next request waits for this, from this moment until it is there.
heldBack :: Moment -> Text -> Event
heldBack at = newEvent ".held-back" (timed at)

-- | What the model finished in answer to a request: words, some of its thinking, or a call of a tool, whose body is its arguments. What an API has besides, nothing is made of.
output :: Ref -> Message -> Maybe Event
output ref = \case
    Assistant rich -> Just (newEvent "said" by (inWords rich))
    Thinking thought -> Just (newEvent "thought" (by <> [(".form", Text.show thought.form)] <> [(".signature", signature) | Just signature <- [thought.signature]]) thought.text)
    ToolCall Call{callID = CallID name, tool, arguments} -> Just (newEvent "call" (by <> [("tool", tool), (".id", name)]) (Lazy.toStrict (encodeToLazyText arguments)))
    _ -> Nothing
  where
    by = [(".request", written ref)]

outputKinds :: [Text]
outputKinds = ["said", "thought", "call"]

-- | What the model is thinking about in answer to a request, from this moment on. The thought itself has all of its titles.
thinking :: Ref -> Moment -> Text -> Event
thinking ref at = newEvent ".thinking" ((".request", written ref) : timed at)

callIn :: Entry -> Maybe Call
callIn entry
    | entry.event.kind == "call" = Just Call{callID = CallID (fromMaybe "" (known ".id" entry)), tool = fromMaybe "" (known "tool" entry), arguments = fromMaybe (Aeson.object []) (Aeson.decodeStrict (encodeUtf8 entry.event.text))}
    | otherwise = Nothing

-- | How the answer to a request ended.
data Ending
    = Stopped Stop
    | -- | The answer broke off after some of it had come, for this reason.
      BrokeOff Text
    | -- | The API won't answer this request, however often it is sent, for this reason.
      Rejected Text
    deriving (Eq, Show)

-- | The end of the answer to a request, after which nothing more comes of it.
answered :: Ref -> Moment -> Ending -> Maybe Usage -> Maybe Double -> Event
answered ref at ending usage cost = newEvent ".answered" ([(".request", written ref), ("ending", name)] <> foldMap usageIn usage <> [("cost", Text.show dollars) | Just dollars <- [cost]] <> timed at) why
  where
    (name, why) = case ending of
        Stopped how -> (Text.show how, "")
        BrokeOff reason -> ("BrokeOff", reason)
        Rejected reason -> ("Rejected", reason)

endingOf :: Entry -> Maybe Ending
endingOf entry = case known "ending" entry of
    Just "BrokeOff" -> Just (BrokeOff entry.event.text)
    Just "Rejected" -> Just (Rejected entry.event.text)
    other -> Stopped <$> (other >>= readMaybe . Text.unpack)

-- | The tokens as fields.
usageIn :: Usage -> [(Text, Text)]
usageIn usage = [("input", Text.show usage.input), ("cache-read", Text.show usage.cacheRead), ("cache-write", Text.show usage.cacheWrite), ("output", Text.show usage.output)]

usageOf :: Entry -> Maybe Usage
usageOf entry = Usage <$> number "input" <*> number "cache-read" <*> number "cache-write" <*> number "output"
  where
    number field = known field entry >>= readMaybe . Text.unpack

-- | A request got no answer this time. It is sent again.
failed :: Ref -> Moment -> Text -> Event
failed ref at = newEvent ".failed" ((".request", written ref) : timed at)

-- | A tool, as requests from then on declare it.
toolDeclared :: Tool -> Event
toolDeclared tool = newEvent ".tool" [("name", tool.name), (".schema", Lazy.toStrict (encodeToLazyText tool.schema))] tool.description

toolIn :: Entry -> Maybe Tool
toolIn entry = (\name schema -> Tool{name, description = entry.event.text, schema}) <$> known "name" entry <*> (known ".schema" entry >>= Aeson.decodeStrict . encodeUtf8)

-- | A part of the system prompt, by its name, with the text that it has from now on. A context that began with another is told how the two differ.
part :: Text -> Text -> Event
part name = newEvent "part" [("name", name)]

-- | What the program itself has to tell the model. It is the program's own voice, not the agent's, and is kept out of what 'Merkavah.Memory.search' looks through, as the prompts that ask for a memory are notes and each holds a whole memory. An agent that wants a record it can find again writes one of its own instead.
note :: Text -> Event
note = newEvent "note" []

-- | What the call came to, with more fields that the tool may have for itself. A late one is of a call that was 'running'.
result :: Ref -> Text -> Moment -> Bool -> Bool -> [(Text, Text)] -> Text -> Event
result ref name at late isFailed more = newEvent "result" ([(".call", written ref), (".id", name)] <> [("call", word ref) | late] <> [("failed", "yes") | isFailed] <> more <> timed at)

-- | The stub of a call that has no result as a request is made, right before that: its 'result' will be a late one. The text is what the model is told.
running :: Ref -> Text -> Moment -> Text -> Event
running ref name at = newEvent "running" ([(".call", written ref), (".id", name)] <> timed at)

-- | The call is to be stopped.
stop :: Ref -> Event
stop ref = newEvent ".stop" [(".call", written ref)] ""

-- | The event is one that the agent is to act on now: it starts a turn, or is part of the one going on.
woken :: Ref -> Event
woken ref = newEvent ".woken" [(".by", written ref)] ""

-- | What somebody said to the agent directly.
told :: Text -> Moment -> Text -> Event
told by at text = newEvent "told" (("by", by) : timed at) text

-- | What the agent needs to know from the people who look after it. It waits for them until the next 'told' by one.
asked :: Moment -> Text -> Event
asked at = newEvent ".asked" (timed at)

-- | A summary of a stretch of the branch, which stands in for it in later requests. It says when the stretch began and ended, if its events do.
data Folded = Folded {ref :: Ref, level :: Int, covers :: Covered, from, to :: Maybe Text, text :: Text}
    deriving (Eq, Show)

-- | A level-1 fold covers the events from one to another, both included, and has the estimated tokens of each stretch in them. A higher one covers folds of the level below.
data Covered = Events {first, last :: Ref, stretches :: NonEmpty Int} | Folds (NonEmpty Ref)
    deriving (Eq, Show)

-- | The fold, by what the model said on the fork where it was asked for it, if it did.
folded :: Moment -> Int -> Covered -> Maybe Text -> Maybe Text -> Maybe Ref -> Text -> Event
folded at level covers from to said = newEvent "folded" ([("from", time) | Just time <- [from]] <> [("to", time) | Just time <- [to]] <> [(".level", Text.show level), (".written", shown at)] <> [(".said", written ref) | Just ref <- [said]] <> covering)
  where
    covering = case covers of
        Events{first, last = end, stretches} -> [(".first", written first), (".last", written end), (".stretches", Text.unwords (map Text.show (toList stretches)))]
        Folds refs -> [(".folds", Text.unwords (map written (toList refs)))]

foldedIn :: Entry -> Maybe Folded
foldedIn entry
    | entry.event.kind /= "folded" = Nothing
    | otherwise = do
        level <- known ".level" entry >>= readMaybe . Text.unpack
        covers <- case known ".folds" entry of
            Just refs -> Folds <$> nonEmpty (refsIn refs)
            Nothing -> Events <$> linked ".first" entry <*> linked ".last" entry <*> (known ".stretches" entry >>= nonEmpty . mapMaybe (readMaybe . Text.unpack) . Text.words)
        Just Folded{ref = entry.ref, level, covers, from = known "from" entry, to = known "to" entry, text = entry.event.text}

-- | On the original's branch: another branch began at its event.
forked :: Text -> Ref -> Event
forked branch from = newEvent ".forked" [("branch", branch), (".from", written from)] ""

-- | On the fork's branch, its first event: everything before it is the original's.
began :: Text -> Text -> Moment -> Event
began branch original at = newEvent ".began" ([("branch", branch), ("original", original)] <> timed at) ""

-- | On the branch of a fork: it is done, and nothing runs on it any more.
ended :: Moment -> Event
ended at = newEvent ".ended" (timed at) ""

-- | The agent's process ended by itself, with this exit code, which is told to a person in these words.
died :: Moment -> Int -> Text -> Event
died at exit = newEvent ".died" (("exit", Text.show exit) : timed at)
