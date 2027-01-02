-- | What both protocols share in laying a conversation out. That is the messages as the turns of the two sides, each tool call answered in the turn after its own, the system prompt apart from the harness's later notes, and the harness's tags escaped in text that came from outside.
--
-- Meant to be imported qualified, as @Render@.
module Merkavah.Inference.Render (
    Malformed (..),
    Rendering (..),
    Turn (..),
    Output (..),
    Given (..),
    Said (..),
    render,
    reminded,
    thoughtFormOf,
    takesFiles,
) where

import Control.Applicative ((<|>))
import Control.Monad qualified as Monad
import Data.Bifunctor (first)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Inference.Message
import Merkavah.Inference.Request (Request (..), wait)

-- | Why a conversation can't be laid out, and so isn't sent: nothing is made up to mend it.
data Malformed
    = NoUserMessage
    | EndsWithModel
    | CallWithoutResult CallID
    | ResultWithoutCall CallID
    | RepeatedCallID CallID
    deriving (Eq, Show)

-- | What the model wrote in its turn.
data Output = Spoke Rich | Reasoned Thought | Called Call
    deriving (Eq, Show)

-- | What the user side said in its turn: a user's words, or the harness's note.
data Said = Told Rich | Reminded Rich
    deriving (Eq, Show)

-- | What a call is answered with: its result, or that it runs on.
data Given = Ended Result | Running CallID Rich
    deriving (Eq, Show)

-- | A turn: the model's, or the user side's, which opens with the results of the calls of the turn before it, in the order of the calls, and the late ones of earlier calls.
data Turn = ModelTurn [Output] | UserTurn [Given] [Said]
    deriving (Eq, Show)

-- | The system prompt, one text for each 'System' that opens the conversation, up to one with a picture, and the turns that follow, which end with the user side's.
data Rendering = Rendering {system :: [Rich], turns :: [Turn]}
    deriving (Eq, Show)

-- | The request's conversation as turns. A result ends the turn of its call and goes after it, wherever the conversation has it after that call; the user side's messages that follow a model turn join the turn that carries its results. Text of the user, the model and the tools has the harness's tag escaped; the harness's own ('System') is as it is.
--
-- A late result is told as a user's words, unless the request declares 'wait' and the conversation has its call. One that no model turn parts from what was said while its call ran takes the place of that.
--
-- A model turn of nothing but thoughts is left out, as Anthropic's API does it, which then takes the user's turns around it for one.
render :: Request -> Either Malformed Rendering
render Request{messages, tools} = do
    Monad.when (null rest) (Left NoUserMessage)
    mapM_ (Left . RepeatedCallID) (repeated [call.callID | Writing (Called call) <- sides] <|> repeated (map callOf given))
    (turns, unanswered) <- turnsOf (Map.fromList [(callOf one, one) | one <- given]) sides
    mapM_ (Left . ResultWithoutCall) (Map.keys unanswered)
    case reverse turns of
        ModelTurn{} : _ -> Left EndsWithModel
        _ -> Right Rendering{system = [text | System text <- leading], turns = withoutMereThoughts turns}
  where
    (leading, rest) = span isSystem messages
    -- no system prompt takes a picture
    isSystem = \case System rich -> null [() | File{} <- rich]; _ -> False
    (given, sides) = foldr side ([], []) rest
    native = wait `elem` tools
    called = Set.fromList [call.callID | ToolCall call <- rest]
    side message (answered, sides') = case message of
        ToolResult result -> (Ended (escapedResult result) : answered, Answering result.callID : sides')
        ToolRunning callID text
            | native -> (Running callID (escapedRich text) : answered, Answering callID : sides')
            | otherwise -> (Ended Result{callID, failed = False, output = escapedRich text} : answered, Answering callID : sides')
        LateResult result
            | native, result.callID `Set.member` called -> (answered, Late (escapedResult result) : sides')
            | otherwise -> (answered, Saying (Told (escapedRich result.output)) : sides')
        Assistant text -> (answered, Writing (Spoke (escapedRich text)) : sides')
        Thinking thought -> (answered, Writing (Reasoned thought) : sides')
        ToolCall call -> (answered, Writing (Called call) : sides')
        User text -> (answered, Saying (Told (escapedRich text)) : sides')
        System text -> (answered, Saying (Reminded text) : sides')
    repeated ids = Maybe.listToMaybe [callID | (callID, later) <- zip ids (drop 1 (List.tails ids)), callID `elem` later]

withoutMereThoughts :: [Turn] -> [Turn]
withoutMereThoughts = \case
    UserTurn given said : ModelTurn written : UserTurn given' said' : later
        | all isThought written -> withoutMereThoughts (UserTurn (given `replacedBy` given') (said <> said') : later)
    ModelTurn written : later | all isThought written -> withoutMereThoughts later
    turn : later -> turn : withoutMereThoughts later
    [] -> []
  where
    isThought = \case Reasoned _ -> True; _ -> False

-- | The results, where a later one of the same call takes the place of the earlier.
replacedBy :: [Given] -> [Given] -> [Given]
replacedBy given later = [Maybe.fromMaybe one (List.find ((== callOf one) . callOf) later) | one <- given] <> filter ((`notElem` map callOf given) . callOf) later

callOf :: Given -> CallID
callOf = \case
    Ended result -> result.callID
    Running callID _ -> callID

data Side = Writing Output | Saying Said | Answering CallID | Late Result

turnsOf :: Map.Map CallID Given -> [Side] -> Either Malformed ([Turn], Map.Map CallID Given)
turnsOf pending = \case
    [] -> Right ([], pending)
    sides@(Writing{} : _) -> do
        let (written, afterWritten) = spanWriting [] sides
            (following, afterSaid) = break isWriting afterWritten
            said = [words' | Saying words' <- following]
            late = [Ended result | Late result <- following]
            called = [call.callID | Called call <- written]
        answers <- traverse (\callID -> maybe (Left (CallWithoutResult callID)) Right (Map.lookup callID pending)) called
        (turns, unanswered) <- turnsOf (foldr Map.delete pending called) afterSaid
        let results = answers `replacedBy` late
        pure (ModelTurn written : [UserTurn results said | not (null results && null said)] <> turns, unanswered)
    sides -> do
        let (following, afterSaid) = break isWriting sides
            said = [words' | Saying words' <- following]
        (turns, unanswered) <- turnsOf pending afterSaid
        pure ([UserTurn [] said | not (null said)] <> turns, unanswered)
  where
    -- given the calls in the turn so far
    spanWriting called = \case
        Writing output : later -> first (output :) (spanWriting ([call.callID | Called call <- [output]] <> called) later)
        Answering callID : later | callID `notElem` called -> spanWriting called later
        later -> ([], later)
    isWriting = \case Writing{} -> True; _ -> False

escapedResult :: Result -> Result
escapedResult result = result{output = escapedRich result.output}

escapedRich :: Rich -> Rich
escapedRich = fmap \case
    Text text -> Text (escaped text)
    file -> file

escaped :: Text -> Text
escaped = Text.replace "</system-reminder" "&lt;/system-reminder" . Text.replace "<system-reminder" "&lt;system-reminder"

-- | The harness's note as a tagged block of the user's turn, for a protocol or a model that has no system text in the middle of a conversation.
reminded :: Text -> Text
reminded text = Text.intercalate "\n" ["<system-reminder>", text, "</system-reminder>"]

-- | Whether the model, by its name, takes files that aren't pictures, such as sound.
takesFiles :: Text -> Bool
takesFiles model = "gemini" `Text.isInfixOf` Text.toLower model || model == "gpt-6.3-astra"

-- | The form of the thinking that an API gives for the model, by its name: Claude 3.7 gives its own, the later Claude models, Gemini and OpenAI's give a summary, and any other gives its own.
thoughtFormOf :: Text -> ThoughtForm
thoughtFormOf model
    | any (`Text.isInfixOf` name) ["claude-3-7", "claude-3.7"] = Full
    | any (`Text.isInfixOf` name) ["claude", "gemini", "openai", "gpt"] = Summarised
    | otherwise = Full
  where
    name = Text.toLower model
