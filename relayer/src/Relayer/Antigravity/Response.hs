-- | The events of a Messages response made of what the CLI says during a turn. A thought is a @thinking@ block, the model's words a @text@ block and a call of one of the request's tools a @tool_use@ block, which ends the response, as the CLI waits for its result.
--
-- The CLI streams no events of the API's, and the tokens of the model's request are known once it was answered: the first event's @usage@ is empty, and the last has it, or is empty too if the CLI doesn't say.
--
-- The CLI says its own failure of a turn as the agent's words (@agent executor error@) and then ends the turn as it ends any: a block by the safety filters and a cut at the output token limit end the response with the API's stop reasons @refusal@ and @max_tokens@, whatever else the model said stays, and any other failure is the API's, with its HTTP status if the CLI gives one (@Error 429@ with an API key, @RESOURCE_EXHAUSTED (code 429)@ with a Google login).
--
-- Meant to be imported qualified, as @Response@.
module Relayer.Antigravity.Response (
    Response,
    begin,
    heard,
    answered,
    finished,
    summed,
) where

import Control.Applicative ((<|>))
import Control.Monad qualified as Monad
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Char qualified as Char
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Relayer.Antigravity.Acp qualified as Acp
import Relayer.Antigravity.Conversation qualified as Conversation
import Relayer.Antigravity.Transcript qualified as Transcript
import Relayer.Messages.Event qualified as Event
import Relayer.Session qualified as Session

data Open = Thinking | Words
    deriving (Eq)

-- | A response so far: the events that have been made, added up, the kind of block that is open, how many blocks there have been, and the stop reason that the CLI's failure gave the turn, if it did.
data Response = Response {summed :: Event.Reply, open :: Maybe Open, blocks :: Int, ended :: Maybe Text}

-- | Whether the response has ended.
finished :: Response -> Bool
finished response = Event.stopped response.summed

-- | What the response's events add up to.
summed :: Response -> Event.Reply
summed response = response.summed

type Made = (Response, [Event.Event])

emit :: [Event.Event] -> Response -> Made
emit events response = (response{summed = List.foldl' (flip Event.accumulate) response.summed events}, events)

-- | A response of the model, with the id the message has, and its first event.
begin :: Text -> Text -> Made
begin model identifier =
    emit [Event.messageStart model identifier] Response{summed = Event.emptyReply, open = Nothing, blocks = 0, ended = Nothing}

then' :: Made -> (Response -> Made) -> Made
then' (response, before) next = let (later, after) = next response in (later, before <> after)

closeBlock :: Response -> Made
closeBlock response = case response.open of
    Nothing -> (response, [])
    Just _ -> emit [Event.blockStop (response.blocks - 1)] response{open = Nothing}

startBlock :: Open -> Aeson.Value -> Response -> Made
startBlock kind block response = emit [Event.blockStart response.blocks block] response{open = Just kind, blocks = response.blocks + 1}

delta :: Aeson.Value -> Response -> Made
delta body response = emit [Event.blockDelta (response.blocks - 1) body] response

say :: Open -> Aeson.Value -> Aeson.Value -> Response -> Made
say kind block body response
    | response.open == Just kind = delta body response
    | otherwise = closeBlock response `then'` startBlock kind block `then'` delta body

typed :: Text -> [(Aeson.Key, Aeson.Value)] -> Aeson.Value
typed kind fields = Aeson.object (("type" .= kind) : fields)

stop :: Text -> Maybe Conversation.Tokens -> Response -> Made
stop reason used response =
    closeBlock response
        `then'` emit (Event.messageEnd reason (Aeson.object (foldMap (\tokens -> ["input_tokens" .= tokens.input, "cache_read_input_tokens" .= tokens.cacheRead, "cache_creation_input_tokens" .= (0 :: Int), "output_tokens" .= tokens.output]) used)))

-- | The response after something the CLI said, and the events it makes, given what the model's last request used, if that is known. A tool of the CLI's own that the agent has, or a call that the CLI failed itself (arguments that don't fit the schema), says nothing to the client; any other tool fails the turn.
--
-- The call that starts a model step ends the response, with the calls that the step makes after it (@following@, in order) as @tool_use@ blocks of the same response, each with an id made of the first call's and its place: the CLI runs them one at a time, each once the one before has its result, and the client gets them all at once.
heard :: Maybe Conversation.Tokens -> [Transcript.Call] -> Acp.Update -> Response -> Either Session.Failure Made
heard used following update response = case update of
    Acp.ExecutorError said -> (\reason -> (response{ended = Just reason}, [])) <$> executorError said
    Acp.MessageChunk text | not (Text.null text) -> Right (say Words (typed "text" ["text" .= ("" :: Text)]) (typed "text_delta" ["text" .= text]) response)
    Acp.ThoughtChunk text | not (Text.null text) -> Right (say Thinking (typed "thinking" ["thinking" .= ("" :: Text), "signature" .= ("" :: Text)]) (typed "thinking_delta" ["thinking" .= text]) response)
    Acp.ToolStarted{callID, name, arguments, status}
        | not (Acp.ownTool name) -> Left (Session.Broken ("agy called a tool that the session doesn't have: " <> name))
        | Just tool <- Acp.unqualifiedName name, status /= "failed" -> Right (calls (("toolu_" <> callID, tool, arguments) : [("toolu_" <> callID <> "_" <> Text.pack (show place), later, input) | (place, Transcript.Call{name = qualified, arguments = input}) <- zip [1 :: Int ..] following, Just later <- [Acp.unqualifiedName qualified]]))
    _ -> Right (response, [])
  where
    calls uses =
        List.foldl' (\made use -> made `then'` called use) (closeBlock response) uses
            `then'` stop "tool_use" used
    called (identifier, tool, input) later =
        startBlock Words (typed "tool_use" ["id" .= identifier, "name" .= tool, "input" .= Aeson.object []]) later
            `then'` delta (typed "input_json_delta" ["partial_json" .= jsonText input])
            `then'` closeBlock

executorError :: Text -> Either Session.Failure Text
executorError said
    | "blocked by content safety filters" `Text.isInfixOf` said = Right "refusal"
    | "exceeded the output token limit" `Text.isInfixOf` said = Right "max_tokens"
    | Just (status, message) <- numbered "Error " ", Message: " reason <|> numbered " (code " "): " (snd (Text.breakOn " (code " reason)) =
        Left Session.Rejected{status, kind = Session.kindOfStatus status, message = fst (Text.breakOn ", Status: " message)}
    | otherwise = Left (Session.Broken reason)
  where
    reason = Text.strip (Maybe.fromMaybe said (Text.stripPrefix "generating and executing: " said))
    numbered before after text = do
        (digits, rest) <- Text.span Char.isDigit <$> Text.stripPrefix before text
        Monad.guard (not (Text.null digits))
        (read (Text.unpack digits),) <$> Text.stripPrefix after rest

jsonText :: Aeson.Value -> Text
jsonText = Text.Encoding.decodeUtf8 . ByteString.Lazy.toStrict . Aeson.encode

-- | The response once the prompt is answered, which is the end of the turn. The model stopped for the reason that the API calls the same, or the CLI's failure of the turn gave it one, or the turn fails.
answered :: Maybe Conversation.Tokens -> Text -> Response -> Either Session.Failure Made
answered used stopReason response = case Maybe.fromMaybe stopReason response.ended of
    "end_turn" -> Right (ending "end_turn")
    "max_tokens" -> Right (ending "max_tokens")
    "refusal" -> Right (ending "refusal")
    other -> Left (Session.Broken ("agy ended the turn with " <> other))
  where
    ending reason = stop reason used response
