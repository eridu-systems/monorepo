-- | The events of a Messages response made of the chunks of a Chat Completions one, as they come: reasoning is a @thinking@ block without a signature, the content a @text@ block and each tool call a @tool_use@ block.
--
-- The message starts with the first that the model says, so that a failure before it is still an answer of its own status.
--
-- Meant to be imported qualified, as @Response@.
module Relayer.OpenAI.ChatCompletions.Response (
    begin,
) where

import Control.Applicative ((<|>))
import Data.Aeson ((.!=), (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.Bifunctor qualified as Bifunctor
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Relayer.Messages.Event qualified as Event
import Relayer.OpenAI.API (typed)
import Relayer.OpenAI.API qualified as API
import Relayer.Session qualified as Session

data Kind = Thinking | Speech
    deriving (Eq)

-- | An answer so far. The next block has the index @next@, @spoken@ is the block of text or thinking that is open, and @calls@ has the id and the block of each call by its index in the API's list; the calls' blocks stay open to the end, as the API may go on with any of them.
data Answer = Answer
    { summed :: Event.Reply
    , model :: Text
    , identifier :: Text
    , started :: Bool
    , next :: Int
    , spoken :: Maybe (Kind, Int)
    , calls :: Map.Map Int (Text, Int)
    , open :: [Int]
    , finish :: Maybe Text
    , usage :: Aeson.Value
    }

-- | An answer of the model that has said nothing yet.
begin :: Text -> API.Stream
begin model = streamOf Answer{summed = Event.emptyReply, model, identifier = "", started = False, next = 0, spoken = Nothing, calls = mempty, open = [], finish = Nothing, usage = Aeson.object []}

streamOf :: Answer -> API.Stream
streamOf answer =
    API.Stream
        { summed = answer.summed
        , heard = fmap (Bifunctor.first streamOf) . hear answer
        , ended = Bifunctor.first streamOf <$> end answer
        }

type Step = Answer -> (Answer, [Event.Event])

steps :: [Step] -> Step
steps taken answer = concat <$> List.mapAccumL (\before step -> step before) answer taken

emit :: [Event.Event] -> Step
emit events answer = (answer{summed = List.foldl' (flip Event.accumulate) answer.summed events}, events)

-- | The answer after a chunk, and the events it makes. A chunk that isn't as the API documents it says nothing.
hear :: Answer -> Aeson.Value -> Either Session.Failure (Answer, [Event.Event])
hear answer chunk = Maybe.fromMaybe (Right (answer, [])) (Aeson.Types.parseMaybe (Aeson.withObject "chunk" \fields -> (Left . API.failureOf <$> fields .: "error") <|> (Right . ($ answer) <$> chunked fields)) chunk)

chunked :: Aeson.Object -> Aeson.Types.Parser Step
chunked fields = do
    identifier <- fields .:? "id" .!= ""
    usage <- fields .:? "usage" >>= maybe (pure Nothing) (fmap Just . API.usageOf)
    said <- fields .:? "choices" .!= [] >>= traverse choice . Maybe.listToMaybe
    pure \answer -> maybe (,[]) id said answer{identifier, usage = Maybe.fromMaybe answer.usage usage}

choice :: Aeson.Object -> Aeson.Types.Parser Step
choice fields = do
    delta <- fields .:? "delta" .!= mempty
    thought <- (delta .: "reasoning_content" <|> delta .: "reasoning") <|> pure ""
    text <- delta .:? "content" .!= ""
    refused <- delta .:? "refusal" .!= ""
    calls <- delta .:? "tool_calls" .!= [] >>= traverse call . zip [0 ..]
    finish <- fields .:? "finish_reason"
    pure (steps ([say Thinking thought, say Speech text, say Speech refused] <> calls <> [\answer -> (answer{finish = finish <|> answer.finish}, [])]))

say :: Kind -> Text -> Step
say kind text answer
    | Text.null text = (answer, [])
    | Just (open, index) <- answer.spoken, open == kind = emit [Event.blockDelta index delta] answer
    | otherwise = steps [quiet, opening block (\index opened -> opened{spoken = Just (kind, index)}), say kind text] answer
  where
    (block, delta) = case kind of
        Thinking -> (typed "thinking" ["thinking" .= ("" :: Text), "signature" .= ("" :: Text)], typed "thinking_delta" ["thinking" .= text])
        Speech -> (typed "text" ["text" .= ("" :: Text)], typed "text_delta" ["text" .= text])

-- | Ends the text or the thinking that is open.
quiet :: Step
quiet answer = case answer.spoken of
    Nothing -> (answer, [])
    Just (_, index) -> emit [Event.blockStop index] answer{spoken = Nothing}

opening :: Aeson.Value -> (Int -> Answer -> Answer) -> Step
opening block noted answer = emit ([Event.messageStart answer.model answer.identifier | not answer.started] <> [Event.blockStart answer.next block]) (noted answer.next answer{started = True, next = answer.next + 1})

-- | A part of a call, which is the first of a new one if it has an id that isn't that of the call before it at its index: Gemini's all have the index 0.
call :: (Int, Aeson.Object) -> Aeson.Types.Parser Step
call (position, fields) = do
    place <- fields .:? "index" .!= position
    callID <- fields .:? "id" .!= ""
    function <- fields .:? "function" .!= mempty
    name <- function .:? "name" .!= ""
    arguments <- function .:? "arguments" .!= ""
    pure \answer ->
        let more index = if Text.null arguments then (,[]) else emit [Event.blockDelta index (typed "input_json_delta" ["partial_json" .= (arguments :: Text)])]
            named = if Text.null callID then "call_" <> Text.pack (show answer.next) else callID
            new = steps [quiet, opening (typed "tool_use" ["id" .= named, "name" .= (name :: Text), "input" .= Aeson.object []]) (\index opened -> opened{calls = Map.insert place (named, index) opened.calls, open = opened.open <> [index]}), more answer.next]
         in case Map.lookup place answer.calls of
                Just (known, index) | Text.null callID || callID == known -> more index answer
                _ -> new answer

-- | The answer once there are no more chunks: whole if the model said why it stopped.
end :: Answer -> Either Session.Failure (Answer, [Event.Event])
end answer = case answer.finish of
    Nothing -> Left (Session.Broken "the answer stopped before its end")
    Just finish -> Right (steps [quiet, \quieted -> emit ([Event.messageStart quieted.model quieted.identifier | not quieted.started] <> map Event.blockStop quieted.open <> Event.messageEnd (reason finish) quieted.usage) quieted] answer)
  where
    reason = \case
        "length" -> "max_tokens"
        "content_filter" -> "refusal"
        _ -> if null answer.open then "end_turn" else "tool_use"
