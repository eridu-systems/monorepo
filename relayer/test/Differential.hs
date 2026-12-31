-- | The test that discarding a session changes nothing but speed. A conversation is run through relayer against a stand-in for the model's API once as it goes, and once for each point where every session is discarded, and the model's API must have been sent the same requests, byte for byte, but for the fields that a run's own identity changes.
-- Known differences, which the tests leave out:
--
-- - agy, a seeded session: the call ids are the client's and the calls carry the CLI's skip-validation thought signature,
--   where the session that made the history sends its own ids and the model's signatures.
-- - agy, a discard while calls wait for results: the seeded session is sent "Continue from where you left off." as a user
--   message.
-- - agy, an image wider than about 2000 pixels in a user message: the CLI scales it in a prompt and not in a step file.
-- - A tool call's input: the model's key order is in the CLI's memory, and relayer's parsed JSON has sorted keys.
module Differential (
    Step (..),
    Answer (..),
    Observation (..),
    play,
    discardingChangesNothing,
) where

import Control.Concurrent.Async qualified as Async
import Control.Monad qualified as Monad
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Foldable qualified as Foldable
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Fixture (Fixture (..), ask, saidBack, toolUses, user, (!))
import Test.Tasty.HUnit qualified as HUnit

-- | What the client does next: says something (a string, or content blocks), or answers the tool calls of the last response, in their order.
data Step = Say Text | Send [Aeson.Value] | Results [Answer]

-- | What a tool call is answered with: content (a string or blocks), or an error's content.
data Answer = Answer Aeson.Value | Failure Aeson.Value

-- | What a run of the conversation left: the bodies of the requests the model's API was sent, as they were sent, and how many processes the CLI was started as.
data Observation = Observation {requests :: [ByteString.ByteString], launches :: Int}

-- | Runs the steps as one conversation, each request carrying the history so far, and evicts every session after the step with that number.
play :: Fixture -> ([Aeson.Value] -> Aeson.Value) -> [Step] -> Maybe Int -> IO ()
play fixture request steps evictAfter = go [] (zip [1 :: Int ..] steps) Aeson.Null
  where
    go _ [] _ = pure ()
    go history ((number, step) : following) previous = do
        let asked = history <> [message]
            message = case step of
                Say text -> user text
                Send blocks -> Aeson.object ["role" .= ("user" :: Text), "content" .= blocks]
                Results answers -> Aeson.object ["role" .= ("user" :: Text), "content" .= zipWith result (toolUses previous) answers]
        (status, response) <- ask fixture (request asked)
        HUnit.assertEqual ("the status of step " <> show number <> ": " <> show response) 200 status
        Monad.when (evictAfter == Just number) fixture.evict
        go (asked <> [saidBack response]) following response
    result use = \case
        Answer content -> Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= (use ! "id"), "content" .= content]
        Failure why -> Aeson.object ["type" .= ("tool_result" :: Text), "tool_use_id" .= (use ! "id"), "content" .= why, "is_error" .= True]

-- | Asserts that discarding every session after each of the steps given changes nothing the model's API is sent. @observe@ runs the conversation with a fresh relayer and stand-in, evicting after the step it is given if any, and reports what the stand-in saw. A discarded run has started the CLI once more than the run that wasn't (the request after the discard is seeded, and the processes that follow resume it), which shows that the discard happened. @ignored@ names the string fields that a run's own identity changes (a session's id): their values are blanked before the comparison.
discardingChangesNothing :: [Text] -> Int -> [Int] -> (Maybe Int -> IO Observation) -> IO ()
discardingChangesNothing ignored count points observe = do
    baseline <- observe Nothing
    HUnit.assertEqual "the requests that a conversation makes" count (length baseline.requests)
    reports <- Async.forConcurrently points \number -> do
        discarded <- observe (Just number)
        let launched = ["the CLI was started " <> Text.pack (show discarded.launches) <> " times, not " <> Text.pack (show (baseline.launches + 1)) | discarded.launches /= baseline.launches + 1]
            counted = ["the model was sent " <> Text.pack (show (length discarded.requests)) <> " requests, not " <> Text.pack (show (length baseline.requests)) | length discarded.requests /= length baseline.requests]
            differing = concat (zipWith3 (\request before after -> ["request " <> Text.pack (show request) <> ": " <> line | line <- compared (blanked before) (blanked after)]) [1 :: Int ..] baseline.requests discarded.requests)
            problems = launched <> counted <> differing
        pure [Text.unlines (("after step " <> Text.pack (show number) <> ":") : map ("    " <>) problems) | not (null problems)]
    HUnit.assertBool ("discarding the sessions changed what the model is sent:\n" <> Text.unpack (Text.concat (concat reports))) (null (concat reports))
  where
    blanked bytes = foldr (\key -> blankString ("\"" <> key <> "\":\"") afterString . blankString ("\\\"" <> key <> "\\\":\\\"") (snd . ByteString.breakSubstring "\\\"")) bytes ignored
    afterString text = case ByteString.Char8.uncons text of
        Just ('\\', escaped) -> afterString (ByteString.drop 1 escaped)
        Just ('"', _) -> text
        Just (_, following) -> afterString following
        Nothing -> text

blankString :: Text -> (ByteString.ByteString -> ByteString.ByteString) -> ByteString.ByteString -> ByteString.ByteString
blankString marker' skipValue bytes = case ByteString.breakSubstring marker bytes of
    (before, rest)
        | ByteString.null rest -> before
        | otherwise -> before <> marker <> "<ignored>" <> blankString marker' skipValue (skipValue (ByteString.drop (ByteString.length marker) rest))
  where
    marker = Text.Encoding.encodeUtf8 marker'

compared :: ByteString.ByteString -> ByteString.ByteString -> [Text]
compared before after
    | before == after = []
    | otherwise = case (Aeson.decodeStrict before, Aeson.decodeStrict after) of
        (Just left, Just right) | not (null found) -> found
          where
            found = differences "" left right
        _ -> [Text.pack (show position) <> "th token (" <> Text.take 100 (Text.concat (take 6 (drop (position - 5) tokensBefore))) <> "): " <> left <> " against " <> right | (position, left, right) <- zip3 [0 :: Int ..] tokensBefore tokensAfter, left /= right] <> ["the bytes differ in length: " <> Text.pack (show (length tokensBefore)) <> " tokens against " <> Text.pack (show (length tokensAfter)) | length tokensBefore /= length tokensAfter]
  where
    tokensBefore = tokens before
    tokensAfter = tokens after

tokens :: ByteString.ByteString -> [Text]
tokens bytes = case ByteString.Char8.uncons bytes of
    Nothing -> []
    Just (character, rest)
        | character == '"' -> let (string, following) = stringEnd rest in decode ("\"" <> string) : tokens following
        | character `elem` ("{}[],:" :: String) -> Text.singleton character : tokens rest
        | otherwise -> let (word, following) = ByteString.Char8.span (`notElem` ("{}[],:\"" :: String)) bytes in decode word : tokens following
  where
    decode = Text.Encoding.decodeUtf8With (\_ _ -> Just '?')
    stringEnd text = case ByteString.Char8.uncons text of
        Just ('\\', escaped) -> let (more, following) = stringEnd (ByteString.drop 1 escaped) in (ByteString.take 2 text <> more, following)
        Just ('"', following) -> ("\"", following)
        Just (other, following) -> let (more, afterwards) = stringEnd following in (ByteString.Char8.cons other more, afterwards)
        Nothing -> ("", text)

differences :: Text -> Aeson.Value -> Aeson.Value -> [Text]
differences path before after = case (before, after) of
    (Aeson.Object left, Aeson.Object right) -> concat [differences (path <> "." <> Aeson.Key.toText key) (member key left) (member key right) | key <- Aeson.KeyMap.keys (left <> right)]
    (Aeson.Array left, Aeson.Array right) -> concat (zipWith3 (\index -> differences (path <> "[" <> Text.pack (show index) <> "]")) [0 :: Int ..] (Foldable.toList left) (Foldable.toList right)) <> [path <> ": " <> Text.pack (show (length left)) <> " elements against " <> Text.pack (show (length right)) | length left /= length right]
    _ | before == after -> []
    _ -> [path <> ": " <> Text.take 200 (render before) <> " against " <> Text.take 200 (render after)]
  where
    member key = Maybe.fromMaybe Aeson.Null . Aeson.KeyMap.lookup key
    render = Text.Encoding.decodeUtf8 . ByteString.Lazy.toStrict . Aeson.encode
