-- | The transcript that the Antigravity CLI keeps of a conversation, in the conversation's directory under @brain/@ in its home: a JSON line for each step, written when the step is done.
--
-- A model step that calls several tools is in it whole before the CLI runs the first call, while the CLI tells the client of its calls one at a time ("Relayer.Antigravity.Acp"), each after the previous call has returned. Reading the step is how relayer knows the calls that follow the one that has started.
--
-- Meant to be imported qualified, as @Transcript@.
module Relayer.Antigravity.Transcript (
    Call (..),
    Step (..),
    brainDirectory,
    steps,
) where

import Control.Exception qualified as Exception
import Data.Aeson ((.:))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import System.FilePath ((</>))

-- | A call of a tool as the model made it, with the CLI's name for the tool and its arguments.
data Call = Call {name :: Text, arguments :: Aeson.Value}
    deriving (Eq, Show)

-- | A step of the model's that calls tools, by its number in the conversation.
data Step = Step {index :: Int, calls :: [Call]}
    deriving (Eq, Show)

-- | Where the CLI keeps what it writes about the conversation with that id, given its home.
brainDirectory :: FilePath -> Text -> FilePath
brainDirectory home conversationID = home </> ".gemini" </> "antigravity-cli" </> "brain" </> Text.unpack conversationID

-- | The steps of the conversation in which the model called tools, oldest first, given the CLI's home. A transcript that isn't there yet has none.
steps :: FilePath -> Text -> IO [Step]
steps home conversationID = do
    contents <- Exception.try @IOError (ByteString.readFile (brainDirectory home conversationID </> ".system_generated" </> "logs" </> "transcript.jsonl"))
    pure case contents of
        Left _ -> []
        Right bytes -> Maybe.mapMaybe plan (filter (ByteString.isInfixOf "PLANNER_RESPONSE") (ByteString.Char8.lines bytes))
  where
    plan line = Aeson.decodeStrict line >>= Aeson.Types.parseMaybe step
    step = Aeson.withObject "step" \object -> do
        kind <- object .: "type"
        called <- object .: "tool_calls"
        index <- object .: "step_index"
        if kind == ("PLANNER_RESPONSE" :: Text) && not (null called) then Step index <$> traverse call called else fail "not a call"
    call = Aeson.withObject "call" \object -> Call <$> object .: "name" <*> (arguments <$> object .: "args")
    arguments :: Aeson.KeyMap.KeyMap Text -> Aeson.Value
    arguments = Aeson.Object . fmap \encoded -> Maybe.fromMaybe (Aeson.String encoded) (Aeson.decodeStrict (Text.Encoding.encodeUtf8 encoded))
