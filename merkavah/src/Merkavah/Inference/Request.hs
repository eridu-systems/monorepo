-- | What a call of a model is asked: where, which model, how hard it thinks, and the conversation.
--
-- Meant to be imported qualified, as @Request@.
module Merkavah.Inference.Request (
    Request (..),
    Endpoint (..),
    Kind (..),
    Key (..),
    Effort (..),
    Thoughts (..),
    Tool (..),
    wait,
) where

import Codec.Serialise (Serialise)
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import GHC.Generics (Generic)
import Merkavah.AsJSON (AsJSON (..))
import Merkavah.Inference.Message (Message)

-- | How hard a model thinks. 'None' asks for no thinking where the API lets a model go without.
data Effort = None | Low | Medium | High | XHigh | Max
    deriving (Eq, Ord, Show, Read, Enum, Bounded, Generic, Aeson.ToJSON, Aeson.FromJSON, Serialise)

-- | What one reads of a model's thinking, by the Messages API: a summary once it is done, or titles while it goes on, a line each, which are a beta of Anthropic's and relayer's that other endpoints may refuse.
data Thoughts = Summaries | Titles
    deriving (Eq, Show, Generic, Serialise)

-- | The protocol an endpoint speaks.
data Kind = Messages | ChatCompletions
    deriving (Eq, Show, Enum, Bounded, Generic, Serialise)

-- | The API's key, which is read from the file at each request, so that a printed request never holds it.
data Key = NoKey | KeyFile FilePath
    deriving (Eq, Show, Generic, Serialise)

-- | An API: the URL its paths (@/messages@, @/chat/completions@) follow, the key, and the protocol.
data Endpoint = Endpoint {url :: Text, key :: Key, kind :: Kind}
    deriving (Eq, Show, Generic, Serialise)

-- | A tool the model may call, with the JSON Schema of its input.
data Tool = Tool {name :: Text, description :: Text, schema :: Aeson.Value}
    deriving (Eq, Show, Generic, Aeson.ToJSON, Aeson.FromJSON)
    deriving (Serialise) via AsJSON Tool

-- | The Messages API's own tool. In a request that declares it a late result is its call's own, and in any other it is told to the model as a message. The API wants it declared from a conversation's first request on. A model that calls it has ended its turn.
wait :: Tool
wait = Tool{name = "wait", description = "", schema = Aeson.object []}

-- | A call of a model.
data Request = Request
    { endpoint :: Endpoint
    , model :: Text
    , effort :: Effort
    , thoughts :: Thoughts
    , messages :: [Message]
    , tools :: [Tool]
    -- ^ Declared whether or not the conversation calls them: the Messages API refuses a call of an undeclared tool.
    , session :: Maybe Text
    -- ^ The same in each request of a conversation, for the APIs that route by it to keep its prompt cache warm.
    , maxOutput :: Maybe Int
    -- ^ The most tokens of the reply. Nothing is 32000 for the Messages API, which requires a number, and no limit sent to a Chat Completions API.
    }
    deriving (Eq, Show, Generic, Serialise)
