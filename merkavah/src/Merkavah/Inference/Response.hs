-- | What a call of a model gave, and how it can fail.
--
-- Meant to be imported qualified, as @Response@.
module Merkavah.Inference.Response (
    Response (..),
    Usage (..),
    Stop (..),
    InferenceFailed (..),
    askedToWait,
) where

import Codec.Serialise (Serialise)
import Control.Exception qualified as Exception
import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import GHC.Generics (Generic)
import Merkavah.Inference.Message (Message)
import Merkavah.Inference.Render (Malformed)

-- | The tokens of a request. The input is what was neither read from the cache nor written to it.
data Usage = Usage {input :: Int, cacheRead :: Int, cacheWrite :: Int, output :: Int}
    deriving (Eq, Show, Generic, ToJSON, FromJSON, Serialise)

instance Semigroup Usage where
    first <> second = Usage{input = first.input + second.input, cacheRead = first.cacheRead + second.cacheRead, cacheWrite = first.cacheWrite + second.cacheWrite, output = first.output + second.output}

instance Monoid Usage where
    mempty = Usage{input = 0, cacheRead = 0, cacheWrite = 0, output = 0}

-- | Why the model stopped writing: it was done, it reached the most tokens it may write, or it refused. A model that calls tools is done: its calls are in the output.
data Stop = Finished | Truncated | Refused
    deriving (Eq, Show, Read, Enum, Bounded, Generic, ToJSON, FromJSON, Serialise)

-- | What the model said, in order, the tokens it used and the dollars they cost, each if the API reports it, and its answer: the text it wrote for 'Merkavah.Inference.infer', the value decoded from it for 'Merkavah.Inference.inferWith'.
data Response answer = Response {output :: [Message], usage :: Maybe Usage, cost :: Maybe Double, stop :: Stop, answer :: answer}
    deriving (Eq, Show, Functor, Generic, Serialise)

-- | Why a call gave no response: the conversation can't be sent, the API couldn't be reached or answered with an error, the stream broke, or the answer isn't what the codec describes (with why, and what the model said).
data InferenceFailed
    = Unsendable Malformed
    | Unreachable Text
    | -- | With how long the API says to wait before asking again.
      APIRefused {status :: Int, body :: Text, retryAfter :: Maybe NominalDiffTime}
    | StreamBroken Text
    | AnswerRejected Text (Response Text)
    deriving (Show)

instance Exception.Exception InferenceFailed where
    displayException = \case
        Unsendable why -> "the conversation can't be sent: " <> show why
        Unreachable why -> "the API couldn't be reached: " <> Text.unpack why
        APIRefused{status, body} -> "the API answered " <> show status <> ": " <> Text.unpack body
        StreamBroken why -> "the response broke off: " <> Text.unpack why
        AnswerRejected why response -> "the model's answer doesn't match the type: " <> Text.unpack why <> "\n" <> Text.unpack response.answer

-- | How long the API says to wait before asking again, as it does at a limit.
askedToWait :: InferenceFailed -> Maybe NominalDiffTime
askedToWait = \case
    APIRefused{retryAfter} -> retryAfter
    _ -> Nothing
