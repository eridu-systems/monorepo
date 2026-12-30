-- | How a protocol talks to its API: where its requests go and how they are headed, the body of one, and how the events of the response become what the model said. A stream's state is the protocol's own.
--
-- Meant to be imported qualified, as @Wire@.
module Merkavah.Inference.Wire (
    Wire (..),
    Concluded (..),
) where

import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.Text (Text)
import Merkavah.Inference.Message (Coming, Message)
import Merkavah.Inference.Render (Malformed)
import Merkavah.Inference.Request (Request)
import Merkavah.Inference.Response (Stop, Usage)
import Network.HTTP.Types qualified as HTTP

-- | How a response ended: the tokens and the dollars, each if the API says, and why it stopped.
data Concluded = Concluded {usage :: Maybe Usage, cost :: Maybe Double, stop :: Stop}

-- | A protocol.
data Wire
    = forall stream.
      Wire
    { path :: ByteString
    , headers :: Request -> Maybe ByteString -> [HTTP.Header]
    -- ^ Given the key, if there is one.
    , body :: Request -> Either Malformed Aeson.Value
    , newStream :: Request -> stream
    , accumulate :: Aeson.Value -> stream -> Either Text ([Coming], stream)
    -- ^ With what the event brings.
    , conclude :: stream -> ([Message], Concluded)
    -- ^ With what only the end of the stream finishes.
    }
