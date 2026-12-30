-- | Windows that somebody else's program holds, and what is asked of it at its Unix socket: "Merkavah.Computer.Serve" answers.
module Merkavah.Computer (
    ask,
    Window (..),
    Place (..),
    Act (..),
    Change (..),
    Method (..),
    open,
    text,
    look,
    act,
    close,
) where

import Codec.Serialise (Serialise)
import Codec.Serialise qualified as Serialise
import Control.Exception qualified as Exception
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import GHC.Generics (Generic)
import Merkavah.Web.HTTP (socketManager)
import Network.HTTP.Client qualified as HTTP

-- | A window, by the socket of the program that holds it and its name there.
data Window = Window {socket :: FilePath, name :: Text}
    deriving (Eq, Show, Generic, Serialise)

-- | A place in a window: a thing by what it says, or a pixel of its picture.
data Place = Called Text | At Int Int
    deriving (Eq, Show, Generic, Serialise)

instance IsString Place where
    fromString = Called . Text.pack

data Act = Click Place | Fill Place Text | Press Text | Scroll Place Int | Drag Place Place | Go Text | Wait
    deriving (Eq, Show, Generic, Serialise)

-- | What the window said when it was last asked, and what it says now.
data Change = Change {before, after :: Text}
    deriving (Eq, Show, Generic, Serialise)

-- | What can be asked, by its name on the wire.
newtype Method question answer = Method Text

-- | Opens an address or a command line, and gives the window's name.
open :: Method Text Text
open = Method "open"

-- | What the window of the name says.
text :: Method Text Text
text = Method "text"

-- | A picture of the window of the name.
look :: Method Text ByteString
look = Method "look"

act :: Method (Text, Act) Change
act = Method "act"

close :: Method Text ()
close = Method "close"

-- | The answer of the program at the socket, or why there is none.
ask :: (Serialise question, Serialise answer) => FilePath -> Method question answer -> question -> IO (Either Text answer)
ask path (Method method) question = do
    manager <- socketManager path
    request <- HTTP.parseRequest "http://computer/"
    answered <- Exception.try (HTTP.httpLbs request{HTTP.method = "POST", HTTP.path = "/" <> Text.Encoding.encodeUtf8 method, HTTP.requestBody = HTTP.RequestBodyLBS (Serialise.serialise question), HTTP.responseTimeout = HTTP.responseTimeoutMicro 90_000_000} manager)
    pure case answered of
        Left (HTTP.HttpExceptionRequest _ HTTP.ResponseTimeout) -> Left "no answer within 90 s"
        Left _ -> Left ("nothing answers at " <> Text.pack path)
        Right response -> first (const "an answer that isn't one: the program at the socket is of another version") (Serialise.deserialiseOrFail (HTTP.responseBody response)) >>= id
