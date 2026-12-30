-- | What the modules that servers become are written with ("Merkavah.MCP.Schema"), and what their functions do. Agents have what they need of it from "Merkavah.MCP.Session".
module Merkavah.MCP.Call (
    Result (..),
    resultOf,
    Server (..),
    call,
    Asked (..),
    ask,
    Failed (..),
    Field,
) where

import Codec.Serialise (Serialise (..))
import Control.Applicative ((<|>))
import Control.Exception (Exception (..), IOException, bracket, bracketOnError, catch, evaluate, throwIO)
import Data.Aeson (FromJSON, Object, ToJSON, Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.List (mapAccumL)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Facetious (Address (UnixSocket), ConnectionFailure)
import Facetious qualified
import GHC.Generics (Generic)
import Merkavah.MCP.Content
import Network.Socket qualified as Socket
import Nisaba.Object (Field, JSON (..))
import Replumb.Display (Display (..), ToDisplay (..), picture)
import System.FilePath ((</>))

-- | What a tool answered, shown as its text and pictures. A call throws what the tool said if that is that it failed. It also throws if the answer was lost, and is never made again by itself, as the tool may have done its work.
data Result = Result
    { text :: Text
    -- ^ All of its text, or the structured content as JSON if there is none.
    , value :: Value
    -- ^ The structured content, or else the text, parsed if it is JSON.
    , content :: [Content]
    }
    deriving (Eq, Show)

-- | Pictures past the tenth are in words.
instance ToDisplay Result where
    toDisplay result = pure (Stack (if null result.content then [Plain result.text] else snd (mapAccumL shown (10 :: Int) result.content)))
      where
        shown left = \case
            File _ bytes | left > 0, Just seen <- picture bytes -> (left - 1, seen)
            part -> (left, Plain (inWords part))

-- | Saved without what the content says already. One of more than a megabyte isn't, and lasts as long as its session: the ledger would have it for good.
instance Serialise Result where
    encode result
        | size > 1_000_000 = error "too large to keep"
        | otherwise = encode (result.content, if result == made result.content Nothing then Nothing else Just structured)
      where
        structured = Lazy.toStrict (Aeson.encode result.value)
        size = ByteString.length structured + sum (map weight result.content)
        weight = \case
            Words said -> Text.length said
            File _ bytes -> ByteString.length bytes
            Link title address -> Text.length title + Text.length address
    decode = (\(content, structured) -> made content ((structured :: Maybe ByteString) >>= Aeson.decodeStrict)) <$> decode

-- | What the result of @tools/call@ is.
resultOf :: Object -> Result
resultOf object = made (contentIn object) (KeyMap.lookup "structuredContent" object)

made :: [Content] -> Maybe Value -> Result
made content structured = Result{text, value, content}
  where
    said = [part | Words part <- content]
    text = if null said then foldMap (decodeUtf8Lenient . Lazy.toStrict . Aeson.encode) structured else Text.intercalate "\n" said
    value = fromMaybe (String text) (structured <|> Aeson.decodeStrict (encodeUtf8 text))

-- | Where the agent that has a server answers for it, and the server's name.
data Server = Server {socket :: FilePath, name :: Text}

-- | Has the agent call the server's tool.
call :: Server -> Text -> [Field] -> IO Result
call server tool arguments =
    ask server (Call tool (valueOf arguments)) >>= \case
        Object result -> pure (resultOf result)
        _ -> throwIO (Failed (server.name <> " answered with something that isn't a result"))

-- | What a statement asks the agent that has the server.
data Asked = Call Text Value | Login Text
    deriving (Generic, ToJSON, FromJSON)

-- | Why a call came to nothing.
newtype Failed = Failed Text

instance Show Failed where
    show (Failed why) = Text.unpack why

instance Exception Failed where
    backtraceDesired _ = False

ask :: Server -> Asked -> IO Value
ask server asked = do
    -- first, as a name that is there twice throws here
    message <- evaluate (Lazy.toStrict (Aeson.encode asked))
    keys <- Facetious.userDirectory >>= Facetious.loadKeyPair . (</> "identity")
    let reaching = bracketOnError (Facetious.dial (UnixSocket server.socket)) Socket.close (Facetious.connect keys (== Facetious.identity keys))
        away = throwIO (Failed (server.name <> " isn't connected: the agent that has it isn't running"))
        lost :: IO a
        lost = throwIO (Failed (server.name <> "'s answer is lost, as the agent that has it stopped. It may have done its work."))
    bracket (reaching `catch` (\(_ :: IOException) -> away) `catch` (\(_ :: ConnectionFailure) -> away)) Facetious.close \connection -> do
        answer <- (Facetious.send connection message >> Facetious.receive connection) `catch` \(_ :: ConnectionFailure) -> lost
        maybe lost (either (throwIO . Failed) pure) (answer >>= Aeson.decodeStrict)
