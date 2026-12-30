-- | Requests in one of OpenAI's dialects, served as requests of the Messages API: what a program asks is made one of those, and what answers that is made what the program expects.
--
-- Meant to be imported qualified, as @Served@.
module Relayer.Served (
    Served (..),
    Scribe (..),
    translating,
    problem,
    Turn (..),
    conversationOf,
    effortOf,
    textual,
    pictureOf,
    fileOf,
    argumentsOf,
    usageAs,
) where

import Control.Monad qualified as Monad
import Data.Aeson ((.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString (ByteString)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Function qualified as Function
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Relayer.Facts qualified as Facts
import Relayer.Messages qualified as Messages
import Relayer.SSE qualified as SSE

-- | A program's request: what it asks, and how its answer is written, whole or streamed.
data Served = Served
    { asked :: Messages.Request
    , whole :: Aeson.Value -> Aeson.Value
    , streamed :: Scribe
    }

-- | Writes the next event of a Messages stream in the program's dialect.
newtype Scribe = Scribe {write :: Aeson.Value -> (Scribe, [ByteString])}

-- | Responds with what a response of the Messages API is in the program's dialect.
translating :: Served -> (Wai.Response -> IO Wai.ResponseReceived) -> Wai.Response -> IO Wai.ResponseReceived
translating served respond response = withBody \body ->
    if
        | not (HTTP.statusIsSuccessful status) -> json . refusal =<< gathered body
        | served.asked.stream -> respond $ Wai.responseStream status headers \write flush -> do
            state <- IORef.newIORef ("", served.streamed)
            body
                ( \chunk -> do
                    (rest, scribe) <- IORef.readIORef state
                    let (events, unfinished) = SSE.heard (rest <> ByteString.Lazy.toStrict (Builder.toLazyByteString chunk))
                        (after, written) = List.mapAccumL (.write) scribe events
                    IORef.writeIORef state (unfinished, after)
                    Monad.forM_ (concat written) (write . Builder.byteString)
                )
                flush
        | otherwise -> json . maybe Aeson.Null served.whole . Aeson.decode =<< gathered body
  where
    (status, given, withBody) = Wai.responseToStream response
    headers = filter ((/= HTTP.hContentLength) . fst) given
    json value = respond (Wai.responseLBS status headers (Aeson.encode value))
    gathered body = do
        chunks <- IORef.newIORef mempty
        () <- body (\chunk -> IORef.modifyIORef' chunks (<> chunk)) (pure ())
        Builder.toLazyByteString <$> IORef.readIORef chunks
    refusal body = Maybe.fromMaybe (problem "api_error" (Text.Encoding.decodeUtf8Lenient (ByteString.Lazy.toStrict body))) do
        Aeson.decode body >>= Aeson.Types.parseMaybe (Aeson.withObject "answer" \answer -> answer .: "error" >>= \why -> problem <$> why .: "type" <*> why .: "message")

-- | An error of the Messages API as OpenAI's have it.
problem :: Text -> Text -> Aeson.Value
problem kind message = Aeson.object ["error" .= Aeson.object ["message" .= message, "type" .= kind, "param" .= Aeson.Null, "code" .= code]]
  where
    code
        | "prompt is too long" `Text.isInfixOf` message || "context_length_exceeded" `Text.isInfixOf` message = "context_length_exceeded"
        | kind == "rate_limit_error" = "rate_limit_exceeded"
        | kind == "overloaded_error" = "server_is_overloaded"
        | otherwise = kind

-- | A part of a conversation: what the system says, or one of the two that converse.
data Turn = System Text | Said Messages.Role [Messages.Block]

-- | The system prompt and the messages of a conversation. What the system says once the others have begun is a message of the user's, so that the prompt that is cached stays.
conversationOf :: [Turn] -> Aeson.Types.Parser (Text, [Messages.Message])
conversationOf turns = do
    let (instructions, rest) = List.span isSystem turns
        messages = [Messages.Message{role = fst (NonEmpty.head group), content = List.sortOn (not . isResult) (concatMap snd group)} | group <- NonEmpty.groupBy (Function.on (==) fst) [(role, content) | (role, blocks) <- map said rest, let content = filter (not . isEmpty) blocks, not (null content)]]
        system = Text.intercalate "\n\n" [text | System text <- instructions]
    case List.unsnoc messages of
        Nothing | not (Text.null system) -> pure ("", [Messages.Message{role = Messages.User, content = [Messages.TextBlock system]}])
        Just (_, Messages.Message{role = Messages.User}) -> pure (system, messages)
        _ -> fail "the last message must be the user's"
  where
    isSystem = \case
        System _ -> True
        Said{} -> False
    said = \case
        System text -> (Messages.User, [Messages.TextBlock text])
        Said role blocks -> (role, blocks)
    isEmpty = \case
        Messages.TextBlock text -> Text.null text
        _ -> False
    -- The API wants the results first.
    isResult = \case
        Messages.ToolResultBlock{} -> True
        _ -> False

-- | The thinking and the effort that OpenAI's effort is.
effortOf :: Maybe Text -> Aeson.Types.Parser (Messages.Thinking, Maybe Messages.Effort)
effortOf = \case
    Nothing -> pure (Messages.ThinkingDefault, Nothing)
    Just "none" -> pure (Messages.ThinkingDisabled, Nothing)
    Just "minimal" -> pure (Messages.ThinkingDefault, Just Messages.Low)
    Just named -> (Messages.ThinkingDefault,) . Just <$> Aeson.parseJSON (Aeson.String named)

-- | The blocks of a content that is a text or a list of parts, given how each is read.
textual :: (Aeson.Object -> Aeson.Types.Parser Messages.Block) -> Aeson.Value -> Aeson.Types.Parser [Messages.Block]
textual part = \case
    Aeson.Null -> pure []
    Aeson.String text -> pure [Messages.TextBlock text]
    parts -> Aeson.parseJSON parts >>= traverse part

-- | The picture at the URL, which may hold it.
pictureOf :: Text -> Messages.Block
pictureOf url = Messages.ImageBlock case dataOf url of
    Just (mediaType, base64) -> Aeson.object ["type" .= ("base64" :: Text), "media_type" .= mediaType, "data" .= base64]
    Nothing -> Aeson.object ["type" .= ("url" :: Text), "url" .= url]

-- | The file in the @data:@ URL.
fileOf :: Text -> Aeson.Types.Parser Messages.Block
fileOf url = case dataOf url of
    Just (mediaType, base64) -> pure Messages.FileBlock{mediaType, base64, detailed = False}
    Nothing -> fail "a file has to be sent as a data: URL"

dataOf :: Text -> Maybe (Text, Text)
dataOf url = do
    rest <- Text.stripPrefix "data:" url
    let (described, base64) = Text.breakOn ";base64," rest
    (Text.takeWhile (/= ';') described,) <$> Text.stripPrefix ";base64," base64

-- | The input that a call's arguments are.
argumentsOf :: Text -> Aeson.Value
argumentsOf arguments = case Aeson.decodeStrict (Text.Encoding.encodeUtf8 arguments) of
    Just (Aeson.Object input) -> Aeson.Object input
    _ -> Aeson.object ["arguments" .= arguments | not (Text.null (Text.strip arguments))]

-- | A usage of the Messages API as OpenAI's have it, with their names of the input and the output tokens.
usageAs :: Aeson.Key -> Aeson.Key -> Aeson.Value -> Aeson.Value
usageAs input output stated =
    Aeson.object $
        [ input .= read'
        , output .= count usage.output
        , "total_tokens" .= (read' + count usage.output)
        , (input <> "_details") .= Aeson.object ["cached_tokens" .= count usage.cacheRead, "cache_write_tokens" .= count usage.cacheWrite]
        ]
            <> ["cost" .= dollars | Aeson.Object fields <- [stated], Just dollars <- [Aeson.KeyMap.lookup "cost" fields]]
  where
    usage = Facts.usageOf stated
    read' = count (usage.input + usage.cacheRead + usage.cacheWrite)
    count = round :: Double -> Int
