-- | Calling a model over plain HTTP: one request, one response, and nothing written anywhere. The request is laid out for the protocol of its endpoint ("Merkavah.Inference.Messages", "Merkavah.Inference.ChatCompletions"), streamed, and what comes back is what the model said, whole. Nothing is retried: a call that fails throws 'InferenceFailed', and the caller decides what to do.
--
-- Meant to be imported qualified, as @Inference@.
module Merkavah.Inference (
    infer,
    inferEach,
    inferWith,
    Request (..),
    Endpoint (..),
    Kind (..),
    Key (..),
    Effort (..),
    Thoughts (..),
    Tool (..),
    wait,
    Message (..),
    Coming (..),
    Part (..),
    Rich,
    inWords,
    fileInWords,
    isSound,
    takesFiles,
    Call (..),
    Result (..),
    CallID (..),
    Thought (..),
    ThoughtForm (..),
    Response (..),
    Usage (..),
    Stop (..),
    InferenceFailed (..),
    askedToWait,
    Malformed (..),
) where

import Autodocodec qualified
import Autodocodec.OpenAPI qualified
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.Bifunctor (first)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List qualified as List
import Data.OpenApi qualified as OpenApi
import Data.OpenApi.Declare qualified as OpenApi.Declare
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Text.Encoding.Error qualified as Text.Encoding.Error
import Data.Tuple (swap)
import Merkavah.Inference.ChatCompletions qualified as ChatCompletions
import Merkavah.Inference.Message
import Merkavah.Inference.Messages qualified as Messages
import Merkavah.Inference.Render (Malformed (..), takesFiles)
import Merkavah.Inference.Request
import Merkavah.Inference.Response
import Merkavah.Inference.ServerSentEvents qualified as ServerSentEvents
import Merkavah.Inference.UserAgent (userAgent)
import Merkavah.Inference.Wire qualified as Wire
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.TLS qualified as HTTP.TLS
import Network.HTTP.Types qualified as HTTP.Types
import Text.Read (readMaybe)
import Text.Regex.TDFA ()

-- | Asks the model, and gives what it said, with its text as the answer. Throws 'InferenceFailed'.
infer :: Request -> IO (Response Text)
infer = inferEach (const (pure ()))

-- | 'infer', which gives the action each title of the thinking and each message of the answer as it comes. A Chat Completions API doesn't say when that is, so its messages all come at the end.
inferEach :: (Coming -> IO ()) -> Request -> IO (Response Text)
inferEach came request = do
    wire <- pure case request.endpoint.kind of
        Messages -> Messages.wire
        ChatCompletions -> ChatCompletions.wire
    sent <- either (Exception.throwIO . Unsendable) (pure . streamedBody) (wire.body request)
    (output, Wire.Concluded{usage, cost, stop}) <- converse wire came sent request{messages = []}
    pure Response{output, usage, cost, stop, answer = Text.concat [text | Assistant rich <- output, Text text <- rich]}

-- | Asks the model for a value of the codec's type: the schema is told in a 'System' note after the conversation, and the final text is decoded (a code fence around it is allowed). An answer that doesn't decode throws 'AnswerRejected' with why and the response, for the caller to try again as it sees fit.
inferWith :: Autodocodec.JSONCodec answer -> Request -> IO (Response answer)
inferWith codec request = do
    response <- infer request{messages = request.messages <> [System [Text (instruction schema)]]}
    case decoded response.answer of
        Left why -> Exception.throwIO (AnswerRejected (Text.pack why) response)
        Right answer -> pure response{answer}
  where
    schema = Text.Encoding.decodeUtf8 (ByteString.Lazy.toStrict (Aeson.encode (OpenApi._namedSchemaSchema (OpenApi.Declare.undeclare (Autodocodec.OpenAPI.declareNamedSchemaVia codec Proxy)))))
    instruction schema' = "Answer with one JSON value and nothing else, no code fence and no commentary, that is valid against this JSON Schema:\n" <> schema'
    decoded text = Aeson.eitherDecodeStrict (Text.Encoding.encodeUtf8 (unfenced text)) >>= Aeson.Types.parseEither (Autodocodec.parseJSONVia codec)
    unfenced text = case Text.stripPrefix "```" (Text.strip text) of
        Just fenced -> Text.strip (Text.dropWhileEnd (== '`') (Text.drop 1 (Text.dropWhile (/= '\n') fenced)))
        Nothing -> Text.strip text

-- | The value as a body whose text is made as it is sent, and not kept.
streamedBody :: Aeson.Value -> HTTP.RequestBody
streamedBody value = HTTP.RequestBodyStream (ByteString.Lazy.length (Aeson.encode value)) \send -> do
    left <- encoded value >>= newIORef . ByteString.Lazy.toChunks
    send (atomicModifyIORef' left (maybe ([], ByteString.empty) swap . List.uncons))

-- | In IO, as GHC would share the text among those who ask for it.
encoded :: Aeson.Value -> IO ByteString.Lazy.ByteString
encoded = pure . Aeson.encode
{-# NOINLINE encoded #-}

-- | The request is without its messages, which are in the body: their files are megabytes, and an answer takes minutes.
converse :: Wire.Wire -> (Coming -> IO ()) -> HTTP.RequestBody -> Request -> IO ([Message], Wire.Concluded)
converse Wire.Wire{path, headers, newStream, accumulate, conclude} came sent request = do
    key <- case request.endpoint.key of
        NoKey -> pure Nothing
        KeyFile file -> Just . ByteString.Char8.strip <$> ByteString.readFile file
    manager <- HTTP.TLS.getGlobalManager
    base <- HTTP.parseRequest (Text.unpack request.endpoint.url <> ByteString.Char8.unpack path)
    let http = base{HTTP.method = "POST", HTTP.requestHeaders = ("user-agent", userAgent) : headers request key, HTTP.redactHeaders = Set.fromList ["authorization", "x-api-key"], HTTP.requestBody = sent, HTTP.responseTimeout = HTTP.responseTimeoutNone}
    Exception.handle (Exception.throwIO . Unreachable . unreached) $ HTTP.withResponse http manager \response ->
        case HTTP.Types.statusCode (HTTP.responseStatus response) of
            code
                | code >= 200 && code < 300 -> streamed response.responseBody ServerSentEvents.newParser ([], newStream request)
                | otherwise -> do
                    failure <- HTTP.brReadSome response.responseBody 2000
                    Exception.throwIO
                        APIRefused
                            { status = code
                            , body = Text.Encoding.decodeUtf8With Text.Encoding.Error.lenientDecode (ByteString.Lazy.toStrict failure)
                            , retryAfter = fromIntegral <$> (List.lookup "retry-after" (HTTP.responseHeaders response) >>= readMaybe @Int . ByteString.Char8.unpack)
                            }
  where
    -- without the request, whose headers have the key
    unreached why =
        request.endpoint.url <> ": " <> case why of
            HTTP.HttpExceptionRequest _ content -> Text.pack (show content)
            HTTP.InvalidUrlException _ invalid -> Text.pack invalid
    streamed reader parser state = do
        chunk <- HTTP.brRead reader
        let ending = ByteString.null chunk
            (payloads, parser') = if ending then (ServerSentEvents.finish parser, parser) else ServerSentEvents.feed chunk parser
        state' <- Monad.foldM (\current payload -> either (Exception.throwIO . StreamBroken) (saying (fst current)) (step payload (snd current))) state payloads
        if ending then saying (fst state') (first (map Whole) (conclude (snd state'))) else streamed reader parser' state'
    saying :: [Message] -> ([Coming], next) -> IO ([Message], next)
    saying said (all', next) = (said <> [message | Whole message <- new], next) <$ mapM_ came new
      where
        new = filter (not . isWait) all'
    isWait = \case
        Whole (ToolCall call) -> call.tool == wait.name && wait `elem` request.tools
        _ -> False
    step payload state
        | payload == "[DONE]" = Right ([], state)
        | otherwise = either (Left . Text.pack) (`accumulate` state) (Aeson.eitherDecodeStrict payload)
