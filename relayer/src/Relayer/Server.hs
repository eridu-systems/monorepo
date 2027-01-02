-- | The HTTP side: Anthropic's Messages API (@POST /v1/messages@) and OpenAI's two (@POST /v1/responses@, @POST /v1/chat/completions@), each over the accounts that serve the request's model, @GET /v1/models@, @GET /v1/models/ID@, and @GET /v1/usage@: the usage windows of each account (`Account.standingOf`), or with @?model=ID@ of those that serve the model.
--
-- A request goes to the accounts that serve its model and whose context window holds it: first the one whose prompt cache holds its conversation, then the one with the most room, and of equals the first of the configuration. An account that refuses it before any of the answer has been sent (a limit, a credit or login that is out, a failure) passes it on to the next. An API that speaks the request's dialect gets it as it came, and any other account gets it as a request of the Messages API ("Relayer.Served"). What the server adds to the answer is its headers ("Relayer.Report").
module Relayer.Server (
    withApplication,
) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteArray qualified as ByteArray
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.CaseInsensitive qualified as CaseInsensitive
import Data.Foldable qualified as Foldable
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Ord qualified as Ord
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Time.Clock.POSIX qualified as POSIX
import GHC.Clock qualified as Clock
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.TLS qualified as TLS
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Relayer.Account (Account (..), Live (..))
import Relayer.Account qualified as Account
import Relayer.ChatGPT qualified as ChatGPT
import Relayer.Configuration (Backend (..), Configuration (..))
import Relayer.Dialect (Dialect (..))
import Relayer.Facts (Facts)
import Relayer.Facts qualified as Facts
import Relayer.Journal qualified as Journal
import Relayer.Messages qualified as Messages
import Relayer.Messages.Event qualified as Event
import Relayer.OpenAI qualified as OpenAI
import Relayer.OpenAI.API qualified as API
import Relayer.Prefix qualified as Prefix
import Relayer.RateLimits qualified as RateLimits
import Relayer.Report qualified as Report
import Relayer.SSE qualified as SSE
import Relayer.Served qualified as Served
import Relayer.Served.ChatCompletions qualified as Served.ChatCompletions
import Relayer.Served.Responses qualified as Served.Responses
import Relayer.Session qualified as Session
import Relayer.Sessions qualified as Sessions
import Relayer.ToolBridge qualified as ToolBridge

data Server = Server {configuration :: Configuration, accounts :: [Account], manager :: HTTP.Manager}

-- | The application, while the accounts it serves are open and the socket that their CLIs' tool shims call is served; they end with the action, which is also given how to end every session at once.
withApplication :: Configuration -> [Account.Description] -> (Wai.Application -> IO () -> IO a) -> IO a
withApplication configuration descriptions action = do
    accounts <- traverse (Account.open configuration) descriptions
    manager <- HTTP.newManager TLS.tlsManagerSettings{HTTP.managerResponseTimeout = HTTP.responseTimeoutNone}
    bound <- STM.newEmptyTMVarIO
    let sessions = Maybe.mapMaybe Account.sessionsOf accounts
        calls key = Maybe.listToMaybe . Maybe.catMaybes <$> traverse (`Sessions.callsOf` key) sessions
        evict = mapM_ Sessions.evict sessions
    Async.withAsync (ToolBridge.serve configuration.bridge calls (STM.atomically (STM.putTMVar bound ()))) \_ -> do
        STM.atomically (STM.readTMVar bound)
        Async.forConcurrently_ accounts (Account.refresh manager)
        Async.withAsync (Async.forConcurrently_ accounts \account -> Monad.forever (Concurrent.threadDelay 60_000_000 >> Account.refresh manager account)) \_ ->
            action (application Server{configuration, accounts, manager}) evict `Exception.finally` (mapM_ Account.close accounts `Exception.finally` evict)

data Item = Emitted Event.Event | Done (Either Session.Failure Session.Outcome)

application :: Server -> Wai.Application
application server request respond = case (Wai.requestMethod request, Wai.pathInfo request) of
    ("POST", ["v1", "messages"]) -> answering Messages
    ("POST", ["v1", "chat", "completions"]) -> answering ChatCompletions
    ("POST", ["v1", "responses"]) -> answering Responses
    ("GET", ["v1", "models"]) | allowed -> do
        Async.forConcurrently_ server.accounts (Account.refresh server.manager)
        available <- Monad.filterM Account.available server.accounts
        names <- Async.forConcurrently available (Account.names server.manager)
        respond (json (listOf (Set.toList (Set.unions names))))
    ("GET", ["v1", "models", model]) | allowed -> do
        serving <- candidates server model >>= Monad.filterM (Account.available . (.account))
        named <-
            traverse
                ( \Candidate{account} -> case account of
                    Account{live = Subscription{}} -> pure False
                    _ -> Set.member model <$> Account.names server.manager account
                )
                serving
        case [(login, baseURL) | Candidate{account = Account{live = Plan{login, baseURL}}} <- serving] of
            (login, baseURL) : _ -> ChatGPT.model server.manager baseURL login model >>= respond . either refusal json
            [] | or named -> respond (json (modelOf model))
            [] -> respond (failure HTTP.status404 "not_found_error" ("nothing is known of the model " <> model))
    ("GET", ["v1", "usage"]) | allowed -> do
        accounts <- maybe (pure server.accounts) (fmap (map (.account)) . candidates server . Text.Encoding.decodeUtf8Lenient) (Monad.join (List.lookup "model" (Wai.queryString request)))
        traverse Account.standingOf accounts >>= respond . json
    (_, ["v1", "messages"]) -> respond (failure HTTP.status405 "invalid_request_error" "use POST")
    ("GET", "v1" : _) | not allowed -> respond (failure HTTP.status401 "authentication_error" "invalid x-api-key")
    _ -> respond (failure HTTP.status404 "not_found_error" "no such endpoint")
  where
    allowed = authorised server.configuration request
    json :: (Aeson.ToJSON a) => a -> Wai.Response
    json = Wai.responseLBS HTTP.status200 [(HTTP.hContentType, "application/json")] . Aeson.encode
    answering dialect
        | not allowed = refusing HTTP.status401 "authentication_error" "invalid x-api-key"
        | otherwise = do
            came <- Clock.getMonotonicTime
            body <- Wai.strictRequestBody request
            created <- round <$> POSIX.getPOSIXTime
            case reading dialect created body of
                Left why -> refusing HTTP.status400 "invalid_request_error" (Text.pack why)
                Right (parsed, messages, translated) -> do
                    readAt <- Clock.getMonotonicTime
                    route server Asked{dialect, headers = Wai.requestHeaders request, body = ByteString.Lazy.toStrict body, messages = ByteString.Lazy.toStrict messages, request = parsed, came, readAt, native = respond, translated = translated respond}
      where
        refusing status kind message = respond case dialect of
            Messages -> failure status kind message
            _ -> Wai.responseLBS status [(HTTP.hContentType, "application/json")] (Aeson.encode (Served.problem kind message))

-- | A request as one of the Messages API, the body it has there, and how a response of that API is given.
reading :: Dialect -> Int -> ByteString.Lazy.ByteString -> Either String (Messages.Request, ByteString.Lazy.ByteString, Responder -> Responder)
reading dialect created body = case dialect of
    Messages -> (,body,id) <$> Aeson.eitherDecode body
    ChatCompletions -> translated (Served.ChatCompletions.served created)
    Responses -> translated (Served.Responses.served created)
  where
    translated served = do
        serving <- Aeson.eitherDecode body >>= Aeson.Types.parseEither served
        pure (serving.asked, Aeson.encode (Messages.requestValue serving.asked), Served.translating serving)

-- | The models as a list of OpenAI's API and of Anthropic's at once.
listOf :: [Text] -> Aeson.Value
listOf names = Aeson.object ["object" .= ("list" :: Text), "data" .= map modelOf names, "has_more" .= False, "first_id" .= Maybe.listToMaybe names, "last_id" .= Maybe.listToMaybe (reverse names)]

modelOf :: Text -> Aeson.Value
modelOf name = Aeson.object ["id" .= name, "object" .= ("model" :: Text), "type" .= ("model" :: Text), "display_name" .= name, "created" .= (0 :: Int), "created_at" .= ("1970-01-01T00:00:00Z" :: Text), "owned_by" .= ("relayer" :: Text)]

authorised :: Configuration -> Wai.Request -> Bool
authorised configuration request = any (ByteArray.constEq configuration.apiKey) (presented <> bearer)
  where
    presented = [value | ("x-api-key", value) <- Wai.requestHeaders request]
    bearer = [ByteString.Char8.drop 7 value | ("authorization", value) <- Wai.requestHeaders request, ByteString.Char8.take 7 value == "Bearer "]

type Responder = Wai.Response -> IO Wai.ResponseReceived

-- | A request: its dialect, its headers and body in that, what it is as one of the Messages API, when it came and when it was read (on the monotonic clock), and how to respond in its dialect and in the Messages API's.
data Asked = Asked
    { dialect :: Dialect
    , headers :: [HTTP.Header]
    , body :: ByteString
    , messages :: ByteString
    , request :: Messages.Request
    , came :: Double
    , readAt :: Double
    , native :: Responder
    , translated :: Responder
    }

data Candidate = Candidate {account :: Account, facts :: Facts}

-- | The accounts that serve the model.
candidates :: Server -> Text -> IO [Candidate]
candidates server model = Maybe.catMaybes <$> traverse (\account -> fmap (Candidate account) <$> Account.serves account model) server.accounts

-- | Accounts are tried in order of cache, then room. Relayer enforces no limit: an account with no room left is tried last, not skipped. One without its login is skipped, and is no part of the pool.
route :: Server -> Asked -> IO Wai.ResponseReceived
route server asked =
    serving >>= \case
        [] -> respond (failure HTTP.status404 "not_found_error" ("no account serves the model " <> request.model))
        found ->
            Monad.filterM (Account.available . (.account)) found >>= \case
                [] -> respond (failure HTTP.status502 "api_error" ("no account that serves the model " <> request.model <> " has its login"))
                loggedIn -> case filter (maybe True (>= estimate) . (.facts.contextWindow)) loggedIn of
                    [] -> respond (failure HTTP.status400 "invalid_request_error" ("prompt is too long: about " <> Text.pack (show estimate) <> " tokens, more than the context window of every account that serves " <> request.model))
                    fitting -> do
                        ranked <- traverse rank fitting
                        try fitting (snd <$> List.sortBy (Ord.comparing (Ord.Down . fst)) ranked)
  where
    request = asked.request
    respond = asked.translated
    -- An API may have got the model since it was asked.
    serving =
        candidates server request.model >>= \case
            [] -> Async.forConcurrently_ server.accounts (Account.refresh server.manager) >> candidates server request.model
            found -> pure found
    chain = Prefix.prefixes request
    estimate = ByteString.length asked.body `div` 4
    rank candidate = do
        held <- Account.remembers candidate.account chain
        standing <- Account.snapshot candidate.account request.model candidate.facts
        pure ((held, Maybe.fromMaybe (1 / 0) standing.room), candidate)
    try fitting = \case
        [] -> respond (failure HTTP.status502 "api_error" "no account answered")
        candidate : rest ->
            attempt server fitting candidate chain asked (not (null rest)) >>= \case
                Just received -> pure received
                Nothing -> try fitting rest

-- | Answers the request from the account, or gives nothing, having sent nothing, when another account may try: the account refused the request for a reason of its own, and there is another.
attempt :: Server -> [Candidate] -> Candidate -> [Prefix.Hash] -> Asked -> Bool -> IO (Maybe Wai.ResponseReceived)
attempt server fitting candidate chain asked more = do
    begun <- Account.begin candidate.account
    settled <- IORef.newIORef False
    let request = asked.request
        settle usage = IORef.atomicModifyIORef' settled (True,) >>= \already -> Monad.unless already (Account.finish candidate.account begun request.model candidate.facts usage)
        remember = Account.remember candidate.account (lifetime candidate) chain
        answering answerer = subscription server.configuration.report answerer candidate asked more settle remember reported (retryAfter <$> traverse (Account.limitEnds . (.account)) fitting)
        sessionless ask = answering \sent ready emit -> ready Session.Sessionless >> ask sent emit
        reported = Report.headers <$> traverse (\other -> Account.snapshot other.account request.model other.facts) fitting
        forwarding call respond = upstream server.manager call candidate.facts request more settle remember reported respond
    ( case candidate.account.live of
            Subscription{configuration = Configuration{backend = ClaudeCode}, sessions} -> answering (Sessions.respond sessions . Messages.withoutForeign)
            Subscription{sessions} -> answering (Sessions.respond sessions)
            Plan{login, baseURL, rateLimits} -> sessionless (ChatGPT.respond server.manager baseURL login (RateLimits.hear rateLimits))
            API{speaks, baseURL, keyFile} -> do
                key <- Account.keyOf keyFile
                if
                    | asked.dialect `elem` speaks -> forwarding Call{dialect = asked.dialect, baseURL, key, headers = asked.headers, body = asked.body} asked.native
                    | Messages `elem` speaks -> forwarding Call{dialect = Messages, baseURL, key, headers = [("anthropic-version", "2023-06-01"), (HTTP.hContentType, "application/json")], body = asked.messages} asked.translated
                    | Responses `elem` speaks -> sessionless (OpenAI.responses server.manager OpenAI.Endpoint{baseURL, key})
                    | otherwise -> sessionless (OpenAI.chatCompletions server.manager OpenAI.Endpoint{baseURL, key})
        )
        `Exception.finally` settle Nothing

-- | What a refusal for a usage limit says of when to ask again: once the first of the accounts that are used up isn't.
retryAfter :: [Maybe Double] -> [HTTP.Header]
retryAfter waits = case Maybe.catMaybes waits of
    [] -> []
    known -> [("retry-after", ByteString.Char8.pack (show (ceiling (minimum known) :: Int)))]

lifetime :: Candidate -> Int
lifetime candidate = Maybe.fromMaybe (case candidate.account.live of API{speaks} -> if Messages `elem` speaks then 300 else 1800; Plan{} -> 1800; Subscription{} -> candidate.account.cacheLifetime) candidate.facts.cacheTtl

-- | What answers a request: it tells when it is ready to, passes on the model's events, and gives what they add up to.
type Answerer = Messages.Request -> (Session.Origin -> IO ()) -> (Event.Event -> IO ()) -> IO (Either Session.Failure Session.Outcome)

subscription :: (Text -> IO ()) -> Answerer -> Candidate -> Asked -> Bool -> (Maybe Facts.Usage -> IO ()) -> IO () -> IO [HTTP.Header] -> IO [HTTP.Header] -> IO (Maybe Wai.ResponseReceived)
subscription journal answerer candidate asked more settle remember reported limited = do
    queue <- STM.newTQueueIO
    readied <- IORef.newIORef (Session.Seeded, asked.readAt)
    let put = STM.atomically . STM.writeTQueue queue
        next = STM.atomically (STM.readTQueue queue)
        ready origin = Clock.getMonotonicTime >>= IORef.writeIORef readied . (origin,)
        sent = request{Messages.model = Maybe.fromMaybe request.model candidate.facts.slug}
    worker <- Async.async (answerer sent ready (put . Emitted) >>= put . Done)
    ( next >>= \case
            Done (Left why) -> refuse why
            Done (Right outcome) -> do
                spoke <- Clock.getMonotonicTime
                written readied spoke outcome
                answered outcome >>= fmap Just . respond . whole outcome
            Emitted first
                | request.stream -> do
                    spoke <- Clock.getMonotonicTime
                    taken <- reported
                    Just <$> respond (Wai.responseStream HTTP.status200 (streamHeaders <> taken) (\write flush -> events (written readied spoke) next write flush first))
                | otherwise -> do
                    spoke <- Clock.getMonotonicTime
                    awaitDone next >>= \case
                        Left why -> refuse why
                        Right outcome -> written readied spoke outcome >> answered outcome >>= fmap Just . respond . whole outcome
        )
        `Exception.finally` Async.cancel worker
  where
    request = asked.request
    respond = asked.translated
    bytes = ByteString.length asked.body
    refuse why
        | more && failoverable why = Nothing <$ failed why
        | otherwise = do
            failed why
            let (status, _, _) = reasonOf why
            until' <- if status == 429 then limited else pure []
            Just <$> respond (Wai.mapResponseHeaders (until' <>) (refusal why))
    failed why = do
        now <- Clock.getMonotonicTime
        let (status, _, message) = reasonOf why
        journal (Journal.failedLine Journal.Failed{model = request.model, account = candidate.account.name, bytes, messages = length request.messages, failedAt = now - asked.came, status, message})
    usageOf outcome = Facts.usageOf (maybe Aeson.Null (\message -> maybe Aeson.Null id (Aeson.KeyMap.lookup "usage" =<< objectOf message)) outcome.message)
    answered outcome = do
        settle (Just (usageOf outcome))
        remember
        reported
    events finished next write flush event = do
        write (Builder.byteString (Event.render event)) >> flush
        next >>= \case
            Emitted following -> events finished next write flush following
            Done (Left why) -> failed why >> write (Builder.byteString (Event.render ((\(_, kind, message) -> Event.errorEvent kind message) (reasonOf why)))) >> flush
            Done (Right outcome) -> settle (Just (usageOf outcome)) >> remember >> finished outcome
    written readied spoke outcome = do
        (origin, readyAt) <- IORef.readIORef readied
        now <- Clock.getMonotonicTime
        journal $
            Journal.line
                Journal.Answered
                    { model = request.model
                    , account = candidate.account.name
                    , bytes
                    , messages = length request.messages
                    , origin
                    , read = asked.readAt - asked.came
                    , ready = readyAt - asked.came
                    , firstEvent = spoke - asked.came
                    , done = now - asked.came
                    , usage = usageOf outcome
                    , generation = outcome.generation
                    , stopReason = outcome.stopReason
                    }
    awaitDone next =
        next >>= \case
            Emitted _ -> awaitDone next
            Done done -> pure done
    whole outcome headers = case outcome.message of
        Just message -> Wai.responseLBS HTTP.status200 ((HTTP.hContentType, "application/json") : headers) (Aeson.encode message)
        Nothing -> failure HTTP.status502 "api_error" "Claude Code gave no message"

objectOf :: Aeson.Value -> Maybe Aeson.Object
objectOf = \case
    Aeson.Object object -> Just object
    _ -> Nothing

streamHeaders :: [HTTP.Header]
streamHeaders = [(HTTP.hContentType, "text/event-stream"), (HTTP.hCacheControl, "no-cache")]

failoverable :: Session.Failure -> Bool
failoverable = \case
    Session.Broken _ -> True
    Session.Rejected{status} -> failoverableStatus status

failoverableStatus :: Int -> Bool
failoverableStatus status = status `elem` [401, 402, 403, 429] || status >= 500

-- | A request to an API in the dialect.
data Call = Call {dialect :: Dialect, baseURL :: Text, key :: Maybe ByteString, headers :: [HTTP.Header], body :: ByteString}

upstream :: HTTP.Manager -> Call -> Facts -> Messages.Request -> Bool -> (Maybe Facts.Usage -> IO ()) -> IO () -> IO [HTTP.Header] -> Responder -> IO (Maybe Wai.ResponseReceived)
upstream manager call facts request more settle remember reported respond = do
    initial <- HTTP.parseRequest (Text.unpack (call.baseURL <> path))
    sent <- IORef.newIORef False
    let outgoing body =
            initial
                { HTTP.method = "POST"
                , HTTP.requestHeaders = [header | header@(name, _) <- call.headers, name `notElem` unforwarded] <> foldMap authorising call.key <> [("accept-encoding", "identity")]
                , -- an exception shows the request, to the client too
                  HTTP.redactHeaders = Set.fromList ["authorization", "x-api-key"]
                , HTTP.requestBody = HTTP.RequestBodyBS body
                , HTTP.checkResponse = \_ _ -> pure ()
                }
        sending body = HTTP.withResponse (outgoing body) manager (answer sent body) >>= either sending pure
    Exception.try @HTTP.HttpException (sending (fitted call.dialect facts request call.body)) >>= \case
        Right result -> pure result
        Left why ->
            IORef.readIORef sent >>= \case
                True -> Exception.throwIO why
                False
                    | more -> pure Nothing
                    | otherwise -> Just <$> respond (failure HTTP.status502 "api_error" (Text.pack (show why)))
  where
    path = case call.dialect of
        Messages -> "/v1/messages"
        ChatCompletions -> "/chat/completions"
        Responses -> "/responses"
    authorising key = case call.dialect of
        Messages -> [("x-api-key", key)]
        _ -> [("authorization", "Bearer " <> key)]
    unforwarded = ["host", "content-length", "x-api-key", "authorization", "accept-encoding", "connection", "transfer-encoding"]
    -- The usage that a program didn't ask for is counted, and kept from it.
    hidden = call.dialect == ChatCompletions && request.stream && not (countsUsage call.body)
    -- The answer, or the body to ask with once more.
    answer sent body response
        | failoverableStatus code && more = Right Nothing <$ drain
        | not (code >= 200 && code < 300) = do
            rest <- ByteString.concat <$> HTTP.brConsume (HTTP.responseBody response)
            let without = OpenAI.withoutReasoning <$> Aeson.decodeStrict body
            if
                | OpenAI.refusesReasoning rest, Just changed <- without, Just changed /= Aeson.decodeStrict body -> pure (Left (ByteString.Lazy.toStrict (Aeson.encode changed)))
                | otherwise -> Right . Just <$> (IORef.writeIORef sent True >> respond (Wai.responseLBS status passed (ByteString.Lazy.fromStrict rest)))
        | request.stream = do
            taken <- reported
            IORef.writeIORef sent True
            Right . Just
                <$> respond
                    ( Wai.responseStream status (passed <> taken) \write flush -> do
                        chunks <- (if hidden then copyLines "" else copy) (\chunk -> write (Builder.byteString chunk) >> flush) []
                        settle (usageOfStream call.dialect (ByteString.concat (reverse chunks)))
                        remember
                    )
        | otherwise = do
            whole <- ByteString.concat <$> HTTP.brConsume (HTTP.responseBody response)
            settle (if streamed then usageOfStream call.dialect whole else Facts.usageOf . Aeson.Object <$> (Aeson.decodeStrict whole >>= usageIn call.dialect))
            remember
            taken <- reported
            IORef.writeIORef sent True
            Right . Just <$> respond (Wai.responseLBS status (passed <> taken) (ByteString.Lazy.fromStrict whole))
      where
        status = HTTP.responseStatus response
        code = HTTP.statusCode status
        streamed = maybe False ("text/event-stream" `ByteString.isPrefixOf`) (lookup HTTP.hContentType (HTTP.responseHeaders response))
        passed = [header | header@(name, _) <- HTTP.responseHeaders response, name `notElem` ["connection", "transfer-encoding", "content-length", "content-encoding", "keep-alive"], not ("anthropic-ratelimit-" `ByteString.isPrefixOf` CaseInsensitive.foldedCase name)]
        drain = Monad.void (HTTP.brConsume (HTTP.responseBody response))
        copy pass chunks =
            HTTP.brRead (HTTP.responseBody response) >>= \chunk ->
                if ByteString.null chunk
                    then pure chunks
                    else pass chunk >> copy pass (chunk : chunks)
        copyLines rest pass chunks = do
            chunk <- HTTP.brRead (HTTP.responseBody response)
            let (whole, unfinished) = ByteString.Char8.spanEnd (/= '\n') (rest <> chunk)
            if ByteString.null chunk
                then chunks <$ pass rest
                else do
                    pass (ByteString.Char8.unlines (filter (not . onlyCounts) (ByteString.Char8.lines whole)))
                    copyLines unfinished pass (chunk : chunks)

-- | The body as the API takes it. One of the Messages API has the model's own limit of tokens if the program gave none, and nothing that Anthropic refuses of what other APIs say. One of Chat Completions asks for the usage.
fitted :: Dialect -> Facts -> Messages.Request -> ByteString -> ByteString
fitted dialect facts request body = case Aeson.decodeStrict body of
    Just object | let changed = change object, changed /= object -> ByteString.Lazy.toStrict (Aeson.encode changed)
    _ -> body
  where
    change =
        maybe id (Aeson.KeyMap.insert "model" . Aeson.String) facts.slug . case dialect of
            Messages -> limited . formatless . own
            ChatCompletions | request.stream -> \object -> Aeson.KeyMap.insert "stream_options" (Aeson.Object (Aeson.KeyMap.insert "include_usage" (Aeson.Bool True) (Maybe.fromMaybe mempty (Aeson.KeyMap.lookup "stream_options" object >>= objectOf)))) object
            _ -> id
    limited
        | Maybe.isNothing request.maxTokens = Aeson.KeyMap.insert "max_tokens" (Aeson.toJSON (Maybe.fromMaybe 32000 facts.maxOutput))
        | otherwise = id
    formatless
        | Just (Aeson.Object format) <- request.format, Aeson.KeyMap.lookup "type" format == Just "json_object" = \object -> Aeson.KeyMap.insert "output_config" (Aeson.toJSON (Aeson.KeyMap.delete "format" (Maybe.fromMaybe mempty (Aeson.KeyMap.lookup "output_config" object >>= objectOf)))) object
        | otherwise = id
    own
        | Messages.withoutForeign request /= request = Aeson.KeyMap.insert "messages" (Aeson.toJSON (map Messages.messageValue (Messages.withoutForeign request).messages))
        | otherwise = id

-- | Whether a request of the Chat Completions API asks for the usage of a stream.
countsUsage :: ByteString -> Bool
countsUsage body = (Aeson.decodeStrict body >>= Aeson.KeyMap.lookup "stream_options" >>= objectOf >>= Aeson.KeyMap.lookup "include_usage") == Just (Aeson.Bool True)

-- | Whether a line of a Chat Completions stream has the usage and nothing of the answer.
onlyCounts :: ByteString -> Bool
onlyCounts line = (ByteString.stripPrefix "data:" line >>= Aeson.decodeStrict >>= \chunk -> (,) <$> Aeson.KeyMap.lookup "choices" chunk <*> (Aeson.KeyMap.lookup "usage" chunk >>= objectOf) >>= Just . fst) == Just (Aeson.Array mempty)

usageOfStream :: Dialect -> ByteString -> Maybe Facts.Usage
usageOfStream dialect stream = case Maybe.mapMaybe (usageIn dialect) (fst (SSE.heard (stream <> "\n"))) of
    [] -> Nothing
    usages -> Just (Facts.usageOf (Aeson.Object (foldl (flip (<>)) mempty usages)))

-- | The usage in an answer or in an event of one, as the Messages API has it.
usageIn :: Dialect -> Aeson.Value -> Maybe Aeson.Object
usageIn dialect value = do
    fields <- objectOf value
    let inside = Foldable.asum [Aeson.KeyMap.lookup key fields >>= objectOf | key <- ["message", "response"]]
    usage <- Aeson.KeyMap.lookup "usage" (Maybe.fromMaybe fields inside) >>= objectOf
    case dialect of
        Messages -> pure usage
        _ -> Aeson.Types.parseMaybe API.usageOf usage >>= objectOf

refusal :: Session.Failure -> Wai.Response
refusal why = let (status, kind, message) = reasonOf why in failure (HTTP.mkStatus status "") kind message

reasonOf :: Session.Failure -> (Int, Text, Text)
reasonOf = \case
    Session.Broken why -> (502, "api_error", why)
    Session.Rejected{status, kind, message} -> (status, kind, message)

failure :: HTTP.Status -> Text -> Text -> Wai.Response
failure status kind message =
    Wai.responseLBS status [(HTTP.hContentType, "application/json")] (Aeson.encode (Aeson.object ["type" .= ("error" :: Text), "error" .= Aeson.object ["type" .= kind, "message" .= message]]))
