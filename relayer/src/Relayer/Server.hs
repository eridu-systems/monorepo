-- | The HTTP side: @POST /v1/messages@, streamed as server-sent events or answered with one message, as the Messages API does, for the accounts that serve the request's model, @GET /v1/models/ID@, and @GET /v1/usage@: the usage windows of each account (`Account.standingOf`), or with @?model=ID@ of those that serve the model.
--
-- A request goes to the accounts that serve its model and whose context window holds it: first the one whose prompt cache holds its conversation, then the one with the most room. An account that refuses it before any of the answer has been sent (a limit, a credit or login that is out, a failure) passes it on to the next. What the server adds to the answer is its headers ("Relayer.Report").
module Relayer.Server (
    withApplication,
) where

import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteArray qualified as ByteArray
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.CaseInsensitive qualified as CaseInsensitive
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Ord qualified as Ord
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import GHC.Clock qualified as Clock
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.TLS qualified as TLS
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Relayer.Account (Account (..), Live (..))
import Relayer.Account qualified as Account
import Relayer.ChatGPT qualified as ChatGPT
import Relayer.Configuration (Configuration (..))
import Relayer.Facts (Facts)
import Relayer.Facts qualified as Facts
import Relayer.Journal qualified as Journal
import Relayer.Messages qualified as Messages
import Relayer.Messages.Event qualified as Event
import Relayer.Prefix qualified as Prefix
import Relayer.Report qualified as Report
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
        action (application Server{configuration, accounts, manager}) evict `Exception.finally` (mapM_ Account.close accounts `Exception.finally` evict)

data Item = Emitted Event.Event | Done (Either Session.Failure Session.Outcome)

application :: Server -> Wai.Application
application server request respond = case (Wai.requestMethod request, Wai.pathInfo request) of
    ("POST", ["v1", "messages"])
        | not (authorised server.configuration request) -> respond (failure HTTP.status401 "authentication_error" "invalid x-api-key")
        | otherwise -> do
            came <- Clock.getMonotonicTime
            Wai.strictRequestBody request >>= \body -> case Aeson.eitherDecode body of
                Left why -> respond (failure HTTP.status400 "invalid_request_error" (Text.pack why))
                Right parsed -> do
                    readAt <- Clock.getMonotonicTime
                    route server request Arrival{came, readAt} (ByteString.Lazy.toStrict body) parsed respond
    ("GET", ["v1", "models", model])
        | authorised server.configuration request ->
            -- What is known of a model is asked of OpenAI alone: the CLIs don't say.
            Monad.filterM Account.available [account | account <- server.accounts, Just _ <- [Account.serves account model]] >>= \serving -> case [(login, baseURL) | Account{live = Plan{login, baseURL}} <- serving] of
                (login, baseURL) : _ -> ChatGPT.model server.manager baseURL login model >>= respond . either refusal (Wai.responseLBS HTTP.status200 [(HTTP.hContentType, "application/json")] . Aeson.encode)
                [] -> respond (failure HTTP.status404 "not_found_error" ("nothing is known of the model " <> model))
    ("GET", ["v1", "usage"])
        | authorised server.configuration request -> traverse Account.standingOf [account | account <- server.accounts, maybe True (Maybe.isJust . Account.serves account . Text.Encoding.decodeUtf8Lenient) (Monad.join (List.lookup "model" (Wai.queryString request)))] >>= respond . Wai.responseLBS HTTP.status200 [(HTTP.hContentType, "application/json")] . Aeson.encode
        | otherwise -> respond (failure HTTP.status401 "authentication_error" "invalid x-api-key")
    (_, ["v1", "messages"]) -> respond (failure HTTP.status405 "invalid_request_error" "use POST")
    _ -> respond (failure HTTP.status404 "not_found_error" "no such endpoint")

authorised :: Configuration -> Wai.Request -> Bool
authorised configuration request = any (ByteArray.constEq configuration.apiKey) (presented <> bearer)
  where
    presented = [value | ("x-api-key", value) <- Wai.requestHeaders request]
    bearer = [ByteString.Char8.drop 7 value | ("authorization", value) <- Wai.requestHeaders request, ByteString.Char8.take 7 value == "Bearer "]

type Responder = Wai.Response -> IO Wai.ResponseReceived

-- | When a request came and when it was read, on the monotonic clock.
data Arrival = Arrival {came :: Double, readAt :: Double}

data Candidate = Candidate {account :: Account, facts :: Facts}

-- | Accounts are tried in order of cache, then room. Relayer enforces no limit: an account with no room left is tried last, not skipped. One without its login is skipped, and is no part of the pool.
route :: Server -> Wai.Request -> Arrival -> ByteString -> Messages.Request -> Responder -> IO Wai.ResponseReceived
route server httpRequest arrival body request respond = case [Candidate{account, facts} | account <- server.accounts, Just facts <- [Account.serves account request.model]] of
    [] -> respond (failure HTTP.status404 "not_found_error" ("no account serves the model " <> request.model))
    serving ->
        Monad.filterM (Account.available . (.account)) serving >>= \case
            [] -> respond (failure HTTP.status502 "api_error" ("no account that serves the model " <> request.model <> " has its login"))
            loggedIn -> case filter (maybe True (>= estimate) . (.facts.contextWindow)) loggedIn of
                [] -> respond (failure HTTP.status400 "invalid_request_error" ("prompt is too long: about " <> Text.pack (show estimate) <> " tokens, more than the context window of every account that serves " <> request.model))
                fitting -> do
                    ranked <- traverse rank fitting
                    try fitting (snd <$> List.sortBy (Ord.comparing (Ord.Down . fst)) ranked)
  where
    chain = Prefix.prefixes request
    estimate = ByteString.length body `div` 4
    rank candidate = do
        held <- Account.remembers candidate.account chain
        standing <- Account.snapshot candidate.account request.model candidate.facts
        pure ((held, Maybe.fromMaybe (1 / 0) standing.room), candidate)
    try fitting = \case
        [] -> respond (failure HTTP.status502 "api_error" "no account answered")
        candidate : rest ->
            attempt server fitting candidate chain httpRequest arrival body request (not (null rest)) respond >>= \case
                Just received -> pure received
                Nothing -> try fitting rest

-- | Answers the request from the account, or gives nothing, having sent nothing, when another account may try: the account refused the request for a reason of its own, and there is another.
attempt :: Server -> [Candidate] -> Candidate -> [Prefix.Hash] -> Wai.Request -> Arrival -> ByteString -> Messages.Request -> Bool -> Responder -> IO (Maybe Wai.ResponseReceived)
attempt server fitting candidate chain httpRequest arrival body request more respond = do
    begun <- Account.begin candidate.account
    settled <- IORef.newIORef False
    let settle usage = IORef.atomicModifyIORef' settled (True,) >>= \already -> Monad.unless already (Account.finish candidate.account begun request.model candidate.facts usage)
        remember = Account.remember candidate.account (lifetime candidate) chain
        answering answerer = subscription server.configuration.report arrival (ByteString.length body) answerer candidate request more settle remember reported (retryAfter <$> traverse (Account.limitEnds . (.account)) fitting) respond
        reported = Report.headers <$> traverse (\other -> Account.snapshot other.account request.model other.facts) fitting
    ( case candidate.account.live of
            Subscription{sessions} -> answering (Sessions.respond sessions)
            Plan{login, baseURL} -> answering \asked ready emit -> ready Session.Sessionless >> ChatGPT.respond server.manager baseURL login asked emit
            Credit{baseUrl, key} -> upstream server.manager baseUrl key httpRequest body request more settle remember reported respond
        )
        `Exception.finally` settle Nothing

-- | What a refusal for a usage limit says of when to ask again: once the first of the accounts that are used up isn't.
retryAfter :: [Maybe Double] -> [HTTP.Header]
retryAfter waits = case Maybe.catMaybes waits of
    [] -> []
    known -> [("retry-after", ByteString.Char8.pack (show (ceiling (minimum known) :: Int)))]

lifetime :: Candidate -> Int
lifetime candidate = Maybe.fromMaybe (case candidate.account.live of Credit{} -> 300; Plan{} -> 1800; Subscription{} -> candidate.account.cacheLifetime) candidate.facts.cacheTtl

-- | What answers a request: it tells when it is ready to, passes on the model's events, and gives what they add up to.
type Answerer = Messages.Request -> (Session.Origin -> IO ()) -> (Event.Event -> IO ()) -> IO (Either Session.Failure Session.Outcome)

subscription :: (Text -> IO ()) -> Arrival -> Int -> Answerer -> Candidate -> Messages.Request -> Bool -> (Maybe Facts.Usage -> IO ()) -> IO () -> IO [HTTP.Header] -> IO [HTTP.Header] -> Responder -> IO (Maybe Wai.ResponseReceived)
subscription journal arrival bytes answerer candidate request more settle remember reported limited respond = do
    queue <- STM.newTQueueIO
    readied <- IORef.newIORef (Session.Seeded, arrival.readAt)
    let put = STM.atomically . STM.writeTQueue queue
        next = STM.atomically (STM.readTQueue queue)
        ready origin = Clock.getMonotonicTime >>= IORef.writeIORef readied . (origin,)
        asked = request{Messages.model = Maybe.fromMaybe request.model candidate.facts.slug}
    worker <- Async.async (answerer asked ready (put . Emitted) >>= put . Done)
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
        journal (Journal.failedLine Journal.Failed{model = request.model, account = candidate.account.name, bytes, messages = length request.messages, failedAt = now - arrival.came, status, message})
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
                    , read = arrival.readAt - arrival.came
                    , ready = readyAt - arrival.came
                    , firstEvent = spoke - arrival.came
                    , done = now - arrival.came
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

upstream :: HTTP.Manager -> String -> ByteString -> Wai.Request -> ByteString -> Messages.Request -> Bool -> (Maybe Facts.Usage -> IO ()) -> IO () -> IO [HTTP.Header] -> Responder -> IO (Maybe Wai.ResponseReceived)
upstream manager baseUrl key httpRequest body request more settle remember reported respond = do
    initial <- HTTP.parseRequest (baseUrl <> "/v1/messages")
    sent <- IORef.newIORef False
    let outgoing =
            initial
                { HTTP.method = "POST"
                , HTTP.requestHeaders = [header | header@(name, _) <- Wai.requestHeaders httpRequest, name `notElem` unforwarded] <> [("x-api-key", key), ("accept-encoding", "identity")]
                , -- an exception shows the request, to the client too
                  HTTP.redactHeaders = Set.fromList ["authorization", "x-api-key"]
                , HTTP.requestBody = HTTP.RequestBodyBS body
                , HTTP.checkResponse = \_ _ -> pure ()
                }
        refused = more
    Exception.try @HTTP.HttpException (HTTP.withResponse outgoing manager (answer sent)) >>= \case
        Right result -> pure result
        Left why ->
            IORef.readIORef sent >>= \case
                True -> Exception.throwIO why
                False
                    | refused -> pure Nothing
                    | otherwise -> Just <$> respond (failure HTTP.status502 "api_error" (Text.pack (show why)))
  where
    unforwarded = ["host", "content-length", "x-api-key", "authorization", "accept-encoding", "connection", "transfer-encoding"]
    answer sent response
        | failoverableStatus code && more = Nothing <$ drain
        | not (code >= 200 && code < 300) = Just <$> (IORef.writeIORef sent True >> (ByteString.Lazy.fromChunks <$> HTTP.brConsume (HTTP.responseBody response)) >>= \rest -> respond (Wai.responseLBS status passed rest))
        | request.stream = do
            taken <- reported
            IORef.writeIORef sent True
            Just
                <$> respond
                    ( Wai.responseStream status (passed <> taken) \write flush -> do
                        chunks <- copy write flush []
                        settle (usageOfStream (ByteString.concat (reverse chunks)))
                        remember
                    )
        | otherwise = do
            whole <- ByteString.concat <$> HTTP.brConsume (HTTP.responseBody response)
            settle (if streamed then usageOfStream whole else usageOfMessage whole)
            remember
            taken <- reported
            IORef.writeIORef sent True
            Just <$> respond (Wai.responseLBS status (passed <> taken) (ByteString.Lazy.fromStrict whole))
      where
        status = HTTP.responseStatus response
        code = HTTP.statusCode status
        streamed = maybe False ("text/event-stream" `ByteString.isPrefixOf`) (lookup HTTP.hContentType (HTTP.responseHeaders response))
        passed = [header | header@(name, _) <- HTTP.responseHeaders response, name `notElem` ["connection", "transfer-encoding", "content-length", "content-encoding", "keep-alive"], not ("anthropic-ratelimit-" `ByteString.isPrefixOf` CaseInsensitive.foldedCase name)]
        drain = Monad.void (HTTP.brConsume (HTTP.responseBody response))
        copy write flush chunks =
            HTTP.brRead (HTTP.responseBody response) >>= \chunk ->
                if ByteString.null chunk
                    then pure chunks
                    else write (Builder.byteString chunk) >> flush >> copy write flush (chunk : chunks)

usageOfMessage :: ByteString -> Maybe Facts.Usage
usageOfMessage body = Facts.usageOf <$> (Aeson.KeyMap.lookup "usage" =<< objectOf =<< Aeson.decodeStrict body)

usageOfStream :: ByteString -> Maybe Facts.Usage
usageOfStream stream = case Maybe.mapMaybe usageIn (ByteString.Char8.lines stream) of
    [] -> Nothing
    usages -> Just (Facts.usageOf (Aeson.Object (foldl (flip (<>)) mempty usages)))
  where
    usageIn line = do
        json <- ByteString.Char8.stripPrefix "data:" line
        event <- objectOf =<< Aeson.decodeStrict json
        let inside = Aeson.KeyMap.lookup "message" event >>= objectOf
        usage <- Aeson.KeyMap.lookup "usage" (Maybe.fromMaybe event inside) >>= objectOf
        pure usage

refusal :: Session.Failure -> Wai.Response
refusal why = let (status, kind, message) = reasonOf why in failure (HTTP.mkStatus status "") kind message

reasonOf :: Session.Failure -> (Int, Text, Text)
reasonOf = \case
    Session.Broken why -> (502, "api_error", why)
    Session.Rejected{status, kind, message} -> (status, kind, message)

failure :: HTTP.Status -> Text -> Text -> Wai.Response
failure status kind message =
    Wai.responseLBS status [(HTTP.hContentType, "application/json")] (Aeson.encode (Aeson.object ["type" .= ("error" :: Text), "error" .= Aeson.object ["type" .= kind, "message" .= message]]))
