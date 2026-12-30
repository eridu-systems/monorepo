-- | A conversation held by Claude Code: the process (which may be stopped between turns and resumed from its transcript), what it was launched with, and the tool calls it has made.
--
-- A request that changes the effort or the thinking of a session between its turns has the process start again from its transcript. The prompt cache is kept alive by a fork of the session, in a process of its own, which is asked something and stopped once the model's request has started, before it answers; the fork's transcript is removed, and the refresh fails if the session has no transcript yet or the fork makes no request within five minutes.
--
-- Meant to be imported qualified, as @ClaudeCode.Session@.
module Relayer.ClaudeCode.Session (
    create,
    forgetEarlier,
) where

import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson qualified as Aeson
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID.V4
import Relayer.ClaudeCode.Options qualified as Options
import Relayer.ClaudeCode.Process qualified as Process
import Relayer.ClaudeCode.Stream qualified as Stream
import Relayer.ClaudeCode.Transcript qualified as Transcript
import Relayer.Configuration (Configuration (..))
import Relayer.Messages qualified as Messages
import Relayer.Messages.Event qualified as Event
import Relayer.RateLimits qualified as RateLimits
import Relayer.Session (Input (..), Outcome (..), Pending (..))
import Relayer.Session qualified as Session
import Relayer.ToolBridge qualified as ToolBridge
import System.Directory qualified as Directory
import System.FilePath ((</>))
import System.Timeout qualified as Timeout

data Parameters = Parameters {effort :: Maybe Messages.Effort, thinking :: Messages.Thinking, display :: Messages.Display, maxTokens :: Maybe Int}
    deriving (Eq)

data Conversation = Conversation
    { configuration :: Configuration
    , bridgeKey :: Text
    , model :: Text
    , systemPrompt :: Text
    , calls :: ToolBridge.Calls
    , hasTools :: Bool
    , wait :: Maybe Aeson.Value
    , transcript :: STM.TVar (Maybe Text)
    , launched :: STM.TVar (Maybe (Process.Process, Parameters))
    , latest :: STM.TVar Parameters
    }

-- | A session for the request's model, system prompt and tools, which has the earlier messages of the conversation as its history, if there are any.
create :: Configuration -> Messages.Request -> [Messages.Message] -> IO Session.Session
create configuration request history = do
    bridgeKey <- UUID.toText <$> UUID.V4.nextRandom
    calls <- ToolBridge.newCalls request.tools
    transcript <-
        STM.newTVarIO =<< case history of
            [] -> pure Nothing
            _ -> Just <$> Transcript.write configuration.stateDirectory request.model history
    launched <- STM.newTVarIO Nothing
    latest <- STM.newTVarIO (parametersOf request)
    let conversation = Conversation{configuration, bridgeKey, model = request.model, systemPrompt = request.system, calls, hasTools = not (null request.tools), wait = request.wait, transcript, launched, latest}
    pure Session.Session{bridgeKey, calls, exchange = exchange conversation, suspend = suspend conversation, refresh = Just (refresh conversation), discard = discard conversation}

-- | Removes the transcripts that an earlier server left, which no request can resume.
forgetEarlier :: Configuration -> IO ()
forgetEarlier configuration = Directory.removePathForcibly (Options.configurationDirectory configuration.stateDirectory </> "projects")

parametersOf :: Messages.Request -> Parameters
parametersOf request = Parameters{effort = request.effort, thinking = request.thinking, display = request.display, maxTokens = request.maxTokens}

exchange :: Conversation -> Messages.Request -> Input -> (Event.Event -> IO ()) -> IO (Either Session.Failure Outcome)
exchange session request input emit = do
    process <- case input of
        Message _ -> restartIfChanged session (parametersOf request)
        Continue -> launchSession session (parametersOf request) True
        Results _ -> STM.readTVarIO session.launched >>= maybe (ioError (userError "the session has no process to give results to")) (pure . fst)
    case input of
        Message blocks -> Process.send process blocks
        Continue -> pure ()
        Results answers -> Monad.forM_ answers \(Pending{callID, name, input = arguments}, answer) -> Async.async (ToolBridge.answerCall session.calls callID name arguments answer)
    reply process Event.emptyReply
  where
    reply process soFar =
        Process.next process >>= \case
            Process.Ended reason -> pure (Left (Session.Broken reason))
            Process.Line output -> case output of
                Stream.Initialised sessionID -> STM.atomically (STM.writeTVar session.transcript (Just sessionID)) >> reply process soFar
                Stream.Streamed event
                    | event.name == "message_stop" && Maybe.isNothing (Event.stopReason soFar) -> pure (Left (Session.Broken "the model's stream ended without saying why the message stopped"))
                Stream.Streamed event -> do
                    emit event
                    let updated = Event.accumulate event soFar
                    -- One that was cut (max_tokens) after a call ends here too: Claude Code makes the call and waits for its result, which only the client's next request has.
                    if event.name == "message_stop" && any Messages.isCall (Event.replyContent updated)
                        then pure (Right (Session.outcomeOf updated))
                        else reply process updated
                Stream.Rejected status kind message
                    -- The CLI's own error for a stop such as max_tokens or refusal is not the response's.
                    | Event.stopped soFar -> reply process soFar
                    | otherwise -> pure (Left Session.Rejected{status, kind, message})
                Stream.Retrying why -> session.configuration.report why >> reply process soFar
                Stream.Finished (Just why) | not (Event.stopped soFar) -> pure (Left (Session.Broken why))
                Stream.Finished _
                    | Event.stopped soFar -> pure (Right (Session.outcomeOf soFar))
                    | otherwise -> pure (Left (Session.Broken "Claude Code ended the turn without an answer"))
                Stream.RateLimited windows -> RateLimits.hear session.configuration.rateLimits windows >> reply process soFar
                Stream.Ignored -> reply process soFar

restartIfChanged :: Conversation -> Parameters -> IO Process.Process
restartIfChanged session wanted = do
    current <- STM.readTVarIO session.launched
    case current of
        Just (process, parameters) | parameters == wanted -> pure process
        _ -> launchSession session wanted False

launchSession :: Conversation -> Parameters -> Bool -> IO Process.Process
launchSession session wanted continuing = do
    current <- STM.readTVarIO session.launched
    mapM_ (Process.stop . fst) current
    process <- launchFor session wanted False continuing
    STM.atomically (STM.writeTVar session.launched (Just (process, wanted)) >> STM.writeTVar session.latest wanted)
    pure process

launchFor :: Conversation -> Parameters -> Bool -> Bool -> IO Process.Process
launchFor session parameters fork continuing = do
    resume <- STM.readTVarIO session.transcript
    Process.launch
        Process.Launch
            { configuration = session.configuration
            , model = session.model
            , systemPrompt = session.systemPrompt
            , effort = parameters.effort
            , thinking = parameters.thinking
            , display = parameters.display
            , maxTokens = parameters.maxTokens
            , hasTools = session.hasTools
            , wait = session.wait
            , bridgeKey = session.bridgeKey
            , resume
            , fork
            , continuing
            }

refresh :: Conversation -> IO (Either Text ())
refresh session = do
    parameters <- STM.readTVarIO session.latest
    STM.readTVarIO session.transcript >>= \case
        Nothing -> pure (Left "the session has no transcript")
        Just _ ->
            Exception.try @Exception.SomeException (Exception.bracket (launchFor session parameters True False) Process.stop (waitForRequest [])) >>= \case
                Left failure -> pure (Left (Text.pack (show failure)))
                Right (forked, started) -> do
                    mapM_ (Transcript.remove session.configuration.stateDirectory) forked
                    pure (if started then Right () else Left "the fork made no request")
  where
    waitForRequest forked process = do
        Process.send process [Messages.TextBlock "This only keeps the prompt cache warm; it is stopped before any reply."]
        let await seen =
                Timeout.timeout 300000000 (Process.next process) >>= \case
                    Just (Process.Line (Stream.Initialised forkID)) -> await (forkID : seen)
                    Just (Process.Line (Stream.Streamed Event.Event{name = "message_start"})) -> pure (seen, True)
                    Just (Process.Line _) -> await seen
                    _ -> pure (seen, False)
        await forked

suspend :: Conversation -> IO ()
suspend session = do
    current <- STM.atomically (STM.swapTVar session.launched Nothing)
    mapM_ (Process.stop . fst) current

discard :: Conversation -> IO ()
discard session = do
    -- A process that still runs would send the model the failure of a closed call.
    suspend session `Exception.catch` \(_ :: Exception.SomeException) -> pure ()
    ToolBridge.closeCalls session.calls
    STM.readTVarIO session.transcript >>= mapM_ (Transcript.remove session.configuration.stateDirectory)
