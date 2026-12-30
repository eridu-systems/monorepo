-- | An @agy acp@ process for a session, which speaks the Agent Client Protocol ("Relayer.Antigravity.Acp") and lives until it is stopped. Starting one sets up its session: @initialize@, the login by API key if the environment has one, @session/load@ of the conversation, and the model.
--
-- Meant to be imported qualified, as @Process@.
module Relayer.Antigravity.Process (
    Launch (..),
    Process (sessionID),
    Item (..),
    launch,
    prompt,
    setModel,
    next,
    stop,
) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar qualified as MVar
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Text.Encoding.Error qualified as Text.Encoding.Error
import Relayer.Antigravity.Acp qualified as Acp
import Relayer.Antigravity.Options qualified as Options
import Relayer.Configuration (Configuration (..))
import Relayer.Session qualified as Session
import System.Environment qualified as Environment
import System.IO qualified as IO
import System.Process qualified as Process
import System.Timeout qualified as Timeout

-- | What a process is started with: the directory it works in, which holds the session's tool configuration, the tool shim, the conversation to resume and the model's slug.
data Launch = Launch
    { configuration :: Configuration
    , directory :: FilePath
    , shim :: Acp.Shim
    , resume :: Text
    , modelSlug :: Text
    }

data Requests = Requests {nextID :: Int, waiting :: Map.Map Int (Either Text Aeson.Value -> IO ())}

-- | A started process, whose @sessionID@ is its conversation's. Its @models@ are the slugs that the account lists, or none if the CLI couldn't fetch the list.
data Process = Process
    { sessionID :: Text
    , models :: [Text]
    , input :: MVar.MVar IO.Handle
    , handle :: Process.ProcessHandle
    , items :: STM.TQueue Item
    , ended :: STM.TVar (Maybe Text)
    , requests :: STM.TVar Requests
    , reader :: Async.Async ()
    }

-- | What the process gave: an update of the turn, the answer of the prompt, or its end with the reason.
data Item = Update Acp.Update | Answered (Either Text Text) | Ended Text
    deriving (Eq, Show)

-- | Starts @agy acp@ and sets its session up. What the CLI says while it does, which for a conversation it loads is that conversation's history, is dropped. It fails if the account doesn't list the model, and throws if the process can't be started or doesn't answer.
launch :: Launch -> IO (Either Session.Failure Process)
launch launched = do
    inherited <- Environment.getEnvironment
    let command =
            -- Not --dangerously-skip-permissions, which would let the CLI's own tools run on the host: relayer answers each
            -- request for permission itself.
            (Process.proc launched.configuration.agy ["acp", "--disable-telemetry"])
                { Process.cwd = Just launched.directory
                , Process.env = Just (Map.toList (Options.environment inherited (Options.homeDirectory launched.configuration.stateDirectory)))
                , Process.std_in = Process.CreatePipe
                , Process.std_out = Process.CreatePipe
                , Process.std_err = Process.CreatePipe
                , Process.close_fds = True
                }
    (Just inputHandle, Just outputHandle, Just errorHandle, handle) <- Process.createProcess command
    mapM_ (`IO.hSetBuffering` IO.LineBuffering) [inputHandle, outputHandle]
    input <- MVar.newMVar inputHandle
    items <- STM.newTQueueIO
    ended <- STM.newTVarIO Nothing
    requests <- STM.newTVarIO Requests{nextID = 1, waiting = mempty}
    reader <- Async.async (readItems input items requests outputHandle errorHandle handle)
    let started = Process{sessionID = "", models = [], input, handle, items, ended, requests, reader}
        authenticate = [Acp.Authenticate method | method <- ["gemini-api-key"], Just _ <- [lookup "GEMINI_API_KEY" inherited]]
        sessionRequest = Acp.LoadSession{sessionID = launched.resume, workingDirectory = launched.directory, shim = launched.shim}
        setUp = do
            Monad.forM_ (Acp.Initialize : authenticate) (ask started)
            created <- ask started sessionRequest
            conversation <- either (ioError . userError) pure (Aeson.Types.parseEither (Aeson.withObject "result" (Aeson..: "sessionId")) created)
            let running = started{sessionID = conversation, models = Acp.readModels created}
            set <- setModel running launched.modelSlug
            Monad.void (STM.atomically (STM.flushTQueue items))
            pure (running <$ set)
    launching <- Exception.onException (Timeout.timeout 120000000 setUp >>= maybe (ioError (userError "agy didn't answer in two minutes")) pure) (stop started)
    launching <$ either (const (stop started)) (const (pure ())) launching

ask :: Process -> Acp.Request -> IO Aeson.Value
ask process request = do
    answer <- MVar.newEmptyMVar
    send process (MVar.putMVar answer) request
    Async.race (Async.wait process.reader) (MVar.readMVar answer) >>= \case
        Left () -> ioError (userError "agy ended during its setup")
        Right (Left why) -> ioError (userError (Text.unpack why))
        Right (Right result) -> pure result

send :: Process -> (Either Text Aeson.Value -> IO ()) -> Acp.Request -> IO ()
send process answered request = do
    identifier <- STM.atomically do
        Requests{nextID, waiting} <- STM.readTVar process.requests
        nextID <$ STM.writeTVar process.requests Requests{nextID = nextID + 1, waiting = Map.insert nextID answered waiting}
    MVar.withMVar process.input \handle -> ByteString.Char8.hPutStrLn handle (Acp.encodeRequest identifier request) >> IO.hFlush handle

-- | Sends the model a prompt, whose answer is an item of the process when its turn is over. It throws if the process has ended.
prompt :: Process -> Text -> [Acp.Image] -> IO ()
prompt process text images = send process (STM.atomically . STM.writeTQueue process.items . Answered . (>>= Acp.readStopReason)) Acp.Prompt{sessionID = process.sessionID, text, images}

-- | Changes the model and its effort, between turns. It fails if the account doesn't list the model. The CLI answers "Unknown model ID" for every model while it has no list, as when Google's answer failed, and fetches it again: then it is asked for half a minute.
setModel :: Process -> Text -> IO (Either Session.Failure ())
setModel process modelSlug = attempt (30 :: Int)
  where
    attempt tries =
        Exception.try @IOError (ask process Acp.SetModel{sessionID = process.sessionID, modelSlug}) >>= \case
            Right _ -> pure (Right ())
            Left failure
                | not unknown -> Exception.throwIO failure
                | not (null process.models), modelSlug `notElem` process.models -> pure (Left unlisted)
                | tries > 0 -> Concurrent.threadDelay 1000000 >> attempt (tries - 1)
                | otherwise -> Exception.throwIO failure
              where
                unknown = "Unknown model ID" `Text.isInfixOf` Text.pack (show failure)
    unlisted = Session.Rejected{status = 404, kind = Session.kindOfStatus 404, message = "agy's account doesn't list the model " <> modelSlug <> ", only " <> Text.intercalate ", " process.models}

readItems :: MVar.MVar IO.Handle -> STM.TQueue Item -> STM.TVar Requests -> IO.Handle -> IO.Handle -> Process.ProcessHandle -> IO ()
readItems input items requests output errors handle = do
    errorTail <- STM.newTVarIO ByteString.empty
    Async.withAsync (collectTail errors errorTail) \collector -> do
        failure <- readLines
        Monad.forM_ failure \_ -> Process.terminateProcess handle
        exit <- Process.waitForProcess handle
        _ <- Async.waitCatch collector
        stderrTail <- Text.strip . Text.Encoding.decodeUtf8With Text.Encoding.Error.lenientDecode <$> STM.readTVarIO errorTail
        STM.atomically . STM.writeTQueue items . Ended $
            Maybe.fromMaybe ("agy exited with " <> Text.pack (show exit) <> (if Text.null stderrTail then "" else ": " <> stderrTail)) failure
  where
    readLines =
        Exception.try @IOError (ByteString.Char8.hGetLine output) >>= \case
            Left _ -> pure Nothing
            Right line -> case Acp.readIncoming line of
                Left why -> pure (Just why)
                Right message -> dispatch message >> readLines
    dispatch = \case
        Acp.Response identifier answer -> do
            answered <- STM.atomically do
                Requests{nextID, waiting} <- STM.readTVar requests
                Map.lookup identifier waiting <$ STM.writeTVar requests Requests{nextID, waiting = Map.delete identifier waiting}
            mapM_ ($ answer) answered
        Acp.Updated Acp.UnusedUpdate -> pure ()
        Acp.Updated update -> STM.atomically (STM.writeTQueue items (Update update))
        Acp.Asked{identifier, method, parameters}
            | method == "session/request_permission" -> MVar.withMVar input \handle' -> ByteString.Char8.hPutStrLn handle' (Acp.permissionAnswer identifier parameters) >> IO.hFlush handle'
            | otherwise -> pure ()

collectTail :: IO.Handle -> STM.TVar ByteString.ByteString -> IO ()
collectTail handle kept =
    Exception.try @IOError (ByteString.hGetSome handle 4096) >>= \case
        Right chunk | not (ByteString.null chunk) -> STM.atomically (STM.modifyTVar' kept (ByteString.takeEnd 4096 . (<> chunk))) >> collectTail handle kept
        _ -> pure ()

-- | The next thing the process gave, waiting for it; after its end, the end every time.
next :: Process -> IO Item
next process = STM.atomically do
    STM.readTVar process.ended >>= \case
        Just reason -> pure (Ended reason)
        Nothing ->
            STM.readTQueue process.items >>= \case
                Ended reason -> Ended reason <$ STM.writeTVar process.ended (Just reason)
                item -> pure item

-- | Ends the process and waits until it is gone.
stop :: Process -> IO ()
stop process = do
    Process.terminateProcess process.handle
    Async.wait process.reader
    Monad.void (Exception.try @IOError (MVar.withMVar process.input IO.hClose))
