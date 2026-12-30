-- | A conversation held by the Antigravity CLI, for the Gemini models ("Relayer.Antigravity.Acp"). It is an @agy acp@ process whose session has the request's system prompt and tools, and the earlier messages of the conversation as a conversation file the CLI resumes ("Relayer.Antigravity.Conversation"). A CLI of any other version than the one whose conversations are written is refused.
--
-- relayer never calls Google's endpoints itself: Antigravity's terms forbid using its OAuth credentials outside the Antigravity runtime, and permit running the unmodified harness through ACP (ours is patched: @nix/agy.nix@).
--
-- The CLI runs the model's tool calls itself, through the tool shim, one call at a time, and waits in the call for its result: a response ends at the call, or the calls of the step, and the next request's results answer them, as with Claude Code. The Gemini API's cache is implicit, so there is nothing to refresh. An idle session's process is stopped and its conversation file kept, which the next request resumes.
--
-- The model is sent the same history by a seeded conversation as by the one that was live, so the cache serves both. Its call ids, thought signatures and thoughts aren't in the client's messages, so the steps that the CLI wrote for an answer are kept when the response ends ("Relayer.Antigravity.Answers"), and a conversation is seeded with them. An answer that isn't kept (unused for longer than the cache's lifetime, or another account's) is made of the client's message, and the cache serves the history before it.
--
-- The response's first event is held back until the model has said something, so that a process that dies before that is replaced by a new one without the client having seen anything.
--
-- A step that calls several tools reaches the client whole: when the CLI says the step's first call, the rest of the step is read from the CLI's transcript ("Relayer.Antigravity.Transcript"), which has it just before, and the response has all the calls. The CLI then says each of the others as it runs it, which is already told. A step that the transcript doesn't have within a second is the call alone, as the CLI says it.
--
-- A request whose conversation ends in tool results that no session waits for is seeded whole and the model is sent a prompt to go on, as the CLI can't go on from a conversation without one.
--
-- Meant to be imported qualified, as @Antigravity.Session@.
module Relayer.Antigravity.Session (
    VersionCheck,
    newVersionCheck,
    create,
    forgetEarlier,
) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar qualified as MVar
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Functor ((<&>))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time qualified as Time
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID.V4
import Database.SQLite.Simple qualified as SQLite
import Relayer.Antigravity.Acp qualified as Acp
import Relayer.Antigravity.Answers qualified as Answers
import Relayer.Antigravity.Conversation qualified as Conversation
import Relayer.Antigravity.Options qualified as Options
import Relayer.Antigravity.Process qualified as Process
import Relayer.Antigravity.Response qualified as Response
import Relayer.Antigravity.Transcript qualified as Transcript
import Relayer.Configuration (Configuration (..))
import Relayer.Messages qualified as Messages
import Relayer.Messages.Event qualified as Event
import Relayer.Prefix qualified as Prefix
import Relayer.Session (Input (..), Pending (..))
import Relayer.Session qualified as Session
import Relayer.ToolBridge qualified as ToolBridge
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.Exit qualified as Exit
import System.FilePath ((</>))
import System.IO.Temp qualified as Temp
import System.Posix.Files qualified as Files
import System.Process qualified as Process

data Conversation = Conversation
    { configuration :: Configuration
    , directory :: FilePath
    , shim :: Acp.Shim
    , calls :: ToolBridge.Calls
    , conversation :: STM.TVar Text
    , recorded :: STM.TVar Int
    , counted :: STM.TVar Int
    , launched :: STM.TVar (Maybe (Process.Process, Text))
    , consumed :: STM.TVar Int
    , announced :: STM.TVar Int
    }

-- | Whether the CLI has said it is the version whose conversations relayer writes. It is asked at the first session that starts, and again only while it hasn't said so, as its executable doesn't change while the server runs.
newtype VersionCheck = VersionCheck (MVar.MVar Bool)

-- | A check that hasn't asked yet.
newVersionCheck :: IO VersionCheck
newVersionCheck = VersionCheck <$> MVar.newMVar False

-- | A session for the request's model, system prompt and tools, which has the earlier messages of the conversation as its history, if there are any. The process starts with the first input.
create :: VersionCheck -> Configuration -> Messages.Request -> [Messages.Message] -> IO Session.Session
create (VersionCheck checked) configuration request history = do
    bridgeKey <- UUID.toText <$> UUID.V4.nextRandom
    calls <- ToolBridge.newCalls request.tools
    let home = Options.homeDirectory configuration.stateDirectory
        sessions = Options.sessionsDirectory configuration.stateDirectory
        shim = case configuration.shimCommand of
            program : rest -> Acp.Shim{command = program, arguments = rest <> [configuration.bridge, Text.unpack bridgeKey]}
            [] -> error "no shim command"
    Directory.createDirectoryIfMissing True sessions
    Files.setFileMode sessions Files.ownerModes
    Monad.forM_ Options.userConfiguration \path -> Directory.removePathForcibly (home </> path)
    directory <- Temp.createTempDirectory sessions "session"
    Exception.onException
        ( do
            MVar.modifyMVar_ checked \known -> do
                Monad.unless known do
                    version <- installedVersion configuration
                    Monad.when (version /= Just Conversation.decodedVersion) (ioError (userError ("agy is " <> maybe "not runnable" Text.unpack version <> ", not " <> Text.unpack Conversation.decodedVersion <> ", whose conversations relayer writes")))
                pure True
            Directory.createDirectoryIfMissing True (directory </> ".agents")
            ByteString.Lazy.writeFile (directory </> ".agents" </> "mcp_config.json") (Aeson.encode (Options.mcpConfiguration shim request.tools))
            kept <- reporting configuration "the kept answers couldn't be read" (map (const []) history) $ Answers.withAnswers (Options.answersFile configuration.stateDirectory) \answers -> traverse (Answers.find answers) (zipWith const (drop 1 (Prefix.prefixes request)) history)
            (written, lastStep) <- Conversation.write home directory request.system (zip history kept)
            conversation <- STM.newTVarIO written
            recorded <- STM.newTVarIO lastStep
            counted <- STM.newTVarIO (-1)
            launched <- STM.newTVarIO Nothing
            consumed <- STM.newTVarIO (-1)
            announced <- STM.newTVarIO 0
            let held = Conversation{configuration, directory, shim, calls, conversation, recorded, counted, launched, consumed, announced}
            pure Session.Session{bridgeKey, calls, exchange = exchange held, suspend = suspend held, refresh = Nothing, discard = discard held}
        )
        (Directory.removePathForcibly directory)

-- | Removes the sessions and conversations that an earlier server left, which no request can resume, and the answers kept for longer than a cache lives. The login and the other answers stay.
forgetEarlier :: Configuration -> IO ()
forgetEarlier configuration = do
    Directory.removePathForcibly (Options.sessionsDirectory configuration.stateDirectory)
    Monad.forM_ ["conversations", "brain"] \name -> Directory.removePathForcibly (Options.homeDirectory configuration.stateDirectory </> ".gemini" </> "antigravity-cli" </> name)
    forgetUnused configuration

installedVersion :: Configuration -> IO (Maybe Text)
installedVersion configuration = Temp.withSystemTempDirectory "agy-version" \home -> do
    inherited <- Environment.getEnvironment
    Exception.try @IOError (Process.readCreateProcessWithExitCode (Process.proc configuration.agy ["--version"]){Process.env = Just (Map.toList (Options.environment inherited home))} "") <&> \case
        Right (Exit.ExitSuccess, output, _) -> Just (Text.strip (Text.pack output))
        _ -> Nothing

processFor :: Conversation -> Messages.Request -> IO (Either Session.Failure Process.Process)
processFor held request =
    STM.readTVarIO held.launched >>= \case
        Just (process, slug) | slug == wanted -> pure (Right process)
        Just (process, _) -> Process.setModel process wanted >>= traverse \() -> process <$ STM.atomically (STM.writeTVar held.launched (Just (process, wanted)))
        Nothing -> do
            resume <- STM.readTVarIO held.conversation
            launched <- Process.launch Process.Launch{configuration = held.configuration, directory = held.directory, shim = held.shim, resume, modelSlug = wanted}
            Monad.forM launched \process -> do
                earlier <- Transcript.steps (agyHome held) process.sessionID
                process <$ STM.atomically (STM.writeTVar held.launched (Just (process, wanted)) >> STM.writeTVar held.conversation process.sessionID >> STM.writeTVar held.consumed (maximum (-1 : map (.index) earlier)))
  where
    wanted = Options.modelSlug request.model request.thinking request.effort

agyHome :: Conversation -> FilePath
agyHome held = Options.homeDirectory held.configuration.stateDirectory

following :: Conversation -> Process.Process -> Acp.Update -> IO (Maybe [Transcript.Call])
following held process = \case
    Acp.ToolStarted{name, arguments, status}
        | Just _ <- Acp.unqualifiedName name -> do
            alreadyTold <- STM.atomically (STM.stateTVar held.announced \count -> if count > 0 then (True, count - 1) else (False, 0))
            if alreadyTold
                then pure Nothing
                else
                    Just <$> if status == "failed" then pure [] else find (100 :: Int) Transcript.Call{name, arguments}
    _ -> pure (Just [])
  where
    find attempts started = do
        consumed <- STM.readTVarIO held.consumed
        planned <- Transcript.steps (agyHome held) process.sessionID
        case [step | step <- reverse planned, step.index > consumed, started `elem` step.calls] of
            step : _ -> do
                let later = [call | call <- drop 1 (dropWhile (/= started) step.calls), Just _ <- [Acp.unqualifiedName call.name]]
                later <$ STM.atomically (STM.writeTVar held.consumed step.index >> STM.writeTVar held.announced (length later))
            []
                | attempts > 0 -> Concurrent.threadDelay 10000 >> find (attempts - 1) started
                | otherwise -> pure []

exchange :: Conversation -> Messages.Request -> Input -> (Event.Event -> IO ()) -> IO (Either Session.Failure Session.Outcome)
exchange held request input emit = do
    let limitFile = held.directory </> Options.outputLimitFile
    maybe (Directory.removePathForcibly limitFile) (writeFile limitFile . show) request.maxTokens
    prompted <- case input of
        Results answers -> do
            process <- STM.readTVarIO held.launched >>= maybe (ioError (userError "the session has no process to give results to")) (pure . fst)
            Right process <$ Monad.forM_ answers \(Pending{callID, name, input = arguments}, answer) -> Async.async (ToolBridge.answerCall held.calls callID name arguments answer)
        Message blocks -> uncurry prompt (Conversation.shown blocks)
        Continue -> prompt continuation []
    identifier <- ("msg_" <>) . Text.filter (/= '-') . UUID.toText <$> UUID.V4.nextRandom
    let (started, beginning) = Response.begin request.model identifier
    either (pure . Left) (\process -> listen process started beginning) prompted
  where
    prompt text images = processFor held request >>= traverse \process -> process <$ Process.prompt process text images
    listen process response unsent =
        Process.next process >>= \case
            Process.Ended reason -> pure (Left (Session.Broken reason))
            Process.Answered (Left why) -> pure (Left (Session.Broken why))
            Process.Answered (Right stopReason) -> used held >>= \tokens -> proceed process tokens unsent (Response.answered tokens stopReason response)
            Process.Update update ->
                following held process update >>= \case
                    Nothing -> listen process response unsent
                    Just later -> do
                        tokens <- case update of
                            Acp.ToolStarted{} -> used held
                            _ -> pure Nothing
                        proceed process tokens unsent (Response.heard tokens later update response)
    proceed process tokens unsent = \case
        Left failure -> pure (Left failure)
        Right (response, events)
            | Response.finished response -> do
                let outcome = (Session.outcomeOf (Response.summed response)){Session.generation = (.generation) <$> tokens}
                record held request input outcome
                Right outcome <$ mapM_ emit (unsent <> events)
            | null events -> listen process response unsent
            | otherwise -> mapM_ emit (unsent <> events) >> listen process response []

-- What the request that the model has just answered used. Of several since the last response, as after a call that the CLI ran itself, it is the last, which has read what the others said.
used :: Conversation -> IO (Maybe Conversation.Tokens)
used held = reporting held.configuration "an answer's usage couldn't be read" Nothing do
    conversationID <- STM.readTVarIO held.conversation
    index <- STM.readTVarIO held.counted
    let find attempts =
            Conversation.tokensAfter (agyHome held) conversationID index >>= \case
                Nothing | attempts > 0 -> Concurrent.threadDelay 10000 >> find (attempts - 1)
                found -> pure found
    find (10 :: Int) >>= traverse \(lastRequest, tokens) -> tokens <$ STM.atomically (STM.writeTVar held.counted lastRequest)

continuation :: Text
continuation = "Continue from where you left off."

-- Keeps the steps of the answer for the conversations that are seeded with it. What the client's messages don't have of the history is among them: the prompt to go on.
record :: Conversation -> Messages.Request -> Input -> Session.Outcome -> IO ()
record held request input outcome = reporting held.configuration "an answer couldn't be kept" () do
    conversationID <- STM.readTVarIO held.conversation
    index <- STM.readTVarIO held.recorded
    answered conversationID index (10 :: Int) >>= mapM_ \(lastStep, rows) -> do
        STM.atomically (STM.writeTVar held.recorded lastStep)
        now <- Time.getCurrentTime
        let before = Prefix.prefixes request
            prompt = case input of
                Continue -> [Conversation.userStep now continuation []]
                _ -> []
        Answers.withAnswers file \answers -> Answers.keep answers now (before <> [Prefix.extend (last before) Messages.Message{role = Messages.Assistant, content = outcome.content}]) (prompt <> rows)
        Monad.void . Async.async $ Concurrent.threadDelay (ceiling (held.configuration.cacheLifetime * 1000000)) >> forgetUnused held.configuration
  where
    file = Options.answersFile held.configuration.stateDirectory
    answered conversationID index attempts =
        Conversation.answerAfter (agyHome held) conversationID index >>= \case
            Nothing | attempts > 0 -> Concurrent.threadDelay 10000 >> answered conversationID index (attempts - 1)
            found -> pure found

forgetUnused :: Configuration -> IO ()
forgetUnused configuration = do
    let file = Options.answersFile configuration.stateDirectory
    exists <- Directory.doesFileExist file
    Monad.when exists $ reporting configuration "the unused answers couldn't be forgotten" () do
        now <- Time.getCurrentTime
        Answers.withAnswers file \answers -> Answers.forgetUnusedSince answers (Time.addUTCTime (negate configuration.cacheLifetime) now)

-- An answer that isn't kept costs a miss of the cache, not the response.
reporting :: Configuration -> Text -> result -> IO result -> IO result
reporting configuration what otherwise' action =
    action
        `Exception.catches` [ Exception.Handler \(failure :: SQLite.SQLError) -> failed (show failure)
                            , Exception.Handler \(failure :: Exception.IOException) -> failed (show failure)
                            ]
  where
    failed why = otherwise' <$ configuration.report (what <> ": " <> Text.pack why)

suspend :: Conversation -> IO ()
suspend held = STM.atomically (STM.swapTVar held.launched Nothing) >>= mapM_ (Process.stop . fst)

discard :: Conversation -> IO ()
discard held = do
    -- A process that still runs would send the model the failure of a closed call.
    suspend held `Exception.catch` \(_ :: Exception.SomeException) -> pure ()
    ToolBridge.closeCalls held.calls
    STM.readTVarIO held.conversation >>= Conversation.remove (agyHome held)
    Directory.removePathForcibly held.directory
