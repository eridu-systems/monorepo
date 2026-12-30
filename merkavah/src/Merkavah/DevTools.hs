-- | A Chromium driven through a pipe by the DevTools protocol, so that nothing else can reach it.
module Merkavah.DevTools (
    Chromium (..),
    DevTools (..),
    ask,
    Event (..),
    withDevTools,
    result,
) where

import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar qualified as MVar
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson (FromJSON, (.!=), (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.IORef qualified as IORef
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import System.IO qualified as IO
import System.IO.Error qualified as IO.Error
import System.Posix.Signals qualified as Signals
import System.Process qualified as Process
import System.Timeout qualified as Timeout

-- | How Chromium is run: its program, and arguments besides those that it always gets.
data Chromium = Chromium {program :: FilePath, arguments :: [String]}

data DevTools = DevTools
    { send :: Maybe Text -> Text -> [Aeson.Types.Pair] -> IO (IO (Either Text Aeson.Value))
    -- ^ Asks a method of the protocol of a session (Chromium itself without one), with its parameters, and gives what waits for its result or why it failed. Both throw an 'IOException' once Chromium has ended.
    , close :: IO ()
    -- ^ Ends Chromium once it has written its profile, which killing it doesn't wait for.
    }

-- | Sends, and waits.
ask :: DevTools -> Maybe Text -> Text -> [Aeson.Types.Pair] -> IO (Either Text Aeson.Value)
ask devTools session method = Monad.join . devTools.send session method

-- | Something that happened in a session, or in Chromium itself.
data Event = Event {session :: Maybe Text, method :: Text, parameters :: Aeson.Value}

-- | Who waits for which answer, which is nothing if Chromium ends first.
type Answers = Map Int (MVar.MVar (Maybe (Either Text Aeson.Value)))

-- | Runs a Chromium with its profile in the directory for as long as the action takes. The first action is given each event, in order, and all answers wait for it.
withDevTools :: Chromium -> FilePath -> (Event -> IO ()) -> (DevTools -> IO a) -> IO a
withDevTools chromium profile happened action =
    Exception.bracket (Process.createProcess piped) ended \case
        (Just input, Just output, _, process) -> do
            IO.hSetBinaryMode input True
            writing <- MVar.newMVar input
            calls <- IORef.newIORef 0
            answers <- MVar.newMVar (Just Map.empty)
            let devTools = DevTools{send = call writing calls answers, close}
                close = do
                    _ <- Exception.try @Exception.IOException (ask devTools Nothing "Browser.close" [])
                    Monad.void (Timeout.timeout 5_000_000 (Process.waitForProcess process))
            Async.withAsync (listen happened answers output) \_ -> action devTools
        _ -> chromiumEnded
  where
    -- Chromium's DevTools pipe is its descriptors 3 and 4.
    piped = (Process.proc "/bin/sh" (["-c", "exec \"$@\" 3<&0 4>&1 </dev/null >/dev/null 2>&1", "sh", chromium.program] <> flags <> chromium.arguments)){Process.std_in = Process.CreatePipe, Process.std_out = Process.CreatePipe, Process.create_group = True}
    flags = ["--headless=new", "--remote-debugging-pipe", "--user-data-dir=" <> profile, "--no-first-run", "--disable-gpu", "--disable-blink-features=AutomationControlled"]
    -- All of it at once: what Chromium started outlives it for a moment otherwise, and goes on writing in the profile while that is removed.
    ended pipes@(_, _, _, process) = do
        group <- Process.getPid process
        mapM_ (Signals.signalProcessGroup Signals.killProcess) group
        Process.cleanupProcess pipes
        Monad.void (Process.waitForProcess process)

call :: MVar.MVar IO.Handle -> IORef.IORef Int -> MVar.MVar (Maybe Answers) -> Maybe Text -> Text -> [Aeson.Types.Pair] -> IO (IO (Either Text Aeson.Value))
call writing calls answers session method parameters = do
    number <- IORef.atomicModifyIORef' calls \made -> (made + 1, made)
    answer <- MVar.newEmptyMVar
    MVar.modifyMVar_ answers (maybe chromiumEnded (pure . Just . Map.insert number answer))
    MVar.withMVar writing \input -> do
        ByteString.Lazy.hPut input (Aeson.encode (Aeson.object (["id" .= number, "method" .= method, "params" .= Aeson.object parameters] <> foldMap (\name -> ["sessionId" .= name]) session)) <> "\0")
        IO.hFlush input
    pure ((MVar.takeMVar answer >>= maybe chromiumEnded pure) `Exception.finally` MVar.modifyMVar_ answers (pure . fmap (Map.delete number)))

data Message = Answer Int (Either Text Aeson.Value) | Happened Event

instance FromJSON Message where
    parseJSON = Aeson.withObject "message" \message ->
        message .:? "id" >>= \case
            Just number -> do
                failure <- message .:? "error"
                Answer number <$> maybe (Right <$> message .: "result") (fmap Left . (.: "message")) failure
            Nothing -> Happened <$> (Event <$> message .:? "sessionId" <*> message .: "method" <*> message .:? "params" .!= Aeson.Null)

listen :: (Event -> IO ()) -> MVar.MVar (Maybe Answers) -> IO.Handle -> IO ()
listen happened answers output = (ByteString.Lazy.hGetContents output >>= mapM_ (mapM_ heard . Aeson.decode) . ByteString.Lazy.split 0) `Exception.finally` ended
  where
    heard = \case
        Answer number answer -> MVar.withMVar answers (mapM_ (`MVar.putMVar` Just answer) . (>>= Map.lookup number))
        Happened event -> happened event
    ended = MVar.modifyMVar_ answers \waiting -> Nothing <$ mapM_ (mapM_ (`MVar.tryPutMVar` Nothing)) waiting

-- | A part of a method's result.
result :: (FromJSON value) => Aeson.Key -> Aeson.Value -> Either Text value
result name = first Text.pack . Aeson.Types.parseEither (Aeson.withObject "result" (.: name))

chromiumEnded :: IO a
chromiumEnded = IO.Error.ioError (IO.Error.userError "Chromium ended")
