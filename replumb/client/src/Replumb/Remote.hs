-- | Sessions in another process, which @replumb@ is.
--
-- > withSession (replumb "/run/user/1000/replumb.sock" ["replumb"] keys) "main" home fetch snapshot \session -> …
module Replumb.Remote (
    Daemon,
    replumb,
    at,
    SessionName,
    Home (..),
    withSession,
) where

import Codec.Serialise (Serialise)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception (IOException, bracket, bracketOnError, fromException, throwIO, tryJust)
import Control.Monad (void)
import Data.ByteString (ByteString)
import Facetious (Address (..), Connection, ConnectionFailure (Cut), KeyPair, close, connect, dial, identity)
import Kushim.Stream (Source (..), Stream (..))
import Network.Socket qualified as Socket
import Replumb.Client hiding (Result, Stream)
import Replumb.Protocol (Attached (..), Home (..), Request, SessionName, Wanted (..), answer, hear, heard, tell)
import Replumb.Protocol qualified as Request
import System.IO (IOMode (AppendMode), withFile)
import System.Process (CreateProcess (..), StdStream (NoStream, UseHandle), createProcess, proc)

-- | How to reach the process: what makes a connection to it.
newtype Daemon = Daemon (IO Connection)

-- | A process that serves elsewhere.
at :: IO Connection -> Daemon
at = Daemon

-- | The process of the user that these keys are of, which listens at the path, and is started by the command, to which the path is added, if none does. It outlives this one, unless something stops both.
replumb :: FilePath -> [String] -> KeyPair -> Daemon
replumb path command keys = Daemon (reaching >>= either (\_ -> started >> waiting (300 :: Int)) pure)
  where
    reaching = tryJust absent (bracketOnError (dial (UnixSocket path)) Socket.close (connect keys (== identity keys)))
    -- One that is being killed takes connections still, and cuts them.
    absent failure
        | Just (_ :: IOException) <- fromException failure = Just failure
        | Just Cut <- fromException failure = Just failure
        | otherwise = Nothing
    -- One that finds another listening ends, so that two clients that start one each get the same.
    started = case command of
        program : arguments ->
            withFile (path <> ".log") AppendMode \handle ->
                void (createProcess (proc program (arguments <> [path])){std_in = NoStream, std_out = UseHandle handle, std_err = UseHandle handle, new_session = True, close_fds = True})
        [] -> pure ()
    waiting left =
        reaching >>= \case
            Right connection -> pure connection
            Left failure
                | left == 0 -> throwIO failure
                | otherwise -> threadDelay 100000 >> waiting (left - 1)

-- | Runs the action with the session of this name, which is made from the snapshot if there is none, given what has the bytes of its values. The session goes on without the action, and is ended by the process ten minutes after nothing has it or runs in it.
withSession :: Daemon -> SessionName -> Home -> (Hash -> IO (Maybe ByteString)) -> Snapshot -> (Session -> IO a) -> IO a
withSession (Daemon connecting) name home fetch from action = conversing (Request.Attach name home from) \connection -> do
    Attached _ <- answer connection
    let giving = hear connection >>= mapM_ \(Wanted hash) -> fetch hash >>= tell connection >> giving
    withAsync giving \_ -> action session
  where
    session =
        Session
            { start = \statement code -> statementOf statement <$ asked @() (Request.Start name statement code)
            , find = \statement -> asked (Request.Find name statement) >>= \there -> pure if there then Just (statementOf statement) else Nothing
            , snapshot = asked (Request.Snapshot name)
            , end = asked (Request.End name)
            }
    statementOf statement =
        Statement
            { output = Source \consume -> conversing (Request.Output name statement) \connection -> answer @() connection >> consume Stream{next = heard connection}
            , result = asked (Request.Result name statement)
            , stop = asked (Request.Stop name statement)
            , forget = asked (Request.Forget name statement)
            }
    asked :: (Serialise answer) => Request -> IO answer
    asked request = conversing request answer
    conversing :: Request -> (Connection -> IO result) -> IO result
    conversing request converse = bracket connecting close \connection -> tell connection request >> converse connection
