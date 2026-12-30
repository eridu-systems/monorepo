-- | Sessions for the programs that show them, which speak "Replumb.Wire" over facetious.
module Replumb.Session (
    serveSessions,
) where

import Codec.Serialise (deserialiseOrFail, serialise)
import Control.Applicative ((<|>))
import Control.Concurrent (forkIO)
import Control.Concurrent.STM (STM, atomically, check, modifyTVar', newTVarIO, orElse, readTVar, writeTVar)
import Control.Exception (SomeException, finally, try)
import Control.Monad (guard, void)
import Data.ByteString qualified as ByteString
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Facetious (Connection, Identity, KeyPair, Listener (..), receive, send, serve)
import Network.Socket (Socket)
import Replumb.Code qualified as Code
import Replumb.Complete qualified as Complete
import Replumb.Completion (withoutParenthesis)
import Replumb.Completion qualified as Completion
import Replumb.Files qualified as Files
import Replumb.REPL (REPL)
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.REPL.Statement (ExecResult (..))
import Replumb.Wire (Candidate (..), Completions (..), Description (..), Display (Plain), Ending (..), Reply (..), Request (..))
import System.Directory (getHomeDirectory)
import System.Environment (getEnvironment)

-- | Serves the identities that it is told may do anything here. Each connection is a session of one interpreter: what is bound is there for all, and each has a directory of its own, at first the home directory. Its statements are stopped when it is closed.
serveSessions :: (Identity -> IO Bool) -> KeyPair -> Socket -> IO ()
serveSessions allowed keys socket = do
    home <- getHomeDirectory
    environment <- Map.fromList <$> getEnvironment
    repl <- REPL.newREPL REPL.ioConfiguration
    void (execute repl retry' "import Replumb\nimport Replumb.Introspection")
    REPL.withProcessOutput repl (serve Listener{keys, socket} (fmap guard . allowed) (\() connection -> REPL.newSession repl home environment >>= converse connection))
  where
    retry' = check False

converse :: Connection -> REPL IO -> IO ()
converse connection repl = do
    stopped <- newTVarIO IntSet.empty
    closed <- newTVarIO False
    let say = send connection . ByteString.toStrict . serialise
        go =
            receive connection >>= \message -> case deserialiseOrFail . ByteString.fromStrict <$> message of
                Just (Right (Run number text)) -> do
                    let interrupted = (readTVar stopped >>= check . IntSet.member number) `orElse` (readTVar closed >>= check)
                    -- what can't be said any more isn't
                    void (forkIO (void (try @SomeException (evaluate repl interrupted number (say . Printed number) text >>= say . Ended number))))
                    go
                Just (Right (Complete before)) -> do
                    void (forkIO (void (try @SomeException (completions repl before >>= say . Completed before))))
                    go
                Just (Right (Describe name)) -> do
                    void (forkIO (void (try @SomeException (Completion.describeIn repl (Text.unpack name) >>= say . Described name . fmap wiredDetail))))
                    go
                Just (Right (Stop number)) -> atomically (modifyTVar' stopped (IntSet.insert number)) >> go
                _ -> pure ()
    go `finally` atomically (writeTVar closed True)
  where
    wiredDetail detail = Description{signature = Text.pack detail.signature, documentation = Text.pack <$> detail.doc}

-- | None if they can't be told.
completions :: REPL IO -> Text -> IO Completions
completions repl before = either (const (Completions 0 [])) wired <$> Completion.suggestIn repl (Text.unpack before)
  where
    wired found = Completions{replacing = found.replacing, candidates = [Candidate{label = Text.pack candidate.label, replacement = Text.pack candidate.replacement, isName = candidate.isName} | candidate <- found.candidates]}

evaluate :: REPL IO -> STM () -> Int -> (Text -> IO ()) -> Text -> IO Ending
evaluate repl interrupted number printed text = do
    sink <- REPL.textSink number (const printed)
    result <- REPL.withOutput repl sink (execute repl interrupted (Text.pack (withoutParenthesis (Text.unpack text))))
    Complete.Path directory <- REPL.inSession repl Files.pwd
    pure Ending{directory, result = either (Left . REPLFailure.render) (Right . shownBy) result}
  where
    shownBy executed =
        executed.shown <|> case filter (/= "it") executed.bound of
            [] -> Nothing
            names -> Just (Plain ("bound " <> Text.intercalate ", " names))

execute :: REPL IO -> STM () -> Text -> IO (Either REPLFailure.REPLFailure ExecResult)
execute repl interrupted = REPL.execStatement repl (\_ -> REPL.Runner id) mempty interrupted . Code.plain
