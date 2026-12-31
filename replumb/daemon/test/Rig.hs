-- | An interpreter and its sessions, for tests of what they do.
module Rig (
    Rig (..),
    Kept (..),
    Outcome (..),
    keeping,
    started,
    startedFrom,
    again,
    ran,
    run,
    outcome,
    showing,
    failing,
    says,
) where

import Data.ByteString (ByteString)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Replumb.Client
import Replumb.Interpreter (Interpreter)
import Replumb.Interpreter qualified as Interpreter
import Replumb.Remote (Home (..))
import System.Environment (getEnvironment)
import Test.Tasty.HUnit (assertBool)

data Rig = Rig {interpreter :: Interpreter, directory :: FilePath}

-- | A session as whoever keeps it has it: with a snapshot made of the changes that the results had, and the values.
data Kept = Kept {session :: Session, snapshot :: IORef Snapshot, values :: IORef (Map Hash ByteString), count :: IORef Int}

keeping :: Session -> Snapshot -> IORef (Map Hash ByteString) -> IO Kept
keeping session from values = do
    snapshot <- newIORef from
    count <- newIORef 0
    pure Kept{session, snapshot, values, count}

started :: Rig -> IO Kept
started rig = newIORef Map.empty >>= startedFrom rig empty

startedFrom :: Rig -> Snapshot -> IORef (Map Hash ByteString) -> IO Kept
startedFrom rig from values = do
    environment <- Map.fromList <$> getEnvironment
    session <- Interpreter.start rig.interpreter Home{directory = rig.directory, environment} (\hash -> Map.lookup hash <$> readIORef values) from
    keeping session from values

-- | The session ended, and made again from what was kept of it.
again :: Rig -> Kept -> IO Kept
again rig kept = do
    kept.session.end
    from <- readIORef kept.snapshot
    startedFrom rig from kept.values

ran :: Kept -> Code -> IO (Outcome, Result)
ran kept code = do
    number <- readIORef kept.count <* modifyIORef' kept.count (+ 1)
    (outcome', result) <- run kept.session (Text.pack (show number)) code
    modifyIORef' kept.snapshot (apply result.change)
    modifyIORef' kept.values (<> result.values)
    pure (outcome', result)

-- | All that a statement showed, as text.
data Outcome = Outcome {output :: Text, failed :: Bool}
    deriving (Eq, Show)

run :: Session -> StatementName -> Code -> IO (Outcome, Result)
run session name code = session.start name code >>= \statement -> outcome statement <* statement.forget

outcome :: Statement -> IO (Outcome, Result)
outcome statement = do
    (written, result) <- finished statement
    let ended = either id (maybe "" plain) result.shown
        joined = if Text.null written || Text.null ended || "\n" `Text.isSuffixOf` written then written <> ended else written <> "\n" <> ended
    pure (Outcome{output = joined, failed = either (const True) (const False) result.shown}, result)

showing :: Kept -> Code -> IO Text
showing kept code = do
    (outcome', _) <- ran kept code
    assertBool (Text.unpack outcome'.output) (not outcome'.failed)
    pure outcome'.output

failing :: Kept -> Code -> IO Text
failing kept code = do
    (outcome', _) <- ran kept code
    assertBool ("ran: " <> Text.unpack outcome'.output) outcome'.failed
    pure outcome'.output

says :: Text -> Text -> IO ()
says part whole = assertBool (Text.unpack whole) (part `Text.isInfixOf` whole)
