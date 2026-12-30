-- | The conversations that a person has with their agent: each `merkavah` begins one, in the directory that it is run in, and it is a branch of the ledger.
module Merkavah.Setup.Conversation (new, latest, called, withAgentOn) where

import Control.Concurrent.Async (withAsync)
import Control.Exception (bracket)
import Control.Monad (filterM, forever, (>=>))
import Data.ByteString qualified as ByteString
import Data.Char (isDigit)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Time (defaultTimeLocale, formatTime)
import Kushim (Entry (..), Event (..), Ledger, Mark (..), Mode (RO), Transaction, ofKind)
import Kushim qualified
import Merkavah.Agent (awaitOn)
import Merkavah.Event (died, known, newEvent, ofKinds, timeOf, timed)
import Merkavah.Moment (Moment (..), instant, now)
import Merkavah.Run (ledgerPath, withOwnLedger)
import Merkavah.Setup.Program (Directories (..))
import System.Directory (createDirectoryIfMissing, getCurrentDirectory)
import System.Environment (getEnv, getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName, (</>))
import System.IO (IOMode (WriteMode), withFile)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, terminateProcess, waitForProcess)

-- | The first event of a conversation.
opened :: FilePath -> Moment -> Event
opened directory at = newEvent ".opened" (("directory", Text.pack directory) : timed at) ""

-- | Begins a conversation in the directory of this process. It is called by the directory's name and the time.
new :: Ledger -> IO Mark
new ledger = do
    directory <- getCurrentDirectory
    at@(Moment time) <- now
    let named count = Mark (calledBy directory <> Text.pack (formatTime defaultTimeLocale "-%m%d-%H%M" time) <> (if count == 1 then "" else "-" <> Text.show (count :: Int)))
        unused count = Kushim.lookup (named count) >>= maybe (pure (named count)) (const (unused (count + 1)))
    Kushim.transact ledger do
        branch <- unused 1
        branch <$ Kushim.extend branch (opened directory at)

-- | The conversation in the directory of this process in which somebody spoke last, if there is one.
latest :: Ledger -> IO (Maybe Mark)
latest ledger = do
    here <- getCurrentDirectory
    Kushim.transact ledger do
        ends <- Map.toList . Map.filterWithKey (\branch _ -> not (Text.elem '/' branch.name)) <$> Kushim.marks
        these <- filterM (beganIn (Text.pack here) . snd) ends
        spoken <- traverse (\(branch, end) -> (branch,) <$> lastSpoken end) these
        pure (fst <$> listToMaybe (sortOn (Down . fmap instant . snd) [(branch, Just at) | (branch, Just at) <- spoken]))
  where
    -- a fork of a conversation has its first event too
    beganIn :: Text -> Kushim.Ref -> Transaction RO Bool
    beganIn directory end = Kushim.at end >> any (\first -> first.event.kind == ".opened" && known "directory" first == Just directory) <$> Kushim.query (Kushim.newest 1 (ofKinds [".opened", ".began"]))
    lastSpoken :: Kushim.Ref -> Transaction RO (Maybe Moment)
    lastSpoken end = Kushim.at end >> (listToMaybe >=> timeOf) <$> Kushim.query (Kushim.newest 1 (ofKind "told"))

-- | What the agent of a branch is called: Merkavah in a conversation, whose branch has a name as 'new' gives it, and a fork by its own.
called :: Mark -> Text
called Mark{name}
    | isConversation (Text.splitOn "-" name) = "Merkavah"
    | otherwise = name
  where
    isConversation parts = case reverse parts of
        time : day : _ : _ | isStamp day time -> True
        count : time : day : _ : _ -> Text.all isDigit count && isStamp day time
        _ -> False
    isStamp day time = all (\part -> Text.length part == 4 && Text.all isDigit part) [day, time]

calledBy :: FilePath -> Text
calledBy directory = case Text.intercalate "-" (Text.words (Text.replace "/" "-" (Text.pack (takeFileName directory)))) of
    "" -> "root"
    name -> name

-- | What a person is told of an agent whose process ended by itself, with the end of what that wrote.
lastWords :: ExitCode -> Text -> Text
lastWords exit wrote = Text.intercalate "\n\n" (["Your agent stopped by itself, " <> how <> "."] <> ["The last that it wrote:\n" <> end | end /= ""] <> ["Say something, and it starts again."])
  where
    end = Text.intercalate "\n" (reverse (take 12 (reverse (Text.lines (Text.strip wrote)))))
    how = case codeOf exit of
        0 -> "without an error"
        code
            | code < 0 -> "killed by signal " <> Text.show (negate code)
            | otherwise -> "with exit code " <> Text.show code

codeOf :: ExitCode -> Int
codeOf = \case
    ExitSuccess -> 0
    ExitFailure code -> code

-- | Runs the agent on the branch, in the directory of this process, until the action ends. If it stops before, the branch says so, and it runs again once somebody speaks there. What it writes goes to a log of the conversation's.
withAgentOn :: Directories -> Mark -> IO a -> IO a
withAgentOn here branch action = do
    createDirectoryIfMissing True logs
    program <- getEnv "MERKAVAH_PROGRAM"
    inherited <- getEnvironment
    let agent out = (proc program ["run"]){std_in = NoStream, std_out = UseHandle out, std_err = UseHandle out, env = Just (("MERKAVAH_BRANCH", Text.unpack branch.name) : filter ((/= "MERKAVAH_BRANCH") . fst) inherited)}
        running = withFile file WriteMode \out -> bracket (createProcess (agent out)) (\(_, _, _, process) -> terminateProcess process >> waitForProcess process) (\(_, _, _, process) -> waitForProcess process)
    place <- ledgerPath
    withOwnLedger place \ledger -> withAsync (forever (running >>= mourned ledger)) (const action)
  where
    logs = here.cache </> "logs"
    file = logs </> Text.unpack branch.name
    mourned ledger exit = do
        wrote <- decodeUtf8Lenient <$> ByteString.readFile file
        at <- now
        death <- Kushim.transact ledger (Kushim.extend branch (died at (codeOf exit) (lastWords exit wrote)))
        awaitOn ledger branch (listToMaybe <$> Kushim.query (Kushim.since death <> ofKind "told"))
