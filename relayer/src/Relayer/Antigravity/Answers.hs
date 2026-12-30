-- | The steps that the Antigravity CLI kept of the model's answers, as rows of its conversations ("Relayer.Antigravity.Conversation"), so that a conversation can be seeded with what the model was sent before: the calls' ids, the thought signatures and the thoughts, which the client's messages don't have, and without which Gemini's prompt cache doesn't serve the history.
--
-- An answer is found by the prefix of the conversation that ends with it ("Relayer.Prefix"). The file is a SQLite one that only its owner can read, and outlives the server.
--
-- Meant to be imported qualified, as @Answers@.
module Relayer.Antigravity.Answers (
    Answers,
    withAnswers,
    keep,
    find,
    forgetUnusedSince,
) where

import Control.Monad qualified as Monad
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX qualified as Time.POSIX
import Database.SQLite.Simple ((:.) (..))
import Database.SQLite.Simple qualified as SQLite
import Relayer.Antigravity.Conversation qualified as Conversation
import Relayer.Prefix qualified as Prefix
import System.Posix.Files qualified as Files

-- | The answers of a file.
newtype Answers = Answers SQLite.Connection

-- | Runs the action with the file's answers. The file is made if there is none.
withAnswers :: FilePath -> (Answers -> IO result) -> IO result
withAnswers path action = SQLite.withConnection path \connection -> do
    SQLite.execute_ connection "PRAGMA busy_timeout = 5000"
    SQLite.execute_ connection "create table if not exists steps (prefix blob, position integer, used real not null, step_type integer not null, status integer not null, error_details blob, step_payload blob, primary key (prefix, position))"
    Files.setFileMode path (Files.unionFileModes Files.ownerReadMode Files.ownerWriteMode)
    action (Answers connection)

-- | Keeps the steps of the answer that ends the last of the prefixes, which are those of one conversation. The conversation's earlier answers count as used at that time too.
keep :: Answers -> UTCTime -> [Prefix.Hash] -> [Conversation.Row] -> IO ()
keep (Answers connection) time prefixes rows = SQLite.withImmediateTransaction connection do
    SQLite.executeMany connection "update steps set used = ? where prefix = ?" [(seconds time, prefix) | prefix <- prefixes]
    Monad.forM_ (take 1 (reverse prefixes)) \prefix -> do
        SQLite.execute connection "delete from steps where prefix = ?" (SQLite.Only prefix)
        SQLite.executeMany connection "insert into steps (prefix, position, used, step_type, status, error_details, step_payload) values (?, ?, ?, ?, ?, ?, ?)" [(prefix, position, seconds time) :. row | (position, row) <- zip [0 :: Int ..] rows]

-- | The steps of the answer that ends the prefix; none if it isn't kept.
find :: Answers -> Prefix.Hash -> IO [Conversation.Row]
find (Answers connection) prefix = SQLite.query connection "select step_type, status, error_details, step_payload from steps where prefix = ? order by position" (SQLite.Only prefix)

-- | Forgets the answers that were last used at that time or before.
forgetUnusedSince :: Answers -> UTCTime -> IO ()
forgetUnusedSince (Answers connection) time = SQLite.execute connection "delete from steps where used <= ?" (SQLite.Only (seconds time))

seconds :: UTCTime -> Double
seconds = realToFrac . Time.POSIX.utcTimeToPOSIXSeconds
