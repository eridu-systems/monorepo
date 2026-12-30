-- | Haskell sessions: a GHC REPL each, whose statements run at once if they are started so, and which can be made again elsewhere from a snapshot.
--
-- > statement <- session.start "a name" "x <- readFile \"/etc/hostname\"\nx"
-- > withStream statement.output \stream -> …
-- > result <- statement.result
-- > statement.forget
--
-- A session is the same thing whether it runs in this process ("Replumb.Interpreter" of the package @replumb-daemon@) or in another ("Replumb.Remote").
module Replumb.Client (
    Session (..),
    Statement (..),
    StatementName,
    Result (..),
    Chunk (..),
    Stream (..),
    finished,
    Code (..),
    Binding (..),
    Display (..),
    plain,
    module Replumb.Snapshot,
) where

import Codec.Serialise (Serialise)
import Control.Exception (onException)
import Data.ByteString (ByteString)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Kushim.Stream (Source, withStream)
import Kushim.Stream qualified as Stream
import Replumb.Snapshot (Change (..), Content (..), Definition (..), Hash, Name (..), Place (..), Settings (..), Snapshot (..), apply, difference, empty, hashOf, hashToText, isNothingNew, staying, valuesIn)
import Replumb.Wire (Binding (..), Code (..), Display (..), plain)

data Session = Session
    { start :: StatementName -> Code -> IO Statement
    -- ^ Starts the statement, or gives the one that has the name.
    , find :: StatementName -> IO (Maybe Statement)
    , snapshot :: IO Snapshot
    -- ^ Of what the statements that have ended made.
    , end :: IO ()
    -- ^ Stops what runs in it, and forgets it.
    }

-- | Whoever starts a statement names it, to find it by once it has restarted.
type StatementName = Text

-- | A statement that was started. Every reader of its output has all of it. `result` waits for the statement to end.
data Statement = Statement
    { output :: Source Chunk
    , result :: IO Result
    , stop :: IO ()
    , forget :: IO ()
    -- ^ Has the session drop it, once its result is safe: until then `find` gives it.
    }

-- | What a statement wrote.
data Chunk = Chunk {stream :: Stream, text :: Text}
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise)

-- | Its standard output or error, or the shown values of the expressions before the last.
data Stream = Standard | Error | Shown
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise)

-- | How a statement ended.
data Result = Result
    { shown :: Either Text (Maybe Display)
    -- ^ Why it failed, or the value of its last expression.
    , bound :: [Text]
    , change :: Change
    -- ^ Since the result before it.
    , values :: Map Hash ByteString
    -- ^ The bytes of what the change saved.
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise)

-- | Waits for the statement, and gives all that it wrote, and its result. An exception stops it.
finished :: Statement -> IO (Text, Result)
finished statement = flip onException statement.stop do
    written <- newIORef []
    withStream statement.output \stream ->
        let collecting = stream.next >>= mapM_ \chunk -> modifyIORef' written (chunk.text :) >> collecting
         in collecting
    (,) . Text.concat . reverse <$> readIORef written <*> statement.result
