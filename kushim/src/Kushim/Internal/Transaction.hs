-- | Transactions, as steps that something else performs: SQLite ("Kushim.Internal.Execution"), or a connection to where the ledger is ("Kushim.Internal.Remote").
module Kushim.Internal.Transaction (
    Ledger (..),
    Access (..),
    Mode (..),
    Transaction (..),
    Steps (..),
    Sight (..),
    Undone (..),
    append,
    extend,
    include,
    mark,
    lookup,
    marks,
    get,
    query,
    at,
    between,
    retry,
) where

import Codec.Serialise (Serialise)
import Control.Exception (Exception, throwIO)
import Control.Monad.Trans.Reader (ReaderT (..))
import Data.Map.Strict (Map)
import Data.Monoid (Ap (..))
import GHC.Generics (Generic)
import Kushim.Event (Entry, Event, Mark, Ref)
import Kushim.Where (Where)
import Prelude hiding (lookup)

-- | An open ledger, which any number of threads can use at once. It is what runs a transaction, again if need be, until it commits or throws.
newtype Ledger = Ledger (forall mode a. Access -> Transaction mode a -> IO a)

-- | What a connection may be used for.
data Access = Reading | Writing
    deriving (Eq, Show)

-- | Whether a transaction only reads (`RO`) or may write too (`RW`).
data Mode = RO | RW

-- | Steps that see one state of the ledger and take effect together or not at all. What works in either mode leaves the mode open.
--
-- A transaction can't do IO, which is what lets `Kushim.transact` run one again from its start. Two joined with `<>` are one after the other, with their results joined.
newtype Transaction (mode :: Mode) a = Transaction (ReaderT Steps IO a)
    deriving newtype (Functor, Applicative, Monad)
    deriving (Semigroup, Monoid) via Ap (ReaderT Steps IO) a

type role Transaction nominal nominal

-- | How each step is performed, in one run of a transaction.
data Steps = Steps
    { append :: Maybe Ref -> Event -> IO Ref
    , include :: Entry -> IO ()
    , mark :: Mark -> Ref -> IO ()
    , lookup :: Mark -> IO (Maybe Ref)
    , marks :: IO (Map Mark Ref)
    , get :: Ref -> IO Entry
    , query :: Where -> IO [Entry]
    , look :: Sight -> IO ()
    }

-- | Which events queries see: the second ref's event and its past, less the first's and its.
data Sight = Between (Maybe Ref) Ref
    deriving stock (Generic)
    deriving anyclass (Serialise)

-- | Why a run of a transaction was undone, to be run again.
data Undone
    = -- | Another writer was in its way.
      Overtaken
    | -- | It came to `retry`.
      Waiting
    deriving (Show)

instance Exception Undone

step :: (Steps -> IO a) -> Transaction mode a
step = Transaction . ReaderT

-- | Adds the event after another, or after none, and gives its ref. An event that already follows the same one and says the same is that event. No mark moves: two events after the same one are a fork, and one that is about others and not said after any, such as a reaction, follows nothing.
append :: Maybe Ref -> Event -> Transaction RW Ref
append parent event = step \steps -> steps.append parent event

-- | Adds the event after the one that the mark points at, or as the first of a history of its own if the mark is new, and moves the mark to it.
extend :: Mark -> Event -> Transaction RW Ref
extend name event = do
    ref <- lookup name >>= (`append` event)
    ref <$ mark name ref

-- | Adds an event of another ledger as it is, with the ref that it has there. It moves no mark, so an event that links to it says what it is to this ledger. What it follows and links to may be missing here. Throws `Forged` if the ref isn't that of what the event says.
include :: Entry -> Transaction RW ()
include entry = step \steps -> steps.include entry

-- | Points the mark at the event, wherever it pointed before. A second mark on an event is a fork: what is appended to each is a branch of its own.
mark :: Mark -> Ref -> Transaction RW ()
mark name ref = step \steps -> steps.mark name ref

-- | What the mark points at, if there is such a mark. It is where the mark is now, after `at` too.
lookup :: Mark -> Transaction mode (Maybe Ref)
lookup name = step \steps -> steps.lookup name

-- | Every mark, and what it points at.
marks :: Transaction mode (Map Mark Ref)
marks = step \steps -> steps.marks

-- | The event with the ref. Throws `UnknownRef` if there is none.
get :: Ref -> Transaction mode Entry
get ref = step \steps -> steps.get ref

-- | The events that meet the condition, in the order they arrived, of the whole ledger unless `at` said otherwise before.
query :: Where -> Transaction mode [Entry]
query condition = step \steps -> steps.query condition

-- | Has the queries after it see the ledger as of the event: that event and the ones before it on its branch. What they give then never changes.
at :: Ref -> Transaction RO ()
at = between Nothing

-- | `at` the second ref, without the first event and those before it.
between :: Maybe Ref -> Ref -> Transaction RO ()
between start end = step \steps -> steps.look (Between start end)

-- | Gives up on this run, undoing what it did, and runs the transaction again once something is written to the ledger, by any process.
retry :: Transaction mode a
retry = step \_ -> throwIO Waiting
