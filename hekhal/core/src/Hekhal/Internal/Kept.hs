-- | Windows in hekhal's own ledger. A window is two branches there: its steps, and how it is by now, which is where in its steps it is and what people have changed of its pages' states. So a fork of a window is a second pair of marks at the same places.
module Hekhal.Internal.Kept (
    withWindow,
) where

import Control.Concurrent.MVar (modifyMVar, modifyMVar_, newMVar)
import Control.Exception (Exception, bracket, catch, evaluate, throw, throwIO, try)
import Control.Monad (filterM, foldM)
import Data.Aeson (FromJSON, ToJSON, Value, decodeStrictText)
import Data.Aeson.Text (encodeToLazyText)
import Data.Foldable (for_, traverse_)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Time (UTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import GHC.Generics (Generic)
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hLock, hTryLock)
import Hekhal.Internal.State (Edit (..), Path, View, seen)
import Hekhal.Internal.Steps
import Kushim (Entry (..), Event (..), Mark (..), Mode (..), Ref (..), Transaction)
import Kushim qualified
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (AppendMode), hClose, openFile)
import System.IO.Error (isAlreadyInUseError)

-- | The step that a window is at and what it shows, with what people have changed of its pages' states: all of that, or what is new since the last one.
data Now = Now {at :: UTCTime, sight :: Sight, states :: [Seen], isWhole, isOpen :: Bool}
    deriving (Generic, ToJSON, FromJSON)

data Seen = Seen {page :: Link, path :: Path, value :: Maybe Value}
    deriving (Generic, ToJSON, FromJSON)

-- | What came in the world of something that was asked for in a step before.
data Linked = Linked {at :: UTCTime, page :: Link, name :: Text}
    deriving (Generic, ToJSON, FromJSON)

-- | A value of these types is the body of an event, as JSON.
saying :: (ToJSON value) => Text -> [(Text, Text)] -> value -> Event
saying kind fields value = Event{kind, header = Map.fromList fields, body = Kushim.Text (Lazy.toStrict (encodeToLazyText value))}

-- | What an event says that isn't as this version of hekhal has it.
newtype Unreadable = Unreadable Ref
    deriving stock (Show)
    deriving anyclass (Exception)

-- | The body of the event, which throws 'Unreadable' in whoever looks at it if it is of another form.
valueOf :: forall value. (FromJSON value) => Entry -> value
valueOf entry = fromMaybe (throw (Unreadable entry.ref)) (decodeStrictText entry.event.text)

-- | The step that a window is at, by the event that says how it is.
hereIn :: Entry -> Ref
hereIn entry = fromMaybe (throw (Unreadable entry.ref)) (Map.lookup "here" entry.event.header >>= listToMaybe . Kushim.refsIn)

stepsOf, nowOf :: Text -> Mark
stepsOf window = Mark (window <> "/steps")
nowOf window = Mark (window <> "/now")

-- | What the ledger has of a window: the step that it is at and those before it, the nearest first, those after it, and how many times what is new was written since all was. What it doesn't have yet is waiting.
data Known = Known {behind, ahead :: [Ref], changes :: Map Link View, shown :: Maybe Sight, written :: Int, waiting :: [Act]}

-- | A window that is kept in the directory: one that was left open by a crash, or the one that was closed last if no other is open. Else it is a new one, with the past of the one that was used last.
withWindow :: FilePath -> (Keeper -> IO a) -> IO a
withWindow directory action = do
    createDirectoryIfMissing True (directory </> "windows")
    Kushim.withLedger (directory </> "ledger.db") \ledger -> bracket (choosing directory ledger) (\(held, _, _) -> hClose held) \(_, window, was) -> do
        known <- newMVar (maybe (Known [] [] Map.empty Nothing 0 []) fst was)
        let write now = do
                at <- getCurrentTime
                modifyMVar_ known (Kushim.transact ledger . now at)
        write \at -> said window at True []
        result <-
            action
                Keeper
                    { kept = snd <$> was
                    , older = modifyMVar known \there -> do
                        earlier <- maybe (pure []) (Kushim.transact ledger . before) (listToMaybe (reverse there.behind))
                        pure (there{behind = there.behind <> map (.ref) earlier}, map valueOf earlier)
                    , keep = \isWhole acts sight stateOf -> do
                        modifyMVar_ known \there -> pure there{waiting = there.waiting <> acts}
                        write \at there -> do
                            after <- foldM (acted window at) there{waiting = [], shown = Just sight} there.waiting
                            let changes = foldl' (touched stateOf) (if isWhole then Map.mapWithKey (\page view -> maybe view (\value -> Map.mapWithKey (\path _ -> value path) view) (stateOf page)) there.changes else there.changes) there.waiting
                                new = [one | one <- statesOf changes, (Map.lookup one.path =<< Map.lookup one.page there.changes) /= Just one.value]
                            if null there.waiting && null new && there.shown == Just sight then pure there else said window at True new after{changes}
                    }
        result <$ write (\at -> said window at False [])

-- | The window that it is to be, held as long as it is open, and how that was left.
choosing :: FilePath -> Kushim.Ledger -> IO (Handle, Text, Maybe (Known, Kept))
choosing directory ledger = bracket (lock "choosing") hClose \choice -> do
    hLock choice ExclusiveLock
    marks <- Kushim.transact ledger Kushim.marks
    windows <- sortOn (\(_, _, now) -> Down now.at) . catMaybes <$> traverse (\(name, ref) -> fmap (name,ref,) <$> readable (valueOf @Now <$> Kushim.get ref)) [(name, ref) | (mark, ref) <- Map.toList marks, Just name <- [Text.stripSuffix "/now" mark.name]]
    free <- filterM (\(name, _, _) -> isFree name) windows
    new <- Text.pack . iso8601Show <$> getCurrentTime
    let latest = take 1 windows
        again = [window | window@(_, _, now) <- free, now.isOpen] <> (if length free == length windows then latest else [])
    (window, was) <- tried new ([(name, window) | window@(name, _, _) <- again] <> map (new,) latest)
    held <- lock window
    hLock held ExclusiveLock
    pure (held, window, was)
  where
    lock name = openFile (directory </> "windows" </> Text.unpack name) AppendMode
    -- this process can't even open what another window of its own holds
    isFree window = bracket (lock window) hClose (`hTryLock` ExclusiveLock) `catch` \failure -> if isAlreadyInUseError failure then pure False else throwIO failure
    tried new = \case
        [] -> pure (new, Nothing)
        (window, (name, ref, _)) : others ->
            readable (windowOf name ref) >>= \case
                Nothing -> tried new others
                Just was | window == name -> pure (window, Just was)
                Just (known, kept) -> do
                    Kushim.transact ledger (Kushim.mark (nowOf window) ref >> traverse_ (Kushim.mark (stepsOf window)) (listToMaybe known.behind))
                    pure (window, Just (known{ahead = []}, kept{isNew = True}))
    -- what another version of hekhal wrote and this one can't read is as if it weren't there, and stays
    readable :: Transaction RO a -> IO (Maybe a)
    readable reading = either (\(_ :: Unreadable) -> Nothing) Just <$> try (Kushim.transact ledger reading >>= evaluate)

-- | A window as the event says that it is, which throws if it is at no step that can be read.
windowOf :: Text -> Ref -> Transaction RO (Known, Kept)
windowOf window end = do
    end' <- Kushim.get end
    -- what can't be read is to be found here
    let !now = valueOf end' :: Now
        !at' = hereIn end'
    Kushim.at end
    whole <- Kushim.query (Kushim.newest 1 (Kushim.field "whole" "yes"))
    since <- Kushim.query (foldMap (Kushim.since . (.ref)) whole)
    !here <- valueOf <$> Kushim.get at'
    past <- before at'
    Kushim.lookup (stepsOf window) >>= traverse_ Kushim.at
    future <- Kushim.query (Kushim.since at')
    let !pastSteps = strictly past
        !futureSteps = strictly future
        !changes = foldl' (\known one -> Map.insertWith (\_ -> seen one.path one.value) one.page (Map.singleton one.path one.value) known) Map.empty (concatMap ((.states) . valueOf @Now) (whole <> since))
        Step{at, edits, asks} = here
    pure
        ( Known{behind = at' : map (.ref) past, ahead = map (.ref) future, changes, shown = Just now.sight, written = length since, waiting = []}
        , Kept{steps = Steps{here = Step{at, sight = now.sight, edits, asks}, past = pastSteps, future = futureSteps}, views = changes, since = now.at, isNew = False}
        )
  where
    strictly entries = let steps = map valueOf entries in foldr seq steps steps

-- | The steps before one, the nearest first.
before :: Ref -> Transaction RO [Entry]
before ref = Kushim.get ref >>= maybe (pure []) (\parent -> Kushim.at parent >> reverse <$> Kushim.query (Kushim.newest 1000 mempty)) . (.parent)

acted :: Text -> UTCTime -> Known -> Act -> Transaction RW Known
acted window at known = \case
    Took step -> do
        -- the future that this isn't stays as a branch of its own
        for_ (listToMaybe known.ahead) \first@(Ref hash) -> do
            Kushim.mark (Mark (window <> "/steps/" <> hash)) (last (first : known.ahead))
            traverse_ (Kushim.mark (stepsOf window)) (listToMaybe known.behind)
        here <- Kushim.extend (stepsOf window) (saying "step" [] step)
        pure known{behind = here : known.behind, ahead = []}
    Back | here : earlier <- known.behind -> pure known{behind = earlier, ahead = here : known.ahead}
    On | here : later <- known.ahead -> pure known{behind = here : known.behind, ahead = later}
    Became page name -> known <$ Kushim.extend (stepsOf window) (saying "linked" [] Linked{at, page, name})
    _ -> pure known

-- | All of it is written again once that is little beside what was since the last time.
said :: Text -> UTCTime -> Bool -> [Seen] -> Known -> Transaction RW Known
said window at isOpen new known = case (known.behind, known.shown) of
    (here : _, Just sight) -> known{written = if isWhole then 0 else known.written + 1} <$ Kushim.extend (nowOf window) (saying "now" ([("here", Kushim.written here)] <> [("whole", "yes") | isWhole]) Now{at, sight, states = if isWhole then states else new, isWhole, isOpen})
    _ -> pure known
  where
    states = statesOf known.changes
    isWhole = known.written >= max 1000 (10 * length states)

statesOf :: Map Link View -> [Seen]
statesOf views = [Seen{page, path, value} | (page, view) <- Map.toList views, (path, value) <- Map.toList view]

-- | With what is by now where a step changed something, or asked for it.
touched :: (Link -> Maybe (Path -> Maybe Value)) -> Map Link View -> Act -> Map Link View
touched stateOf views act = foldl' (\known (page, path) -> maybe known (\value -> with page path (value path) known) (stateOf page)) views case act of
    Took step -> [(page, edit.path) | (page, edit) <- step.edits] <> step.asks
    Keeping page path -> [(page, path)]
    _ -> []
  where
    with page path value = Map.insertWith (\_ -> seen path value) page (Map.singleton path value)
