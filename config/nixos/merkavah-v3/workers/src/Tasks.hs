-- | Tasks on the message board: things to do that anyone can write there, each of which gets a worker of its own once there's room for one ("Tasks.Running"), and what came of them.
--
-- What becomes of a task are events that name it, on the one branch 'board', and the last of them says how it stands.
module Tasks (
    task,
    taskAfter,
    tasks,
    answerTask,
    dropTask,
    hearing,

    -- * What is on the board
    board,
    Task (..),
    Standing (..),
    tasksIn,
    workedOn,
    hindering,
    stateOf,
    isNew,
    taskEvent,
    saidOf,
    silentOf,
    silentSince,
    opening,
    hearingFrom,
) where

import Control.Exception (Exception (displayException), Handler (..), IOException, catches)
import Control.Monad (forever, void)
import Data.Foldable (for_)
import Data.List (elemIndex, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Facetious (ConnectionFailure)
import Haskcord qualified
import Kushim (Entry (..), Event (..), Ledger, Mark (..), Ref, ofKind, refsIn, written)
import Kushim qualified
import Merkavah.Agent
import Merkavah.Attachment (embedded)
import Merkavah.Channel.Internal (post)
import Merkavah.Event
import Merkavah.Me (Me (..), asMe)
import Merkavah.Moment (Moment, exactly, fromExactly, now, shown, sleep)
import Merkavah.Run (withOwnLedger)
import Merkavah.Session (current)
import Merkavah.Word (has, word)
import System.IO (hPutStrLn, stderr)
import Tasks.Files (carry, whole)

-- | The branch of the message board that they are on.
board :: Mark
board = "tasks"

-- | A task as it stands, with the last that was said of it, what its worker has yet to be told, in order, beginning with the task itself, and what was said of its worker, if that is silent or held back.
data Task = Task {ref :: Ref, by :: Text, text :: Text, after :: [Ref], standing :: Standing, latest :: Entry, untold :: [Entry], silent :: Maybe Entry}
    deriving (Eq, Show)

data Standing
    = -- | It has something to do that no worker knows of, which is what 'untold' says.
      Waiting
    | Begun
    | -- | Its worker asked something.
      Asking
    | Done
    | Dropped
    deriving (Eq, Show)

-- | Every task that there was, oldest first, from the events of the branch in order.
tasksIn :: [Entry] -> [Task]
tasksIn entries = mapMaybe ((`Map.lookup` foldl' heard mempty entries) . (.ref)) (filter ((== "task") . (.event.kind)) entries)

heard :: Map Ref Task -> Entry -> Map Ref Task
heard earlier entry = case entry.event.kind of
    "task" -> Map.insert entry.ref Task{ref = entry.ref, by = fromMaybe "" (known "by" entry), text = entry.event.text, after = foldMap refsIn (known "after" entry), standing = Waiting, latest = entry, untold = [entry], silent = Nothing} earlier
    kind | Just about <- linked "task" entry -> Map.adjust (becoming kind) about earlier
    _ -> earlier
  where
    becoming kind it = case kind of
        "silent" -> it{silent = Just entry}
        "held" -> it{silent = Just entry}
        "resumed" -> it{silent = Nothing}
        _ -> maybe it (\standing -> it{standing, latest = entry, untold = untoldAfter kind it.untold, silent = Nothing}) (lookup kind standings)
    untoldAfter kind before = case kind of
        "told" -> before <> [entry]
        "begun" -> []
        _ -> before
    standings = [("told", Waiting), ("begun", Begun), ("asked", Asking), ("done", Done), ("dropped", Dropped)]

-- | Those that a worker is on, in the order in which they first began.
workedOn :: [Entry] -> [Task]
workedOn entries = sortOn (\it -> elemIndex it.ref begun) (filter ((== Begun) . (.standing)) (tasksIn entries))
  where
    begun = mapMaybe (linked "task") (filter ((== "begun") . (.event.kind)) entries)

taskEvent :: Text -> [Ref] -> Moment -> Text -> Event
taskEvent by after at = newEvent "task" ([("by", by)] <> [("after", Text.unwords (map written after)) | not (null after)] <> timed at)

-- | What is said of a task: @told@, @begun@, @asked@, @done@ or @dropped@, or @resumed@ of one whose worker was silent or held back.
saidOf :: Text -> Task -> Text -> Moment -> Text -> Event
saidOf kind it by at = newEvent kind ([("task", written it.ref), ("by", by)] <> timed at)

-- | That the task's worker is @silent@ or @held@ since then, and what it waits for.
silentOf :: Text -> Moment -> Text -> Task -> Moment -> Event
silentOf kind since awaited it at = newEvent kind ([("task", written it.ref), ("since", exactly since)] <> timed at) awaited

silentSince :: Task -> Maybe Moment
silentSince it = it.silent >>= known "since" >>= fromExactly

-- | Something to do, for a new agent on mattock that knows nothing but the text, once there is room for it. You are told what came of it, or what it asks. A file in it, `![the goat](goat.png)` or by its ref, goes along.
task :: Text -> IO ()
task = taskAfter []

-- | The same, once those tasks are done: each by its name or by some words of it.
taskAfter :: [Text] -> Text -> IO ()
taskAfter names text = onBoard \own at say all' -> do
    after <- traverse (called all') names
    ref <- say (taskEvent own (map (.ref) after) at) text
    Text.IO.putStrLn ("It is " <> word ref <> ".")

-- | Says something to a task's worker, which goes on from where it was: an answer, or what is still to do. One that hasn't begun hears it after the task itself. The task is given by its name or by some words of it.
answerTask :: Text -> Text -> IO ()
answerTask = changed "told"

-- | Gives a task up, by its name or by some words of it. If a worker is on it, that is stopped.
dropTask :: Text -> IO ()
dropTask name = changed "dropped" name ""

changed :: Text -> Text -> Text -> IO ()
changed kind name text = onBoard \own at say all' -> do
    it <- called all' name
    void (say (saidOf kind it own at) text)

-- | Gives the action the agent's name, the time, what puts a text on the board as an event, with the files in it, and the tasks there.
onBoard :: (Text -> Moment -> ((Text -> Event) -> Text -> IO Ref) -> [Task] -> IO a) -> IO a
onBoard action =
    current >>= \me -> asMe me \ledger Mark{name = own} -> do
        at <- now
        withOwnLedger "@board" \shared -> do
            let say event text = embedded me.fileAt ledger text >>= whole ledger >>= \it -> post shared ledger (event it) (Kushim.extend board)
            onBranch shared board (Kushim.query mempty) >>= action own at say . tasksIn

-- | The newest task that has this name, or these words in it.
called :: [Task] -> Text -> IO Task
called all' name = case [it | it <- reverse all', word it.ref == name] <> [it | it <- reverse all', has name it.text] of
    it : _ -> pure it
    [] -> ioError (userError ("there is no task with " <> show name))

-- | Prints the tasks that aren't done: which wait, which are worked on, whose worker is silent, and which ask something.
tasks :: IO ()
tasks = onBoard \_ _ _ all' -> mapM_ (Text.IO.putStrLn . line all') (filter ((`notElem` [Done, Dropped]) . (.standing)) all')
  where
    line all' it = Text.unwords [word it.ref, "by", it.by, stateOf all' it] <> ": " <> opening it.text

-- | How the task stands, in words, among all of them.
stateOf :: [Task] -> Task -> Text
stateOf all' it = case it.standing of
    Waiting | names@(_ : _) <- word <$> hindering all' it -> "waits for " <> Text.intercalate " and " names
    Waiting -> "waits for room"
    Asking -> "asks " <> Text.show (opening it.latest.event.text)
    _ -> case it.silent of
        Just entry -> (if entry.event.kind == "held" then "waits for " <> entry.event.text else "silent") <> foldMap ((" since " <>) . Text.takeEnd 5 . shown) (silentSince it)
        Nothing -> "is worked on"

-- | What has to be done before the task can begin, and isn't.
hindering :: [Task] -> Task -> [Ref]
hindering all' it = [other.ref | other <- all', other.ref `elem` it.after, other.standing `notElem` [Done, Dropped]]

-- | Whether no worker has begun it yet.
isNew :: Task -> Bool
isNew it = it.ref `elem` map (.ref) it.untold

opening :: Text -> Text
opening text = let line = Text.unwords (Text.words (Haskcord.inWords text)) in if Text.length line > 100 then Text.stripEnd (Text.take 100 line) <> "…" else line

-- | Tells the agent what came of the tasks that it wrote, what they ask, or that their worker is silent, and wakes it.
hearing :: Mark -> Agent
hearing branch = Agent \ledger -> forever do
    let heard' = withOwnLedger "@board" \shared -> let Agent start = hearingFrom shared branch in start ledger
    heard' `catches` [Handler \(why :: IOException) -> say why, Handler \(why :: ConnectionFailure) -> say why, Handler \(why :: Kushim.LedgerError) -> say why]
    sleep 60
  where
    say why = hPutStrLn stderr ("the board: " <> displayException why)

-- | 'hearing' from this board.
hearingFrom :: Ledger -> Mark -> Agent
hearingFrom shared branch = Agent \ledger -> forever do
    unheard <-
        onBranch ledger branch (mapMaybe (linked ".name") <$> Kushim.query (ofKind "task")) >>= \old -> Kushim.transact shared do
            Kushim.lookup board >>= maybe Kushim.retry Kushim.at
            new <- filter (\(_, _, entry) -> entry.ref `notElem` old) . concatMap news . filter ((== branch.name) . (.by)) . tasksIn <$> Kushim.query mempty
            if null new then Kushim.retry else pure new
    for_ unheard \(it, how, entry) -> do
        carry shared ledger entry.event.text
        Kushim.transact ledger do
            event <- Kushim.extend branch (newEvent "task" ([("task", word it.ref), ("about", opening it.text), how, (".name", written entry.ref)] <> foldMap timed (timeOf entry)) entry.event.text)
            Kushim.extend branch (woken event)
  where
    news it =
        [(it, ("done", "yes"), it.latest) | it.standing == Done]
            <> [(it, ("asks", "yes"), it.latest) | it.standing == Asking]
            <> [(it, ("silent-since", shown since), entry) | Just entry <- [it.silent], entry.event.kind == "silent", Just since <- [silentSince it]]
