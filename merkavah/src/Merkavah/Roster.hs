-- | The agents of a ledger, and which of them run.
module Merkavah.Roster (Listed (..), roster, enlist, claim) where

import Control.Applicative ((<|>))
import Control.Monad (filterM, join, void, when)
import Data.List (nub, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe, maybeToList)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Kushim (Entry (..), Ledger, Mark (..))
import Kushim qualified
import Merkavah.Event (known, newEvent, timeOf, timed)
import Merkavah.Moment (Moment, now)
import Merkavah.Standing (Standing (..), standing)
import System.Directory (getCurrentDirectory)
import System.IO.Error (catchIOError)
import System.Posix.Process (getProcessID)

-- | An agent, the directory of its process, whether that runs, what the agent is at, and when something last happened.
data Listed = Listed {name :: Text, directory :: Maybe FilePath, runs :: Bool, standing :: Maybe Standing, at :: Maybe Moment}
    deriving (Eq, Show)

-- | The agents of the ledger, newest first, but for forks that have ended and those that closed before anything was said.
roster :: Ledger -> IO [Listed]
roster ledger = do
    (starts, stands) <- Kushim.transact ledger do
        marks <- Kushim.marks
        -- a reader's mark is no branch
        let branches = Map.filterWithKey (\mark _ -> not (Text.elem '/' mark.name)) marks
        starts <- traverse Kushim.get (Map.mapMaybeWithKey (\branch _ -> Map.lookup (startMark branch) marks) branches)
        stands <- traverse (standing (\name -> Map.member (Mark name) branches)) branches
        pure (starts, stands)
    running <- Map.map (not . null) <$> traverse (filterM isRunning . processesOf) starts
    pure (sortOn (Down . (.at)) (mapMaybe (listed starts stands running) (Map.toList stands)))

listed :: Map Mark Entry -> Map Mark (Maybe Standing) -> Map Mark Bool -> (Mark, Maybe Standing) -> Maybe Listed
listed starts stands running (branch, stands')
    | isJust stands' || runs = Just Listed{name = branch.name, directory = Text.unpack <$> (start >>= known "directory"), runs, standing = stands', at = max (stands' >>= (.at)) (Map.lookup branch starts >>= timeOf)}
    | otherwise = Nothing
  where
    host = hostOf branch
    start = host >>= (`Map.lookup` starts)
    runs = or (host >>= (`Map.lookup` running))
    -- a fork runs in the process of its original
    hostOf one = (one <$ Map.lookup one starts) <|> (join (Map.lookup one stands) >>= (.original) >>= hostOf . Mark)

-- | Keeps on the ledger that this process runs the agent on the branch.
enlist :: Ledger -> Mark -> IO ()
enlist ledger branch = do
    own <- getProcessID >>= processOf . Text.show
    directory <- getCurrentDirectory
    at <- now
    before <- Kushim.transact ledger (Kushim.lookup (startMark branch) >>= traverse Kushim.get)
    -- two may run the same branch
    others <- filterM isRunning (foldMap processesOf before)
    void $ Kushim.transact ledger do
        start <- Kushim.append Nothing (newEvent ".started-in" (("directory", Text.pack directory) : timed at) (Text.unlines (nub (maybeToList own <> others))))
        Kushim.mark (startMark branch) start

-- | Whether this process is the one that the mark stands for, which it becomes if the last one has ended.
claim :: Ledger -> Mark -> IO Bool
claim ledger mark = do
    own <- maybeToList <$> (getProcessID >>= processOf . Text.show)
    before <- Kushim.transact ledger (Kushim.lookup mark >>= traverse Kushim.get)
    others <- filterM isRunning (filter (`notElem` own) (foldMap processesOf before))
    if null others
        then Kushim.transact ledger do
            still <- (== fmap (.ref) before) <$> Kushim.lookup mark
            still <$ when (still && fmap processesOf before /= Just own) (Kushim.append Nothing (newEvent ".claimed" [] (Text.unlines own)) >>= Kushim.mark mark)
        else pure False

startMark :: Mark -> Mark
startMark branch = Mark (branch.name <> "/process")

processesOf :: Entry -> [Text]
processesOf start = Text.lines start.event.text

-- | Whether a process that 'processOf' gave still runs.
isRunning :: Text -> IO Bool
isRunning process = case Text.words process of
    pid : _ -> (== Just process) <$> processOf pid
    [] -> pure False

-- | The process with this ID, if it runs, as no other is ever written: the ID, when it started, and the boot that this counts from.
processOf :: Text -> IO (Maybe Text)
processOf pid = reading `catchIOError` \_ -> pure Nothing
  where
    reading = do
        stat <- Text.IO.readFile ("/proc/" <> Text.unpack pid <> "/stat")
        boot <- Text.IO.readFile "/proc/sys/kernel/random/boot_id"
        -- the program's name before the last parenthesis can have anything in it
        pure case Text.words (snd (Text.breakOnEnd ")" stat)) of
            state : later | state `notElem` ["Z", "X"], started : _ <- drop 18 later -> Just (Text.unwords [pid, started, Text.strip boot])
            _ -> Nothing
