-- | @desktop-first USER COMPOSITOR@: stops the other users' programs that compute on the graphics card while USER's compositor draws more than now and then, until it has been calm for a second.
--
-- The card doesn't do this itself: a context's priority only orders what waits for the same queue, and compute has queues of its own.
module Main (main) where

import Control.Concurrent (myThreadId, threadDelay)
import Control.Exception (IOException, finally, throwTo, try)
import Control.Monad (filterM, foldM)
import Data.ByteString.Char8 (ByteString)
import Data.ByteString.Char8 qualified as ByteString
import Data.Either (fromRight)
import Data.Foldable (traverse_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import System.Directory (getSymbolicLinkTarget, listDirectory)
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitSuccess), die)
import System.FilePath ((</>))
import System.Posix.Files (fileOwner, getFileStatus)
import System.Posix.Signals (Handler (Catch), Signal, installHandler, sigCONT, sigSTOP, sigTERM, signalProcess)
import System.Posix.Types (ProcessID, UserID)
import System.Posix.User (getUserEntryForName, userID)
import Text.Read (readMaybe)

main :: IO ()
main =
    getArgs >>= \case
        [user, compositor] -> do
            owner <- userID <$> getUserEntryForName user
            self <- myThreadId
            _ <- installHandler sigTERM (Catch (throwTo self ExitSuccess)) Nothing
            let (hers, others) = (processes (== owner), processes (/= owner))
                screens = hers >>= filterM (fmap (== ByteString.pack compositor <> "\n") . contents . (</> "comm") . directory)
                jobs = Set.fromList <$> (others >>= filterM computes)
            -- one that was killed leaves them stopped
            jobs >>= traverse_ (send sigCONT)
            stopped <- newIORef Set.empty
            watch screens jobs stopped calm `finally` settle stopped Set.empty
        _ -> die "usage: desktop-first USER COMPOSITOR"

watch :: IO [ProcessID] -> IO (Set ProcessID) -> IORef (Set ProcessID) -> Desktop -> IO ()
watch screens jobs stopped desktop = do
    working <- jobs
    if Set.null working
        then threadDelay 1_000_000 >> watch screens jobs stopped calm
        else do
            files <- concat <$> (screens >>= traverse cards)
            drawn <- graphics files
            let poll (before, seen) _ = do
                    threadDelay 5_000
                    now <- graphics files
                    let next = after (now /= before) seen
                    settle stopped if next.quiet < second then working else Set.empty
                    pure (now, next)
            (_, later) <- foldM poll (drawn, desktop) [1 .. second]
            watch screens jobs stopped later

-- | Has these programs stopped, and no others.
settle :: IORef (Set ProcessID) -> Set ProcessID -> IO ()
settle stopped wanted = do
    already <- readIORef stopped
    writeIORef stopped wanted
    traverse_ (send sigCONT) (already Set.\\ wanted)
    traverse_ (send sigSTOP) (wanted Set.\\ already)

send :: Signal -> ProcessID -> IO ()
send signal process = orGone () (signalProcess signal process)

-- | Whether the last polls saw it draw, newest first, and how many polls ago it last drew more than now and then.
data Desktop = Desktop {polls :: [Bool], quiet :: Int}

calm :: Desktop
calm = Desktop{polls = [], quiet = second}

-- | A wallpaper or a clock that moves draws in up to 3 of 20 polls, and a window that scrolls at 60 Hz in 6 or more.
after :: Bool -> Desktop -> Desktop
after drew desktop = Desktop{polls, quiet = if length (filter id polls) >= 6 then 0 else desktop.quiet + 1}
  where
    polls = take 20 (drew : desktop.polls)

-- | The polls in a second.
second :: Int
second = 200

processes :: (UserID -> Bool) -> IO [ProcessID]
processes of_ = filterM (orGone False . fmap (of_ . fileOwner) . getFileStatus . directory) . mapMaybe readMaybe =<< listDirectory "/proc"

directory :: ProcessID -> FilePath
directory process = "/proc" </> show process

computes :: ProcessID -> IO Bool
computes process = do
    opened <- targets process
    used <- traverse (fmap (engine "compute") . contents) [info | (info, target) <- opened, "/dev/dri/" `isPrefixOf` target]
    pure (any ((== "/dev/kfd") . snd) opened || any (> 0) used)

-- | What the kernel says of each time the process has the card open.
cards :: ProcessID -> IO [FilePath]
cards process = map fst . filter (("/dev/dri/" `isPrefixOf`) . snd) <$> targets process

-- | The open files of the process: where the kernel tells of each, and which it is.
targets :: ProcessID -> IO [(FilePath, FilePath)]
targets process = do
    files <- orGone [] (listDirectory (directory process </> "fd"))
    traverse (\file -> (directory process </> "fdinfo" </> file,) <$> orGone "" (getSymbolicLinkTarget (directory process </> "fd" </> file))) files

-- | The nanoseconds of graphics of each client of the card.
graphics :: [FilePath] -> IO (Map ByteString Integer)
graphics files = Map.fromList . map (\text -> (field "drm-client-id" text, engine "gfx" text)) <$> traverse contents files

engine :: ByteString -> ByteString -> Integer
engine name = maybe 0 fst . ByteString.readInteger . field ("drm-engine-" <> name)

field :: ByteString -> ByteString -> ByteString
field name text = mconcat [ByteString.strip (ByteString.drop 1 value) | (key, value) <- map (ByteString.break (== ':')) (ByteString.lines text), key == name]

contents :: FilePath -> IO ByteString
contents = orGone "" . ByteString.readFile

-- | The other value if the process has ended.
orGone :: a -> IO a -> IO a
orGone other action = fromRight other <$> try @IOException action
