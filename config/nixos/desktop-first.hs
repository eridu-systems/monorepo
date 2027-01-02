-- | @desktop-first USER COMPOSITOR@: stops the other users' programs that compute on the graphics card while they hold up USER's compositor, until it has drawn little for a second.
--
-- The card doesn't do this itself: a context's priority only orders what waits for the same queue, and compute has queues of its own. Most programs do the desktop no harm, those with long shaders a lot.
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
            let screens = processes (== owner) >>= filterM (fmap (== ByteString.pack compositor <> "\n") . contents . (</> "comm") . directory)
                users = Map.mapMaybe id . Map.fromList <$> (processes (/= owner) >>= traverse (\process -> (process,) <$> computed process))
            -- one that was killed leaves them stopped
            before <- users
            traverse_ (send sigCONT) (Map.keys before)
            stopped <- newIORef Set.empty
            watch screens users stopped before (Running []) `finally` settle stopped Set.empty
        _ -> die "usage: desktop-first USER COMPOSITOR"

watch :: IO [ProcessID] -> IO (Map ProcessID Use) -> IORef (Set ProcessID) -> Map ProcessID Use -> Desktop -> IO ()
watch screens users stopped before desktop = do
    now <- users
    held <- readIORef stopped
    let working = Map.keysSet (Map.filterWithKey (\process use -> process `Set.member` held || busy (Map.lookup process before) use) now)
    if Set.null working
        then threadDelay 1_000_000 >> watch screens users stopped now (Running [])
        else do
            files <- concat <$> (screens >>= traverse (fmap cards . targets))
            drawn <- engines "gfx" files
            let poll (earlier, seen) _ = do
                    threadDelay 5_000
                    later <- engines "gfx" files
                    let next = after (sum (Map.intersectionWith (\new old -> max 0 (new - old)) later earlier)) seen
                    settle stopped case next of
                        Running _ -> Set.empty
                        Stopped{} -> working
                    pure (later, next)
            (_, next) <- foldM poll (drawn, desktop) [1 .. second]
            watch screens users stopped now next

-- | Has these programs stopped, and no others.
settle :: IORef (Set ProcessID) -> Set ProcessID -> IO ()
settle stopped wanted = do
    already <- readIORef stopped
    writeIORef stopped wanted
    traverse_ (send sigCONT) (already Set.\\ wanted)
    traverse_ (send sigSTOP) (wanted Set.\\ already)

send :: Signal -> ProcessID -> IO ()
send signal process = orGone () (signalProcess signal process)

-- | What the others' programs do, with the nanoseconds that the compositor drew in each of the last polls, newest first. They are stopped for so many polls, and it has drawn little for so many.
data Desktop = Running [Integer] | Stopped {polls :: [Integer], since :: Int, quiet :: Int}

-- | A wallpaper or a clock that moves draws in up to 3 of 20 polls, and a window that scrolls at 60 Hz in 6 or more. Together these take the card 1 ms, and far longer if something is in their way.
--
-- What is stopped tries again after ten seconds, as something on the desktop may move all day.
after :: Integer -> Desktop -> Desktop
after drawn = \case
    Running polls
        | often (next polls) && sum (next polls) > 5_000_000 -> Stopped{polls = next polls, since = 0, quiet = 0}
        | otherwise -> Running (next polls)
    Stopped{polls, since, quiet}
        | quiet >= second || since >= 10 * second -> Running []
        | otherwise -> Stopped{polls = next polls, since = since + 1, quiet = if often (next polls) then 0 else quiet + 1}
  where
    next polls = take 20 (drawn : polls)
    often polls = length (filter (> 0) polls) >= 6

-- | The polls in a second.
second :: Int
second = 200

-- | The nanoseconds that a program has computed on the card, which the kernel doesn't tell of ROCm's.
data Use = ROCm | Nanoseconds Integer

-- | Whether it computed for a twentieth of the second since. Programs that draw compute a little too.
busy :: Maybe Use -> Use -> Bool
busy before = \case
    ROCm -> True
    Nanoseconds now | Just (Nanoseconds earlier) <- before -> now - earlier > 50_000_000
    Nanoseconds _ -> False

computed :: ProcessID -> IO (Maybe Use)
computed process = do
    opened <- targets process
    if any ((== "/dev/kfd") . snd) opened
        then pure (Just ROCm)
        else case cards opened of
            [] -> pure Nothing
            infos -> Just . Nanoseconds . sum <$> engines "compute" infos

processes :: (UserID -> Bool) -> IO [ProcessID]
processes whose = filterM (orGone False . fmap (whose . fileOwner) . getFileStatus . directory) . mapMaybe readMaybe =<< listDirectory "/proc"

directory :: ProcessID -> FilePath
directory process = "/proc" </> show process

-- | The open files of the process: where the kernel tells of each, and which it is.
targets :: ProcessID -> IO [(FilePath, FilePath)]
targets process = do
    files <- orGone [] (listDirectory (directory process </> "fd"))
    traverse (\file -> (directory process </> "fdinfo" </> file,) <$> orGone "" (getSymbolicLinkTarget (directory process </> "fd" </> file))) files

-- | The nanoseconds that each client of the card had this engine.
engines :: ByteString -> [FilePath] -> IO (Map ByteString Integer)
engines name files = Map.fromList . map (\text -> (field "drm-client-id" text, maybe 0 fst (ByteString.readInteger (field ("drm-engine-" <> name) text)))) <$> traverse contents files

field :: ByteString -> ByteString -> ByteString
field name text = mconcat [ByteString.strip (ByteString.drop 1 value) | (key, value) <- map (ByteString.break (== ':')) (ByteString.lines text), key == name]

contents :: FilePath -> IO ByteString
contents = orGone "" . ByteString.readFile

-- | The other value if the process has ended.
orGone :: a -> IO a -> IO a
orGone other action = fromRight other <$> try @IOException action

-- | Those of a process's files that are the card.
cards :: [(FilePath, FilePath)] -> [FilePath]
cards opened = [info | (info, target) <- opened, "/dev/dri/" `isPrefixOf` target]
