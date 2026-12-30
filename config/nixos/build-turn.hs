-- | @build-turn QUEUE FREE SIZE [MIB [RANK]]@: returns when a heavy build that takes so much memory (SIZE if it isn't said) may start. Says that it waits, and at the end for how long.
--
-- They go one after the other, the lowest rank first (0 to 9, and 9 if it isn't said), then in the order they came. Each waits for the memory it needs beside what the last ones started will still take, and for threads, of which it needs the fewer the longer nothing has started.
--
-- Who waits holds a lock on a file in QUEUE, so one that dies is passed over. @QUEUE/starts@ has the time and the size of the last starts, for who holds its lock.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (catch, throwIO)
import Control.Monad (when)
import Data.ByteString.Char8 qualified as ByteString
import Data.Char (isDigit)
import Data.List (sort)
import Data.Maybe (isNothing)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Foreign.C (CInt (..), throwErrnoIfMinus1Retry_)
import GHC.Clock (getMonotonicTime)
import GHC.Conc (getNumProcessors)
import GHC.IO.FD (FD (..))
import GHC.IO.Handle.FD (handleToFd)
import System.Directory (listDirectory, removeFile, renameFile)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO
import System.IO.Error (isDoesNotExistError)
import System.Posix.Process (getProcessID)
import System.Process (readProcess)

-- | One that started: when, in seconds, and the MiB that it was to take.
data Start = Start {time :: Double, size :: Double}

main :: IO ()
main =
    getArgs >>= \case
        [queue, free, size] -> waitForTurn queue free (read size) "9"
        [queue, free, _, size] -> waitForTurn queue free (read size) "9"
        [queue, free, _, size, rank] -> waitForTurn queue free (read size) rank
        _ -> die "usage: build-turn [MIB [RANK]]"

waitForTurn :: FilePath -> FilePath -> Double -> String -> IO ()
waitForTurn queue free size rank = do
    arrived <- getMonotonicTime
    now <- getPOSIXTime
    process <- getProcessID
    let mine = rank <> "-" <> show (floor (now * 1e9) :: Integer) <> "-" <> show process
        hidden = queue </> ('.' : mine)
        started = do
            end <- getMonotonicTime
            say ("waited " <> show (round (end - arrived) :: Int) <> " s")
        again = threadDelay 1_000_000 >> tryToStart queue free size mine >>= maybe started (const again)
    withFile hidden ReadWriteMode \place -> do
        lock place
        -- others see it once it is locked
        renameFile hidden (queue </> mine)
        tryToStart queue free size mine >>= mapM_ \lack -> say ("waiting for " <> lack) >> again
  where
    say text = hPutStrLn stderr ("build-turn: " <> text)

-- | What it waits for, or nothing once it has started.
tryToStart :: FilePath -> FilePath -> Double -> FilePath -> IO (Maybe String)
tryToStart queue free size mine = withFile (queue </> "starts") ReadWriteMode \file -> do
    lock file
    next <- isNext queue mine
    if not next
        then pure (Just "the heavy builds before this one")
        else do
            now <- realToFrac <$> getPOSIXTime
            written <- ByteString.hGet file . fromInteger =<< hFileSize file
            let starts = [start | [time, taken] <- map words (lines (ByteString.unpack written)), let start = Start (read time) (read taken), now >= start.time, now - start.time < settled]
            lack <- lacking free size now starts
            when (isNothing lack) do
                hSeek file AbsoluteSeek 0
                hSetFileSize file 0
                hPutStr file (unlines [show start.time <> " " <> show start.size | start <- starts <> [Start now size]])
                leave queue mine
            pure lack

-- | What there isn't enough of, if anything.
lacking :: FilePath -> Double -> Double -> [Start] -> IO (Maybe String)
lacking free size now starts = do
    available <- (/ 1024) . read <$> readProcess free [] ""
    load <- read . takeWhile (/= ' ') <$> readFile "/proc/loadavg"
    processors <- fromIntegral <$> getNumProcessors
    let unsettled = [(1 - (now - start.time) / settled, start.size) | start <- starts]
        burdened = load + sum [part * threadsEach | (part, _) <- unsettled]
        since = now - maximum (0 : [start.time | start <- starts])
    pure
        if
            | available < size + sum [part * taken | (part, taken) <- unsettled] -> Just ("memory, " <> show (floor available :: Int) <> " MiB is free")
            | burdened > processors * (1.5 + since / settled) -> Just ("threads, the load is " <> show (round burdened :: Int))
            | otherwise -> Nothing

isNext :: FilePath -> FilePath -> IO Bool
isNext queue mine = go . sort . filter (\name -> all isDigit (take 1 name) && name < mine) =<< listDirectory queue
  where
    go [] = pure True
    go (name : later) =
        waits (queue </> name) >>= \case
            True -> pure False
            False -> leave queue name >> go later

-- | Whether the place is still someone's.
waits :: FilePath -> IO Bool
waits place = withFile place ReadMode (\file -> (== -1) <$> flockFor file (1 + 4)) `orIfGone` False

-- | Waits until nobody else has a lock on the file, and has one until it is closed.
lock :: Handle -> IO ()
lock file = throwErrnoIfMinus1Retry_ "flock" (flockFor file 2)

-- | With LOCK_SH 1, LOCK_EX 2 and LOCK_NB 4. The locks of "GHC.IO.Handle.Lock" are of another kind, which flock(1) doesn't see.
flockFor :: Handle -> CInt -> IO CInt
flockFor file operation = handleToFd file >>= \descriptor -> flock (fdFD descriptor) operation

foreign import ccall "flock" flock :: CInt -> CInt -> IO CInt

leave :: FilePath -> FilePath -> IO ()
leave queue name = removeFile (queue </> name) `orIfGone` ()

orIfGone :: IO a -> a -> IO a
orIfGone action fallback = action `catch` \problem -> if isDoesNotExistError problem then pure fallback else throwIO problem

-- | What a build has taken and burdened so many seconds after its start shows in the free memory and the load.
settled :: Double
settled = 90

threadsEach :: Double
threadsEach = 4
