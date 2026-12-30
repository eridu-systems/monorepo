-- | How much memory the process has taken, and how much there is for it.
module Replumb.Internal.Memory (untilHalfIsTaken) where

import Control.Concurrent qualified as Concurrent
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import System.FilePath qualified as FilePath
import Text.Read qualified as Read

-- | Waits until the process has taken half of what was left for it when it began to wait, and says how many bytes that is. It waits for ever where the system doesn't tell.
untilHalfIsTaken :: IO Integer
untilHalfIsTaken = do
    before <- taken
    there <- available
    let wait = do
            Concurrent.threadDelay 100_000
            more <- subtract before <$> taken
            if 2 * more > there - before then pure more else wait
    if there > 0 then wait else Monad.forever (Concurrent.threadDelay maxBound)

-- | In memory and in swap.
taken :: IO Integer
taken = (\status -> sum [amount | (name, amount) <- amounts status, name `elem` ["VmRSS:", "VmSwap:"]]) <$> contents "/proc/self/status"

-- | All of the machine's, or what the control groups that the process is in may take. 0 if that isn't known.
available :: IO Integer
available = do
    machine <- (\info -> [amount | ("MemTotal:", amount) <- amounts info]) <$> contents "/proc/meminfo"
    group <- (\groups -> Maybe.listToMaybe (Maybe.mapMaybe (List.stripPrefix "0::/") (lines groups))) <$> contents "/proc/self/cgroup"
    limits <- traverse (\directory -> contents ("/sys/fs/cgroup" FilePath.</> directory FilePath.</> "memory.max")) (foldMap (map FilePath.joinPath . List.inits . FilePath.splitDirectories) group)
    pure (foldr min (sum machine) (Maybe.mapMaybe Read.readMaybe limits))

-- | The names and bytes of what has a line `name: amount kB`.
amounts :: String -> [(String, Integer)]
amounts text = [(name, 1024 * amount) | [name, number, "kB"] <- map words (lines text), Just amount <- [Read.readMaybe number]]

-- | Nothing if it can't be read.
contents :: FilePath -> IO String
contents file = either (\(_ :: Exception.IOException) -> "") id <$> Exception.try (readFile file >>= \text -> text <$ Exception.evaluate (length text))
