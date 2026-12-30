-- | How the branches of a ledger were forked from each other, so that their pages lie beside each other.
module Merkavah.Pages.Family (
    Forked (..),
    watchForks,
    beginning,
    familyOf,
) where

import Data.List (partition, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Hekhal.App (Link)
import Hekhal.Widget (Branch (..))
import Kushim (Entry (..), Event (..), Ledger, Mark (..), Ref (..), SQLData (SQLText), Transaction, Where (..), ofKind)
import Kushim qualified
import Merkavah.Event (known)

-- | A branch that began as a fork, and the last event that it shares with its original.
data Forked = Forked {branch, original :: Mark, from :: Ref}
    deriving (Eq, Show)

-- | Tells of all the forks of a ledger, and again when there is one more. An event of a kind that no page shows is taken for the one before it.
watchForks :: [Text] -> Ledger -> ([Forked] -> IO ()) -> IO nothing
watchForks hidden ledger tell = go Nothing
  where
    go seen = do
        (newest, forks) <- Kushim.transact ledger do
            newest <- map (.ref) <$> Kushim.query (Kushim.newest 1 (ofKind ".began"))
            if Just newest == seen then Kushim.retry else (newest,) <$> forksIn hidden
        tell forks
        go (Just newest)

-- | In the order of the events that they are from, and those from the same one in the order they were begun.
forksIn :: [Text] -> Transaction mode [Forked]
forksIn hidden = do
    begun <- Kushim.query (ofKind ".began")
    starts <- Kushim.query (Where "position IN (SELECT parent FROM ledger WHERE kind = '.began')" [])
    places <- Map.fromList . zip (map (.ref) starts) . zip [0 :: Int ..] <$> traverse shown starts
    pure (map snd (sortOn fst [(place, Forked{branch = Mark branch, original = Mark original, from}) | entry <- begun, Just branch <- [known "branch" entry], Just original <- [known "original" entry], Just (place, from) <- [entry.parent >>= (`Map.lookup` places)]]))
  where
    shown entry
        | entry.event.kind `elem` hidden, Just (Ref before) <- entry.parent = Kushim.query (Where "ref = ?" [SQLText before]) >>= maybe (pure entry.ref) shown . listToMaybe
        | otherwise = pure entry.ref

-- | With one more that is about to begin, given all that its original has up to there.
beginning :: Forked -> Set Ref -> [Forked] -> [Forked]
beginning new past forks = let (before, after) = partition (\fork -> Set.member fork.from past) forks in before <> [new] <> after

-- | The branch that this one comes from in the end, with all that were forked from it and from those, given the address of each and the name on the page of an event that one is from.
familyOf :: (Mark -> Link) -> (Ref -> Text) -> [Forked] -> Mark -> Branch
familyOf linkOf named forks one = lane (first one)
  where
    originals = Map.fromList [(fork.branch, fork.original) | fork <- forks]
    leaving = Map.fromListWith (flip (<>)) [(fork.original, [fork]) | fork <- forks]
    first mark = maybe mark first (Map.lookup mark originals)
    lane mark = Branch (linkOf mark) [(named fork.from, lane fork.branch) | fork <- Map.findWithDefault [] mark leaving]
