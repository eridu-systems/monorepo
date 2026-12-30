-- | The system prompt, in parts that may change while an agent goes on: each is an event on its branch.
module Merkavah.Prompt (prompt, prompted) where

import Control.Monad (unless, when)
import Data.List (dropWhileEnd, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Kushim (Entry (..), Event (..), Mark, Mode (..), Transaction, ofKind)
import Kushim qualified
import Merkavah.Agent
import Merkavah.Event
import Merkavah.Memory.Cut (Prices (..), prices)
import Merkavah.Projection (Projection)
import Merkavah.View (estimate)

-- | Puts the parts on the branch, each a text under a name of its own, where they are new or have changed.
prompt :: [(Text, Text)] -> Mark -> Agent
prompt parts branch = Agent \ledger ->
    let go = do
            changes <- Kushim.transact ledger do
                end <- Kushim.lookup branch
                mapM_ Kushim.at end
                before <- maybe (pure Map.empty) (const newest) end
                let textOf' name = maybe "" (\(_, entry) -> entry.event.text) (Map.lookup name before)
                pure (end, [part name text | (name, text) <- parts <> [(name, "") | name <- Map.keys before, name `notElem` map fst parts], textOf' name /= text])
            done <- case changes of
                (_, []) -> pure True
                (Nothing, new) -> True <$ Kushim.transact ledger (mapM_ (Kushim.extend branch) new)
                (Just end, new) -> appendAfter ledger branch end (mapM_ (Kushim.extend branch) new)
            unless done go
     in go

-- | The projection with the parts that 'prompt' put on the branch before it, in the order that they first came in. It waits until there is one.
--
-- A part that changed is shown again after what the model has seen, which says how it differs ("Merkavah.View"). It takes the old one's place when the context is made anew, which it is too once that costs less.
prompted :: Projection -> Projection
prompted rest = \case
    shown@(_ : _) | (front@(_ : _), others) <- span isPart shown -> do
        now <- rest others
        let kept = length (takeWhile id (zipWith (\one other -> one.ref == other.ref) others now))
        new <- withoutAdopted front (drop kept now)
        let toldApart = filter isPart (take kept others <> new)
        if prices.writing * fromIntegral (estimate (front <> take kept others)) < prices.showing * fromIntegral (estimate toldApart)
            then afresh
            else pure (front <> take kept others <> new)
    _ -> afresh
  where
    afresh = do
        parts <- newest
        when (Map.null parts) Kushim.retry
        let front = filter (not . Text.null . (.event.text)) (map snd (sortOn fst (Map.elems parts)))
        (front <>) <$> (rest [] >>= withoutAdopted front)

isPart :: Entry -> Bool
isPart entry = entry.event.kind == "part"

-- | Each part as it was last, by its name, with its place in the order that they first came in.
newest :: Transaction RO (Map Text (Int, Entry))
newest = Map.fromListWith (\(_, new) (place, _) -> (place, new)) . (\parts -> [(name, (place, entry)) | (place, entry) <- zip [0 ..] parts, Just name <- [known "name" entry]]) <$> Kushim.query (ofKind "part")

-- | The events without the parts that are in this front, or were before those.
withoutAdopted :: [Entry] -> [Entry] -> Transaction RO [Entry]
withoutAdopted front entries = do
    parts <- Kushim.query (ofKind "part")
    let adopted = Set.fromList [change.ref | own <- Map.elems (Map.fromListWith (flip (<>)) [(known "name" change, [change]) | change <- parts]), change <- dropWhileEnd ((`Set.notMember` inFront) . (.ref)) own]
        inFront = Set.fromList (map (.ref) front)
    pure (filter ((`Set.notMember` adopted) . (.ref)) entries)
