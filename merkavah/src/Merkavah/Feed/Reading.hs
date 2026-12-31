-- | What an agent that wakes is told of the channels that it wasn't in.
module Merkavah.Feed.Reading (readFeed, tellFeed) where

import Control.Exception (catches)
import Control.Monad (filterM, forever, guard, unless, void)
import Data.Foldable (for_)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Kushim (Entry (..), Event (..), Ledger, Mark (..), Ref, SQLData (..), Where (..), ofKind, refsIn, written)
import Kushim qualified
import Kushim.Stream (Stream (..), withStream)
import Merkavah.Agent
import Merkavah.Channel.Internal (Served, arriving, open, unreached)
import Merkavah.Event hiding (told)
import Merkavah.Feed.Source (foldsMark)
import Merkavah.Listening (shownBy)
import Merkavah.Moment (now, sleep)

-- | Has the agent told, when something else wakes it, what came of the channels, from the first time that this runs on, by the folds that 'writeFeed' keeps on the served ledger, or without one on the agent's own. It gets those that pass the test, @(/= Just "wool") . known "in"@, unless it was shown or said more than half of the messages.
readFeed :: Maybe Served -> (Entry -> Bool) -> Mark -> Agent
readFeed place wanted branch = Agent \ledger -> forever do
    maybe ($ ledger) open place (taking ledger) `catches` unreached \_ -> pure ()
    sleep 60
  where
    own = feedOf branch
    taking ledger kept = do
        before <- onBranch ledger own (Kushim.query (Kushim.newest 1 mempty))
        start <- case before of
            [latest] -> pure (linked ".from" latest)
            _ -> do
                end <- listToMaybe . map (.ref) <$> Kushim.transact kept (Kushim.query (Kushim.newest 1 mempty))
                end <$ Kushim.transact ledger (Kushim.extend own (newEvent ".begun" [(".from", written ref) | Just ref <- [end]] ""))
        withStream (arriving (ofKind "fold") kept start) \stream -> forever do
            next <- stream.next
            for_ next \fold -> do
                channels <- Kushim.transact kept do
                    marks <- Map.toList <$> Kushim.marks
                    map fst <$> filterM (\(_, end) -> Kushim.at end >> not . null <$> Kushim.query (ofRef fold.ref)) [(channel, end) | (mark, end) <- marks, Just channel <- [Text.stripSuffix (foldsMark "").name mark.name]]
                let event = fold.event{header = Map.fromList [("in", Text.intercalate ", " channels), (".from", written fold.ref)] <> fold.event.header}
                void (Kushim.transact ledger (Kushim.extend own event{kind = if wanted fold{event} then ".fold" else ".unwanted"}))

-- | The folds that came for the agent.
feedOf :: Mark -> Mark
feedOf branch = readerMark branch "channel-folds"

-- | Tells the agent on the branch that ends at the event of the newest thirty folds that came since it was last told. It says whether there was any.
tellFeed :: Ledger -> Mark -> Ref -> IO Bool
tellFeed ledger branch end = do
    at <- now
    found <- Kushim.transact ledger do
        told <- Kushim.lookup toldMark
        latest <- Kushim.lookup (feedOf branch)
        case latest <* guard (latest /= told) of
            Nothing -> pure Nothing
            Just until' -> do
                Kushim.at until'
                new <- Kushim.query (foldMap Kushim.since told <> ofKind ".fold")
                Kushim.at end
                seen <- if null new then pure Set.empty else shownBy (Where "header ->> '$.date' >= ?" [SQLText (minimum (map (Text.take 10 . began') new))])
                pure (Just (until', missedOf branch.name seen new))
    case found of
        Nothing -> pure False
        Just (until', new) -> do
            isTold <- appendAfter ledger branch end do
                unless (null new) (void (Kushim.extend branch (newEvent "feed" (timed at) (feedIn new))))
                Kushim.mark toldMark until'
            pure (isTold && not (null new))
  where
    toldMark = readerMark (feedOf branch) "told"

began' :: Entry -> Text
began' = fromMaybe "" . known "from"

-- | Of the new folds those of which the agent of the name saw at most half, given the names of the messages that it was shown. A fold of folds stands for them if all of them are new.
missedOf :: Text -> Set.Set Text -> [Entry] -> [Entry]
missedOf name seen new = concatMap missed (filter ((`Set.notMember` children) . known ".from") new)
  where
    byRef = Map.fromList [(ref, fold) | fold <- new, Just ref <- [linked ".from" fold]]
    under fold = foldMap refsIn (known ".folds" fold)
    children = Set.fromList (map (Just . written) (concatMap under new))
    missed fold = case messages fold of
        Just all' | 2 * length (filter isKnown all') <= length all' -> [fold]
        _ -> concatMap missed (mapMaybe (`Map.lookup` byRef) (under fold))
    messages fold = case known ".messages" fold of
        Just lines' -> Just (map (Text.breakOn " ") (Text.lines lines'))
        Nothing -> concat <$> traverse (\ref -> Map.lookup ref byRef >>= messages) (under fold)
    isKnown (message, by) = Text.drop 1 by == name || message `Set.member` seen

feedIn :: [Entry] -> Text
feedIn new = Text.intercalate "\n\n" (["(" <> Text.show more <> " older ones left out)" | more > 0] <> map telling (drop more (sortOn began' new)))
  where
    more = length new - 30
    telling fold = Text.unwords (catMaybes [known "in" fold, ("from " <>) <$> known "from" fold, ("to " <>) <$> known "to" fold]) <> "\n" <> fold.event.text
