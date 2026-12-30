-- | What an agent is at: on what, what it did last and when, and what it waits for a person to say. All of it is read from its branch.
module Merkavah.Standing (Standing (..), Doing (..), standing, waitingFor) where

import Control.Applicative ((<|>))
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Kushim (Entry (..), Event (..), Mode (..), Ref (..), SQLData (..), Transaction, Where (..), ofKind)
import Kushim qualified
import Merkavah.Event
import Merkavah.Inference (Stop (..))
import Merkavah.Moment (Moment)

-- | The agent that it is a fork of, what it is on, what its model said, thought or ran last, and when something last happened.
data Standing = Standing {original, on :: Maybe Text, doing :: Doing, latest :: Maybe Entry, at :: Maybe Moment}
    deriving (Eq, Show)

data Doing
    = Working
    | -- | Its next request waits for this since then.
      Waiting Moment Text
    | Resting
    | -- | It asked a person this, who hasn't answered.
      Asking Text
    | -- | Its model doesn't answer, for this reason.
      Stuck Text
    deriving (Eq, Show)

-- | The agent on the branch that ends at the event, unless it was never woken or has ended, given which names are agents'.
standing :: (Text -> Bool) -> Ref -> Transaction RO (Maybe Standing)
standing isAgent end = do
    Kushim.at end
    start <- latest (ofKind ".began")
    let own = foldMap (Kushim.since . (.ref)) start
    done <- latest (own <> ofKind ".ended")
    latest (own <> ofKind ".woken") >>= \case
        Just wake | isNothing done -> do
            answer <- latest (own <> ofKind ".answered")
            recent <- Kushim.query (foldMap Kushim.since (answer >>= linked ".request") <> Where "kind <> '.request'" [])
            output' <- latest (own <> ofKinds outputKinds)
            told' <- latest (own <> ofKind "told")
            question <- latest (own <> ofKind ".asked")
            since <- foldMap (\one -> Kushim.query (Kushim.since one.ref <> ofKind "told")) question
            -- a fork is on what it was made for, whatever it is told later
            task <- if isJust start then listToMaybe <$> Kushim.query (Kushim.oldest 1 (own <> ofKind "told")) else pure Nothing
            waits <- waitingFor
            cause <- maybe (pure []) (\(Ref hash) -> Kushim.query (Where "ref = ?" [SQLText hash])) (linked ".by" wake)
            let byAgent = maybe False isAgent . known "by"
                answering = maybe False (\one -> Just one.ref == linked ".by" wake && not (byAgent one)) told'
            pure . Just $
                Standing
                    { original = start >>= known "original"
                    , on = (textOf <$> task) <|> (listToMaybe cause >>= heardIn)
                    , doing = case question of
                        Just asking | all byAgent since -> Asking asking.event.text
                        _ -> case doingAt answering (answer >>= endingOf) recent of
                            Working | Just (since', what) <- waits -> Waiting since' what
                            other -> other
                    , latest = output'
                    , at = case mapMaybe timeOf (filter (\entry -> entry.event.kind `notElem` [".discord-joined", ".refreshed", ".alarm-set"]) recent <> cause) of
                        [] -> Nothing
                        moments -> Just (maximum moments)
                    }
        _ -> pure Nothing
  where
    latest :: Where -> Transaction RO (Maybe Entry)
    latest condition = listToMaybe <$> Kushim.query (Kushim.newest 1 condition)

-- | What the branch's next request waits for, and since when.
waitingFor :: Transaction RO (Maybe (Moment, Text))
waitingFor = do
    newest <- Kushim.query (Kushim.newest 1 (ofKinds [".held-back", ".request"]))
    pure (listToMaybe [(since, entry.event.text) | entry <- newest, entry.event.kind == ".held-back", Just since <- [timeOf entry]])

-- | What the agent does, given whether a person started the turn, the last end of an answer, and what is on the branch since the request for that.
doingAt :: Bool -> Maybe Ending -> [Entry] -> Doing
doingAt answering ending recent
    | Just why <- failing = Stuck why
    | any (is [".woken"]) recent = Working
    | otherwise = case ending of
        Just (Rejected why) -> Stuck why
        Just (Stopped Finished) | not (any (is ["call"]) recent) -> maybe Resting Asking question
        Just (Stopped Refused) -> Resting
        _ -> Working
  where
    is kinds entry = entry.event.kind `elem` kinds
    -- one that answered since isn't failing
    failing = case filter (is (".failed" : ".answered" : outputKinds)) (reverse recent) of
        newest : _ | is [".failed"] newest -> Just newest.event.text
        _ -> Nothing
    question = listToMaybe [found | answering, newest : _ <- [filter (is outputKinds) (reverse recent)], is ["said"] newest, found : _ <- [reverse (filter (not . Text.null) (map Text.strip (Text.splitOn "\n\n" newest.event.text)))], Text.any (== '?') found]

heardIn :: Entry -> Maybe Text
heardIn entry
    | entry.event.kind `elem` ["told", "heard", "alarm"] || entry.event.kind == "discord" && isNothing (known "did" entry) = Just (textOf entry)
    | otherwise = Nothing
