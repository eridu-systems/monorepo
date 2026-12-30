-- | How eridu's main line gets to the servers: what the merge runner did, and what it was told to, as events on the one branch of its ledger.
module Deploys (
    deploys,
    holdDeploys,
    allowDeploys,

    -- * What is in the ledger
    branch,
    Deploys (..),
    Phase (..),
    Result (..),
    deploysIn,
    shownDeploys,
    short,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Kushim (Entry (..), Event (..), Ledger, Mark (..))
import Kushim qualified
import Merkavah.Agent (onBranch)
import Merkavah.Event
import Merkavah.Me (Me (..))
import Merkavah.Moment (Moment, now, shown)
import Merkavah.Run (withOwnLedger)
import Merkavah.Session (current)

branch :: Mark
branch = "deploys"

data Deploys = Deploys
    { phase :: Phase
    , live :: Maybe Text
    -- ^ The last commit that went live.
    , refused :: Maybe Text
    -- ^ The last commit that couldn't be deployed, which isn't tried again.
    , held :: Maybe Text
    -- ^ Why nothing is deployed.
    , switched :: Maybe Moment
    , results :: Map Text Result
    -- ^ The newest of each repository that CI tests.
    , trouble :: Text
    -- ^ Why the runner can't go on, or nothing.
    , following :: Maybe Text
    -- ^ The commit that mattock is having deployed.
    , followed :: Maybe (Text, [Text])
    -- ^ The last commit that it had, and why it doesn't run that, if it doesn't.
    , reasons :: Set Text
    -- ^ All that kept it from a commit since it was last switched, which Patricia knows.
    }

data Phase
    = -- | It has deployed nothing yet: what runs may be there by a deploy that still goes on, the one that brought the runner itself.
      New
    | Started Text
    | Resting
    deriving (Eq, Show)

-- | A commit that CI has tested, and the checks that failed.
data Result = Result {commit :: Text, failed :: [Text]}
    deriving (Eq, Show)

-- | How the deploys stand after these events, all those of the branch in order.
deploysIn :: [Entry] -> Deploys
deploysIn = foldl' heard Deploys{phase = New, live = Nothing, refused = Nothing, held = Nothing, switched = Nothing, results = mempty, trouble = "", following = Nothing, followed = Nothing, reasons = mempty}

heard :: Deploys -> Entry -> Deploys
heard it entry = case entry.event.kind of
    "started" -> it{phase = maybe it.phase Started commit}
    "live" -> it{phase = Resting, live = commit, switched = timeOf entry}
    "refused" -> it{phase = Resting, refused = commit}
    "went-back" -> it{phase = Resting, refused = commit, held = (\its -> "the deploy of " <> short its <> " went back") <$> commit, switched = timeOf entry}
    "held" -> it{held = Just entry.event.text}
    "allowed" -> it{held = Nothing, refused = Nothing, switched = Nothing, followed = Nothing}
    "tested" | Just repository <- known "repository" entry, Just its <- commit -> it{results = Map.insert repository Result{commit = its, failed = foldMap Text.lines (known "failed" entry)} it.results}
    "following" -> it{following = commit}
    "followed" -> let why = foldMap Text.lines (known "why" entry) in it{following = Nothing, followed = (,why) <$> commit, reasons = if null why then mempty else it.reasons <> Set.fromList why}
    "trouble" -> it{trouble = entry.event.text}
    _ -> it
  where
    commit = known "commit" entry

shownDeploys :: Deploys -> Text
shownDeploys it =
    Text.unlines $
        ["held: " <> why | Just why <- [it.held]]
            <> ["deploying " <> short commit | Started commit <- [it.phase]]
            <> ["not deployed: " <> short commit | Just commit <- [it.refused]]
            <> ["last switch: " <> shown at | Just at <- [it.switched]]
            <> ["mattock is deploying " <> short commit | Just commit <- [it.following]]
            <> [if null why then "mattock runs " <> short commit else "mattock doesn't run " <> short commit <> ": " <> Text.intercalate "; " why | Just (commit, why) <- [it.followed]]
            <> [repository <> " " <> short its.commit <> (if null its.failed then " passes" else " fails " <> Text.unwords its.failed) | (repository, its) <- Map.toList it.results]
            <> [it.trouble | not (Text.null it.trouble)]

short :: Text -> Text
short = Text.take 10

-- | Prints how the deploys of eridu's main stand, and what fails in the newest tests.
deploys :: IO ()
deploys = onRunner \_ ledger -> onBranch ledger branch (Kushim.query mempty) >>= Text.IO.putStr . shownDeploys . deploysIn

-- | Has nothing more deployed, for this reason, until 'allowDeploys'. A deploy that has started goes on.
holdDeploys :: Text -> IO ()
holdDeploys = say "held"

-- | Ends a hold, and has main's newest commit deployed within a minute, also if it was refused or gone back from. Mattock tries what is live again too.
allowDeploys :: IO ()
allowDeploys = say "allowed" ""

say :: Text -> Text -> IO ()
say kind text = onRunner \own ledger -> do
    at <- now
    () <$ Kushim.transact ledger (Kushim.extend branch (newEvent kind (("by", own) : timed at) text))

onRunner :: (Text -> Ledger -> IO a) -> IO a
onRunner action = current >>= \me -> withOwnLedger "@merge-runner" (action me.branch.name)
