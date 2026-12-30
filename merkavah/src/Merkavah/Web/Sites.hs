-- | What fetches have learned of the sites that refuse a program, by host.
module Merkavah.Web.Sites (
    Sites,
    Way (..),
    Proof (..),
    wayTo,
    learn,
    forget,
    afterDrawing,
) where

import Codec.Serialise (Serialise)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.Time qualified as Time
import GHC.Generics (Generic)
import Merkavah.Web.Rendered (Pass)

-- | The sites that had to be drawn in the browser within the last day, and how to ask them next. It holds cookies, so it is for one reader.
newtype Sites = Sites (Map Text Site)
    deriving newtype (Eq, Show, Semigroup, Monoid, Serialise)

data Site = Site {learned :: UTCTime, way :: Way}
    deriving (Eq, Show, Generic, Serialise)

-- | How to ask a site first.
data Way
    = -- | Directly, with the pass that the browser got there. A page that needs scripts gets one too, so whether it lets a program through is only known once it is 'Proven'.
      With Proof Pass
    | -- | In the browser.
      Drawn
    deriving (Eq, Show, Generic, Serialise)

data Proof = Untried | Proven
    deriving (Eq, Show, Generic, Serialise)

-- | The way to the host, unless it is a plain request.
wayTo :: UTCTime -> Text -> Sites -> Maybe Way
wayTo now host sites = let Sites current = recent now sites in (.way) <$> Map.lookup host current

-- | A way holds for a day from when the host first got one, so that a site that no longer refuses is asked directly again.
learn :: UTCTime -> Text -> Way -> Sites -> Sites
learn now host way sites = let Sites current = recent now sites in Sites (Map.insertWith (\new old -> new{learned = old.learned}) host Site{learned = now, way} current)

forget :: Text -> Sites -> Sites
forget host (Sites sites) = Sites (Map.delete host sites)

-- | The next way to a site that had to be drawn although it was asked so, with the pass it gave.
afterDrawing :: Maybe Way -> Pass -> Way
afterDrawing before pass = case before of
    Just Drawn -> Drawn
    Just (With Untried _) -> Drawn
    _ -> With Untried pass

recent :: UTCTime -> Sites -> Sites
recent now (Sites sites) = Sites (Map.filter (\site -> Time.diffUTCTime now site.learned < Time.nominalDay) sites)
