{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | A log that forks lies in a plane: its branches stand side by side, each with those that leave it to its right, and of those the ones that leave it last nearest to it. So no way from one to another crosses a third.
module Hekhal.Internal.Lanes (
    Branch (..),
    Lanes (..),
    Road (..),
    lanes,
    Column (..),
    columnIn,
    beside,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Function (on)
import Data.List (groupBy, sort)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import GHC.Generics (Generic, Generically (..))

-- | A branch of what a log shows: its page's address, and the branches that leave it, each with the name of the entry that it is from. They are in the order of those entries, and those from the same one in the order they were begun.
data Branch = Branch {link :: Text, leaving :: [(Text, Branch)]}

-- | The branch that a log is, and the ways to those on its left and on its right, the nearest first.
data Lanes = Lanes {here :: Text, left, right :: [Road]}
    deriving (Eq, Show, Generic, ToJSON, FromJSON)
    deriving (Semigroup, Monoid) via Generically Lanes

-- | The way to another branch's page, and the name of the last entry that both have.
data Road = Road {to, from :: Text}
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | What lies to the left and to the right of a page's log, given its address and the first branch.
lanes :: Text -> Branch -> Lanes
lanes here first = case break ((== here) . fst) (across [] first) of
    (before, (_, way) : after) -> Lanes here (mapMaybe (road way) (reverse before)) (mapMaybe (road way) after)
    _ -> mempty
  where
    -- each with the forks on the way to it, by their places among those of the branch that they leave
    across :: [(Int, Text)] -> Branch -> [(Text, [(Int, Text)])]
    across way branch = (branch.link, reverse way) : concat [across ((place, name) : way) other | those <- reverse (groupBy ((==) `on` fst . snd) (zip [0 ..] branch.leaving)), (place, (name, other)) <- those]
    -- they part where the first of them leaves what both are on
    road one (to, other) = case (one, other) of
        (step : rest, step' : rest') | step == step' -> road rest (to, rest')
        _ -> Road to . snd <$> listToMaybe (sort (take 1 one <> take 1 other))

-- | Where a log stands in the width that it shares with those beside it: in which of how many columns, and how far each is from the one before.
data Column = Column {lanes :: Lanes, place, count :: Int, apart :: Double}

-- | The column of a log in a width, for prose of a size. There are as many as there is room for, and as few as there are lanes. The nearest lanes on the left have room first.
columnIn :: Double -> Double -> Lanes -> Column
columnIn size width sides = Column{lanes = sides, place = min (length sides.left) (count - 1), count, apart = fromIntegral (floor (width / fromIntegral count) :: Int)}
  where
    count = max 1 (min (1 + length sides.left + length sides.right) (floor (width / (56 * size))))

-- | The ways to those that have a column too, by how many further to the right that is.
beside :: Column -> [(Int, Road)]
beside column = zip [-1, -2 ..] (take column.place column.lanes.left) <> zip [1 ..] (take (column.count - 1 - column.place) column.lanes.right)
