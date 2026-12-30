-- | The hairlines from rows to those that they answer.
module Hekhal.Internal.Layout.Gutter (
    Link (..),
    linksOf,
    hairlines,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Hekhal.Scene (Rectangle (..))

-- | From a row up to the one that it answers, by their places in the order of the rows, or up out of the page if that isn't there. Those that pass each other are in lanes, the shortest nearest to the names.
data Link = Link {upper :: Maybe Int, lower, lane :: Int}
    deriving (Eq, Show)

-- | Given the rows in their order, each by its name and with that of the one it answers.
linksOf :: [(Text, Maybe Text)] -> [Link]
linksOf rows = go Map.empty [(Map.lookup other places, lower) | (lower, (_, Just other)) <- zip [0 ..] rows]
  where
    places = Map.fromList (zip (map fst rows) [0 ..])
    -- by lane, where the last link in it ends
    go :: Map Int Int -> [(Maybe Int, Int)] -> [Link]
    go taken = \case
        [] -> []
        (answered, from) : rest ->
            let (upper, lower) = maybe (Nothing, from) (\there -> (Just (min there from), max there from)) answered
                free number = maybe True (<= fromMaybe (-1) upper) (Map.lookup number taken)
                lane = until free (+ 1) 0
             in Link{upper, lower, lane} : go (Map.insert lane lower taken) rest

-- | The rectangles of a link, given the names that are drawn by their rows' places and as wide as they are written, how wide the gutter is, and the top and bottom of what is drawn.
hairlines :: Map Int Rectangle -> Double -> (Double, Double) -> Link -> [Rectangle]
hairlines names width (top, bottom) link = case (fst <$> Map.lookupMin names, fst <$> Map.lookupMax names) of
    (Just first, Just final)
        | link.lower >= first
        , maybe True (<= final) link.upper ->
            let (from, turnsAbove) = maybe (top, []) (end 3) (link.upper >>= (`Map.lookup` names))
                (to, turnsBelow) = maybe (bottom, []) (end (-3)) (Map.lookup link.lower names)
             in [Rectangle across from 1 (to - from) | to > from] <> turnsAbove <> turnsBelow
    _ -> []
  where
    -- beside a name of twelve letters if there is room, or in the margin of the page, as many as there is room for; the others go on behind the names
    start = max (-4) (width - 116)
    apart = max 3 (min 6 (start / 3))
    room = floor ((start + 7) / apart) :: Int
    across = if link.lane <= room then start - apart * fromIntegral link.lane else start + 6 * fromIntegral (link.lane - room)
    -- it turns to a name that it is beside, off its middle, so that the line to a row and the one from it stay apart
    end off name = let middle = name.top + name.height / 2 + off in (middle, [Rectangle across middle turn 1 | let turn = name.left - across - min 4 ((name.left - across) / 2), turn > 0])
