-- | A page that a window comes to is in from the right, and the one before goes out to the left. When one goes back in time they go the other way. What both have at the top, line for line in the same places, stays there.
--
-- Branches of a log lie in a plane, and the window goes over that to the one it comes to. What both share stands over the one that the window is at, so it goes from the one to the other.
module Hekhal.Internal.Turn (
    Turn,
    none,
    aimed,
    advanced,
    resting,
    isLoading,
    crosses,
    seen,
    itself,
    withGlass,
) where

import Control.Applicative ((<|>))
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Hekhal.Internal.Liquid (Edge (..), Spring (..), restingAt, swung, travelling)
import Hekhal.Internal.Native (Leaf (..), Plane (..), Strip (..))
import Hekhal.Scene (Frame (..), Item (..), Pane (..), Rectangle (..), Run (text), Scene (..), footIn, inWindow)

-- | The page that is seen, and the one that is on its way out.
data Turn = Turn {shown :: Maybe Sheet, leaving :: Maybe Leaving}

data Sheet = Sheet {leaf :: Leaf, panes :: Map Int Pane}

-- | It goes to the left, or else to the right, and is so much of the way out, from 0 to 1. It has waited so many seconds for the other to be loaded.
data Leaving = Leaving {sheet :: Sheet, toLeft :: Bool, out :: Edge, waited :: Double}

none :: Turn
none = Turn Nothing Nothing

aimed :: Leaf -> Scene -> Turn -> Turn
aimed leaf scene now = Turn (Just there) case now.shown of
    Just before
        | before.leaf.number == leaf.number -> now.leaving
        | otherwise -> Just (going (leaf.number > before.leaf.number) before)
    Nothing -> Nothing
  where
    there = Sheet{leaf, panes = pageOf scene}
    going toLeft sheet = Leaving{sheet, toLeft, out = start{goal = 1, spring = travelling (wayFrom sheet) (Spring 135 1)}, waited = 0}
    wayFrom sheet = case crossing sheet there of
        Just way -> max (abs way.over) (abs way.shared)
        Nothing -> widthOf (Map.elems there.panes <> Map.elems sheet.panes)
    -- one that turns back before it is there goes on from where it is
    start = case now.leaving of
        Just other | other.sheet.leaf.number == leaf.number -> (restingAt (1 - other.out.at)){speed = -other.out.speed}
        _ -> restingAt 0

advanced :: Double -> Turn -> Turn
advanced seconds now = now{leaving = now.leaving >>= onward}
  where
    onward it
        | isLoading now && it.waited < 0.2 = Just it{waited = it.waited + seconds}
        | out.at > 0.999 = Nothing
        | otherwise = Just it{out}
      where
        out = swung seconds it.out

resting :: Turn -> Bool
resting now = null now.leaving

-- | Whether a page is on its way in that has nothing to show yet.
isLoading :: Turn -> Bool
isLoading now = isJust now.leaving && any (not . (.leaf.isLoaded)) now.shown

-- | Whether the page is another branch of the log that is seen, so that the cursor's glass goes over to it.
crosses :: Leaf -> Turn -> Bool
crosses leaf now = or [before.leaf.number /= leaf.number && isJust (crossing before Sheet{leaf, panes = Map.empty}) | Just before <- [now.shown]]

-- | From one branch to another: how far everything goes to the right and down, how far what they share goes to the right, and down to where the one that is come to has that, and the one before.
data Crossing = Crossing {over, down, shared, foot, footBefore :: Double}

crossing :: Sheet -> Sheet -> Maybe Crossing
crossing before after = do
    let (from, to) = (before.leaf.plane, after.leaf.plane)
    was <- Map.lookup from.branch from.strips
    this <- Map.lookup to.branch to.strips
    -- one that has just begun, or is about to, is known only to itself
    (over, foot, footBefore) <- case (Map.lookup from.branch to.strips, Map.lookup to.branch from.strips) of
        (Just that, known) -> Just (that.left - was.left, that.foot, maybe that.foot (.foot) known)
        (Nothing, Just known) -> Just (this.left - known.left, known.foot, known.foot)
        _ -> Nothing
    if from.branch == to.branch then Nothing else Just Crossing{over, down = foot - footBefore, shared = this.left - was.left, foot, footBefore}

-- | The scene with both pages where they are by now.
seen :: Turn -> Scene -> Scene
seen now scene = case (now.leaving, now.shown) of
    (Just it, Just there) -> Scene{caret = scene.caret, panes = maybe (turned it) (crossed it there.leaf.plane) (crossing it.sheet there) <> scene.panes}
    _ -> scene
  where
    page = pageOf scene
    turned Leaving{sheet, toLeft, out = Edge{at = out}} =
        let width = widthOf (Map.elems page <> Map.elems sheet.panes)
            side = if toLeft then 1 else -1
            level = parting sheet.panes page
         in Map.unions
                [ Map.map (moved (side * (1 - out) * width) 0 . having (> level)) page
                , under 1 (Map.map (moved (-side * out * width) 0 . having (> level)) sheet.panes)
                , under 2 (filled (Map.map (having (<= level) . written) page))
                , under 3 (filled (Map.map (having (<= level) . chosen) page))
                ]
    crossed Leaving{sheet, out = Edge{at = out}} plane way =
        let left = 1 - out
            isOf strip number = Set.member number strip.panes
            mine = maybe Map.empty (\strip -> Map.filterWithKey (\number _ -> isOf strip number) page) (Map.lookup plane.branch plane.strips)
            onStrips = Set.unions (map (.panes) (Map.elems plane.strips))
            others = Map.filterWithKey (\number _ -> Set.member number onStrips) (page Map.\\ mine)
            -- those that have no place in the window any more
            gone =
                [ (number, (if called == sheet.leaf.plane.branch then having (> way.footBefore + 0.5) else id) (written pane))
                | (called, strip) <- Map.toList sheet.leaf.plane.strips
                , maybe True (Set.null . (.panes)) (Map.lookup called plane.strips)
                , (number, pane) <- Map.toList sheet.panes
                , isOf strip number
                ]
            along = moved (-left * way.over) (-left * way.down)
         in Map.unions
                [ Map.map (along . having (> way.foot + 0.5) . written) mine
                , Map.map (along . written) others
                , under 1 (if way.over == 0 then Map.empty else Map.map (moved (out * way.over) (out * way.down)) (Map.fromList gone))
                , under 2 (filled (Map.map (moved (-left * way.shared) (-left * way.down) . having (<= way.foot + 0.5) . written) mine))
                , under 3 (filled (Map.map chosen page))
                ]
    moved by down pane = let Frame{name, place = Rectangle left top width height, scrolled} = pane.frame in Pane{frame = Frame{name, place = Rectangle (left + by) (top + down) width height, scrolled}, items = pane.items}
    filled = Map.filter (not . null . (.items))
    -- the glass is where it goes by itself
    written pane = pane{items = Map.filter (not . isGlass) pane.items}
    chosen pane = pane{items = Map.filter isGlass pane.items}
    isGlass = \case
        Glass _ -> True
        Trace _ -> True
        _ -> False

-- | Panes that are drawn first, by numbers that none of the scene has.
under :: Int -> Map Int Pane -> Map Int Pane
under times = Map.mapKeysMonotonic (subtract (times * apart))

apart :: Int
apart = 2 ^ (30 :: Int)

-- | The number that a pane of what is seen has in the scene. That of a page on its way out has none there.
itself :: Int -> Int
itself number = case (apart `div` 2 - number) `div` apart of
    times | times > 1 -> number + times * apart
    _ -> number

-- | The pane that the glass of one of the scene's is in.
withGlass :: Int -> Scene -> Maybe Pane
withGlass number scene = Map.lookup (number - 3 * apart) scene.panes <|> Map.lookup number scene.panes

widthOf :: [Pane] -> Double
widthOf panes = maximum (0 : [pane.frame.place.left + pane.frame.place.width | pane <- panes])

-- | The panes under all that floats.
pageOf :: Scene -> Map Int Pane
pageOf scene = Map.takeWhileAntitone (\number -> maybe True ((number <) . fst) (Map.lookupMin floating)) scene.panes
  where
    floating = Map.filter (\pane -> or [True | Floating _ _ <- Map.elems pane.items]) scene.panes

-- | How far down the window two pages have the same lines in the same places, from the top.
parting :: Map Int Pane -> Map Int Pane -> Double
parting one other = maximum (0 : [below + 0.5 | ((_, below), _) <- takeWhile (\((line, _), (line', _)) -> line == line') (zip (linesOf one) (linesOf other))])
  where
    linesOf panes = sortOn (\((down, across', _), _) -> (down, across')) [((round (2 * foot), round (2 * place.left), map (.text) runs) :: (Int, Int, [Text]), foot) | pane <- Map.elems panes, line@Line{runs, place = inPane} <- Map.elems pane.items, let place = inWindow pane inPane, let foot = footIn pane line]

-- | A pane with the items of it whose foot in the window is there.
having :: (Double -> Bool) -> Pane -> Pane
having there pane = pane{items = Map.filter (there . footIn pane) pane.items}
