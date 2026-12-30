-- | Where a page's figures are: images, included graphics, and what is drawn, such as diagrams.
module Merkavah.Viewing.PDF.Internal.Figures (figures, figureOf) where

import Data.Containers.ListUtils (nubOrd)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, isNothing)
import Data.Text qualified as Text
import Merkavah.Viewing.PDF.Internal.Trace (Area (..), Form (..), Glyph (..), Page (..), Picture (..), Tag (..), holds, hull, meets)

-- | Their areas, with the labels that TeX writes beside what it draws.
figures :: Bool -> Page -> [Area]
figures isTeX page = filter large (foldl' gather [] (included <> map labelled (filter isDrawing drawn)))
  where
    -- TeX clips the graphics that it includes to their boxes, and nothing else. Other programs clip each paragraph.
    clipsGraphics = isTeX && 2 * length (filter (isNothing . (.clip)) page.glyphs) >= length page.glyphs
    included =
        [area | clipsGraphics, area <- nubOrd ([a | Just a <- map (.clip) page.pictures] <> [a | g <- page.glyphs, g.level, Just a <- [g.clip]]), small area]
            <> [p.area | p <- page.pictures, p.form == Image, isNothing p.clip || not clipsGraphics, small p.area]
    -- a background is no figure
    small area = extent area < 0.8 * page.width * page.height
    large area = area.right - area.left > 15 && area.top - area.bottom > 12
    extent area = (area.right - area.left) * (area.top - area.bottom)
    -- the panels of one figure are closer than it is to anything else
    gather done area = let (near, far) = List.partition (meets (grown 12 12 area)) done in if null near then area : done else gather far (hull (area :| near))

    drawn = foldl' cluster [] ([(p.area, [p.form]) | p <- page.pictures, p.form /= Image, isNothing p.clip || not clipsGraphics, small p.area] <> [(Area{left = g.x, right = g.x + g.advance, bottom = g.y, top = g.y}, [Bent]) | g <- page.glyphs, isDrawn g] <> [(Area{left = g.x, right = g.x + g.advance, bottom = g.y, top = g.y + g.size}, []) | g <- page.glyphs, isJust (figureOf g)])
    -- the parts of one drawing are nearer to each other than two lines of text are
    cluster done (area, forms) = let (near, far) = List.partition (meets (grown 12 12 area) . fst) done in if null near then (area, forms) : done else cluster far (hull (area :| map fst near), forms <> concatMap snd near)
    -- a box around text and the lines of a table are none
    isDrawing (area, forms) = Bent `elem` forms && not (60 * length (filter (\g -> inside area g && isNothing (figureOf g)) page.glyphs) > round (0.5 * extent area))
    -- the lines and heads of arrows of Xy-pic, and of LaTeX's pictures
    isDrawn g = any (`Text.isPrefixOf` g.font) ["XY", "xy", "LINE", "LCIRCLE", "line1", "lcircle"]

    -- the labels at the ends of arrows are up to 4 pt from them and 8 high, and the text around a display is 10 pt further
    labelled (area, _) = beside (6 :: Int) (grown 4 12 area)
    beside 0 area = area
    beside n area = case [Area{left = g.x, right = g.x + g.advance, bottom = area.bottom, top = area.top} | g <- page.glyphs, inside (grown 8 0 area) g, not (g.x > area.left && g.x + g.advance < area.right)] of
        [] -> area
        near -> beside (n - 1) (hull (area :| near))

-- | The figure that the glyph is part of by its tags, with what is around it. Its caption is not.
figureOf :: Glyph -> Maybe [Tag]
figureOf g = case List.break ((== "Figure") . (.name)) g.within of
    (inner, figure@(_ : _)) | all ((/= "Caption") . (.name)) inner -> Just figure
    _ -> Nothing

inside :: Area -> Glyph -> Bool
inside area g = holds area (g.x + g.advance / 2, g.y)

grown :: Double -> Double -> Area -> Area
grown dx dy area = Area{left = area.left - dx, bottom = area.bottom - dy, right = area.right + dx, top = area.top + dy}
