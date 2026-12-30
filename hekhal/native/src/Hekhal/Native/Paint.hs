-- | A scene as pixels.
module Hekhal.Native.Paint (
    Painter (fonts),
    painter,
    repainting,
    paint,
    pouring,
) where

import Control.Monad (guard, unless, when)
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (nub, partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Traversable (for)
import Foreign (nullPtr)
import Hekhal.Internal.Dent (Link (outline), glassIn, linksOf, slotOutline, slotsIn)
import Hekhal.Internal.Ink (Becomes (..), Sheet (passing, turn), Turn (Turn), Was (..))
import Hekhal.Internal.Ink qualified as Ink
import Hekhal.Internal.Liquid (Edge (at), Part (..), tense, unslanted)
import Hekhal.Internal.Look (Color (..), Look (..), afloat, colorOf)
import Hekhal.Internal.Look qualified as Look
import Hekhal.Internal.Mercury (Layer (..), carried, growing, layers, placeOf)
import Hekhal.Internal.Moving (Moving (..))
import Hekhal.Internal.Pointer (drawnTo)
import Hekhal.Internal.Pointer qualified as Pointer
import Hekhal.Internal.Shape (Fonts, Glyph (..), Metrics (..), loadFonts, metrics, shape)
import Hekhal.Internal.Slosh (bodies, flying, poured)
import Hekhal.Internal.Turn qualified as Turn
import Hekhal.Native.Letters (Letters)
import Hekhal.Native.Letters qualified as Letters
import Hekhal.Native.Pool (Pool)
import Hekhal.Native.Pool qualified as Pool
import Hekhal.Native.Window (Material (..), Window)
import Hekhal.Native.Window qualified as Window
import Hekhal.Scene hiding (Glass, Ink)
import Hekhal.Scene qualified as Scene

-- | How things look, the letters of the runs of the last frame, most of which the next one has too, the ink that isn't print yet, by its pane, and what it will be once the next scene is drawn.
data Painter = Painter {look :: Look, fonts :: Fonts, letters :: Letters, laid :: IORef (Map Spot Laid), pools, next :: IORef (Map Int Pool)}

-- | A run's style and text, where it begins, and the density.
type Spot = (Style, Text, Double, Double, Double)

-- | A run's letters, and how far they go.
data Laid = Laid {extent :: Double, row :: Letters.Row}

painter :: Look -> IO Painter
painter look = do
    fonts <- loadFonts look.fonts
    Painter look fonts <$> Letters.open fonts <*> newIORef Map.empty <*> newIORef Map.empty <*> newIORef Map.empty

-- | The painter with another look that has the same fonts.
repainting :: Look -> Painter -> Painter
repainting look Painter{fonts, letters, laid, pools, next} = Painter{look, fonts, letters, laid, pools, next}

-- | Works out where the ink of a scene that is drawn next goes, which takes long. Any thread can, given how to have something done by the window's, which it asks only if there is ink.
pouring :: Painter -> Window -> (IO (Int, [(Int, IO Pool)]) -> IO (Int, [(Int, IO Pool)])) -> Moving -> Scene -> IO ()
pouring painted@Painter{letters, pools, next} window onWindow Moving{windows, turn, ink} whole = do
    -- each change is worked out from the one before, though that may not have been drawn yet
    known <- Map.union <$> readIORef next <*> readIORef pools
    let scene = carried windows (Turn.seen turn whole)
        wet = [(number, pane, sheet, change, Map.lookup number known) | (number, pane) <- Map.toList scene.panes, Just sheet <- [Ink.sheetOf ink number], Just change <- [sheet.turn], fmap (.turn) (Map.lookup number known) /= Just (change.number, change.begun)]
    unless (null wet) do
        (emptied, works) <- onWindow do
            density <- Window.density window
            (,) <$> Letters.emptied letters <*> for wet \(number, pane, sheet, change, old) -> (number,) <$> gathered painted window density pane sheet change old
        for_ works \(number, pour) -> do
            pool <- pour
            -- its letters are where they were
            since <- Letters.emptied letters
            when (since == emptied) (atomicModifyIORef' next (\pools' -> (Map.insert number pool pools', ())))

-- | The pool of a change of what a pane shows, from the one before, to be worked out by any thread.
gathered :: Painter -> Window -> Double -> Pane -> Sheet -> Turn -> Maybe Pool -> IO (IO Pool)
gathered Painter{fonts, letters} window density pane sheet change old = do
    were <- concat <$> traverse (\one -> inkOf one.part 0 pane{frame = pane.frame{scrolled = pane.frame.scrolled - one.down}} one.line) change.was
    become <- concat <$> sequence [inkOf part one.item pane one.line | one@Becomes{part = Just part} <- change.becomes]
    pure (Pool.pour window density sheet change (cornerOf density pane) (seen.top * density, (seen.top + seen.height) * density) old were become)
  where
    seen = let place = pane.frame.place in place{height = place.height + change.below}
    inkOf part item pane' = \case
        Line{baseline, runs} ->
            concat <$> for runs \it -> do
                catMaybes <$> for (lettersOf fonts density pane' baseline it) \(glyph, (pen, level)) -> fmap (\(area, left, top) -> Pool.Letter{area, left, top, part, item, ink = it.style.ink, advance = glyph.advance * density, glyph = (glyph.font, fromIntegral glyph.index), size = it.style.size * density, level}) <$> Letters.found letters window glyph.font glyph.index (it.style.size * density) pen level
        _ -> pure []

-- | Where the corner of all that a pane shows is, in pixels.
cornerOf :: Double -> Pane -> (Double, Double)
cornerOf density pane = (pane.frame.place.left * density, (pane.frame.place.top - pane.frame.scrolled) * density)

-- | The glyphs of a run, and where the pen is for each in pixels.
lettersOf :: Fonts -> Double -> Pane -> Double -> Run -> [(Glyph, (Double, Int))]
lettersOf fonts density pane baseline Run{left, style, text} = [(glyph, ((pen + glyph.right) * density, round ((level - glyph.up) * density))) | (glyph, pen) <- zip glyphs (scanl (\pen glyph -> pen + glyph.advance) start glyphs)]
  where
    glyphs = shape fonts style.size style (Text.dropWhileEnd (== '\n') text)
    Rectangle start level _ _ = inWindow pane (Rectangle left baseline 0 0)

-- | What moves is where it is by now.
paint :: Painter -> Window -> Moving -> Scene -> IO ()
paint painted window moving scene = do
    before <- Letters.emptied painted.letters
    draw painted window moving scene
    -- the letters drawn before it was emptied aren't what they were
    after <- Letters.emptied painted.letters
    when (after /= before) (writeIORef painted.laid Map.empty *> writeIORef painted.pools Map.empty *> writeIORef painted.next Map.empty *> draw painted window moving scene)
    Window.present window

draw :: Painter -> Window -> Moving -> Scene -> IO ()
draw painted@Painter{look = plain, fonts, letters, laid, pools, next} window Moving{slosh, windows, pointer, turn, ink = wet} whole = do
    density <- Window.density window
    stood <- readIORef laid
    writeIORef laid Map.empty
    times <- Letters.emptied letters
    modifyIORef' pools (Map.filterWithKey (\number _ -> isJust (Ink.sheetOf wet number >>= (.turn))))
    Window.begin window plain.background
    let scene = carried windows (Turn.seen turn whole)
        edge place = round (place * density) :: Int
        pixels area = Window.Rectangle (edge area.left) (edge area.top) (between area.left area.width) (between area.top area.height)
        -- edges are rounded, not sizes, so that rectangles that touch still do, but a thin rule is as thin wherever it is
        between from size
            | size > 0 && size <= 1 = max 1 (edge size)
            | otherwise = edge (from + size) - edge from
        run look pane place baseline it = do
            let Rectangle start level _ _ = inWindow pane (Rectangle it.left baseline 0 0)
                spot = (it.style, it.text, start, level, density)
                glyphs = lettersOf fonts density pane baseline it
            one <- case Map.lookup spot stood of
                Just one | one.row.times == times -> pure one
                _ -> Laid (sum (map ((.advance) . fst) glyphs)) <$> Letters.inRow letters window (it.style.size * density) [(glyph.font, glyph.index, pen) | (glyph, pen) <- glyphs]
            modifyIORef' laid (Map.insert spot one)
            adorned look pane place baseline it.style it.left (it.left + one.extent) (Letters.draw window one.row (colorOf look it.style.ink))
            when it.style.wet (bead look pane baseline it{left = it.left + one.extent + 6, text = "●", style = it.style{size = 0.62 * it.style.size}})
        -- a drop that rolls beside what goes on right now
        bead look pane baseline it = do
            row <- Letters.inRow letters window (it.style.size * density) [(glyph.font, glyph.index, pen) | (glyph, pen) <- lettersOf fonts density pane (baseline - 0.5) it]
            Window.rolling window (Letters.draw window row (colorOf look it.style.ink))
        inked (Window.Rectangle left top wide high) = let area = Rectangle (fromIntegral left) (fromIntegral top) (fromIntegral wide) (fromIntegral high) in Window.drop window density Ink [Part 1 unslanted area area]
        -- on its ground, and with its rules
        adorned look pane place baseline style from to letters' = do
            let Rectangle start level wide _ = inWindow pane (Rectangle from baseline (to - from) 0)
                rule down = Window.fill window (Window.Rectangle (edge start) (edge (level + down)) (edge (start + wide) - edge start) (max 1 (edge (style.size / 14)))) (colorOf look style.ink)
                reach = metrics fonts style.size style
            for_ style.ground \ground -> Window.fill window (pixels (inWindow pane (Rectangle from place.top (to - from) place.height))) (colorOf look ground)
            () <- letters'
            when style.underline (rule (reach.descent / 3))
            when style.struck (rule (-reach.ascent / 3))
        drops material those = traverse_ (Window.drop window density material . map (inPixels density)) (filter (not . null) those)
        -- what came out of something shows no more than there is room for yet
        clipped by number pane = Window.clip window (pixels (areaOf by number pane))
        areaOf by number pane = maybe id common (placeOf windows number) (widened by pane.frame.place)
        widened (across, down) (Rectangle left top width height) = Rectangle (left - across) (top - down) (width + 2 * across) (height + 2 * down)
        written' look pane = do
            pressed look pane (map slotOutline (slotsIn pane) <> concatMap dentsOf pane.items)
            for_ pane.items \case
                Fill area ink -> Window.fill window (pixels (inWindow pane area)) (colorOf look ink)
                Line{place, baseline, runs} -> traverse_ (run look pane place baseline) runs
                _ -> pure ()
        dentsOf = map (.outline) . linksOf
        isDark look = look.background.green < 128
        pressed look pane = Window.dent window density (isDark look) . map (inPixels density) . concatMap (tense 1 . pure . inWindow pane)
        chosen (number, pane) = do
            -- it goes with its line
            let placed = inPane (slid number pane [middle place | Just place <- [listToMaybe (concat [places | Scene.Glass places <- Map.elems pane.items] <> concat [places | Trace places <- Map.elems pane.items])]])
                traces = concat [poured (glassIn pane places) | Trace places <- Map.elems pane.items]
                glasses = [(Turn.itself number, item) | (item, Scene.Glass _) <- Map.toList pane.items]
                glass = concat (mapMaybe (`Map.lookup` bodies slosh) (filter (`Set.notMember` flying slosh) glasses))
            unless (null traces && null glasses) do
                Window.layer window
                -- the room around what is chosen is around its pane, too, but for where that goes under a sheet
                Window.clip window (pixels (let area = areaOf (8, 2) number pane in area{height = min (area.top + area.height) (minimum (1 / 0 : [edge' | edge' <- edges, edge' > area.top])) - area.top}))
                drops Shade [placed traces]
                case joinedTo number (placed glass) of
                    Nothing -> drops Glass [pulled (placed glass)]
                    Just (it, one) -> do
                        Window.clip window (pixels (surrounding (widened (8, 2) pane.frame.place) (Pointer.boundsOf it)))
                        drops Glass [one]
        edges = [(inWindow pane place).top | (_, pane) <- page, Shadow place _ <- Map.elems pane.items]
        middle place = place.top + place.height / 2
        -- a line at the edge is in both
        without above pane = above{items = Map.filter (all (`notElem` topsOf pane) . topOf above) above.items}
        topsOf pane = concatMap (topOf pane) (Map.elems pane.items)
        topOf pane = \case Line{place} -> [round (inWindow pane place).top :: Int]; _ -> []
        -- a pane from which what is at a place is as far down as its line is by now
        slid number pane = \case
            level : _ | Just sheet <- Ink.sheetOf wet number -> lowered (Ink.offsetAt sheet pane level) pane
            _ -> pane
        lowered by Pane{frame = Frame{name, place, scrolled}, items} = Pane{frame = Frame{name, place, scrolled = scrolled - by}, items}
        -- what isn't all print, in an area if it is clipped to one, with what is above its pane, which goes with its first line: first what is flat, and then the ink over it that isn't dry
        fed look area' above (number, pane) sheet = (dryPart, wetPart)
          where
            dryPart = do
                for_ [(area, color) | (area, color, 0) <- Ink.ruled sheet pane] \(area, color) -> Window.fill window (pixels (inWindow pane area)) (colorOf look color)
                traverse_ (written' look . lowered (Ink.offsetAt sheet pane (-1 / 0)) . (`without` pane)) above
                for_ sheet.passing \(line, way) -> let out = Pane (Frame "" (Rectangle 0 way.at 0 0) 0) Map.empty in pressed look out (dentsOf line) *> traverse_ (run look out line.place line.baseline) line.runs
                pressed look pane [slotOutline place{top = place.top + from, height = place.height + to - from} | place <- slotsIn pane, let from = Ink.offsetAt sheet pane place.top, let to = Ink.offsetAt sheet pane (place.top + place.height - 1)]
                for_ (Map.toList pane.items) \(item, one) -> pressed look (lowered (Ink.offsetOf sheet item) pane) (dentsOf one)
                for_ (Map.toList pane.items) \case
                    (item, Fill area color) | item > -1000 -> Window.fill window (pixels (inWindow (slid number pane [middle area]) area)) (colorOf look color)
                    (item, Line{place, baseline, runs})
                        | Ink.isAlive sheet item -> inRoom item (for_ runs (around look there place baseline))
                        | otherwise -> for_ runs (run look there place baseline)
                      where
                        there = lowered (Ink.offsetOf sheet item) pane
                    _ -> pure ()
            wetPart = do
                pool <- traverse poolOf sheet.turn
                let ruled = [(color, (pixels (inWindow pane area), alive)) | (area, color, alive) <- Ink.ruled sheet pane, alive > 0]
                for_ (nub (maybe [] (.inks) pool <> map fst ruled)) \color -> do
                    box <- Window.soaking window (colorOf look color) \ink width height box -> do
                        for_ [one | (color', one) <- ruled, color' == color] \(area, alive) -> Pool.fill area alive ink width height box
                        maybe (pure (nullPtr, 0)) (\one -> Pool.draw density sheet pane corner one color ink width height box) pool
                    traverse_ inked box
            inRoom item drawn = case (,) <$> area' <*> (sheet.turn >>= Map.lookup item . (.seenIn)) of
                Just (area, room) ->
                    let (from, to) = Ink.roomOf sheet pane room
                        inPane' level = level + pane.frame.place.top - pane.frame.scrolled
                        top = max area.top (inPane' from)
                     in Window.clip window (pixels area{top, height = max 0 (min (area.top + area.height) (inPane' to) - top)}) *> drawn <* Window.clip window (pixels area)
                Nothing -> drawn
            corner = cornerOf density pane
            poolOf change@Turn{} = do
                let is pool = pool.turn == (change.number, change.begun)
                old <- Map.lookup number <$> readIORef pools
                new <- Map.lookup number <$> readIORef next
                case (old, new) of
                    (Just pool, _) | is pool -> pure pool
                    (_, Just pool) | is pool -> kept (Pool.setOut sheet pool)
                    _ -> gathered painted window density pane sheet change old >>= id >>= kept
            kept pool = pool <$ modifyIORef' pools (Map.insert number pool) <* atomicModifyIORef' next (\pools' -> (Map.filterWithKey (\number' later -> number' /= number || later.turn /= pool.turn) pools', ()))
        -- what is around the ink of a run, and the pictures in it, which are of none
        around look pane place baseline it = do
            let glyphs = lettersOf fonts density pane baseline it
            adorned look pane place baseline it.style it.left (it.left + sum (map ((.advance) . fst) glyphs)) $ for_ glyphs \(glyph, (pen, level)) ->
                Letters.found letters window glyph.font glyph.index (it.style.size * density) pen level >>= \ink -> when (isNothing ink) (Letters.inRow letters window (it.style.size * density) [(glyph.font, glyph.index, (pen, level))] >>= \row -> Letters.draw window row (colorOf look it.style.ink))
        inPane pane = map \(Part blur slant place body) -> Part blur slant (inWindow pane place) (inWindow pane body)
        (page, over) = layers scene windows
        pulled = maybe id drawnTo pointer
        mouse = Pointer.onPixels density <$> pointer
        joinedTo number glass = do
            it <- mouse
            guard (it.over == Just number)
            (it,) <$> Pointer.joined it glass
        -- the glass of the pane that the mouse is over
        under it = concat [inPane (slid number pane [middle place | Scene.Glass (place : _) <- Map.elems pane.items]) glass | Just number <- [it.over], Just pane <- [Map.lookup number scene.panes], ((number', item), glass) <- Map.toList (bodies slosh), number' == number, Set.notMember (number', item) (flying slosh)]
        metal = case plain.metal of
            Look.Mercury -> Mercury
            Look.Pewter -> Pewter
    for_ page \(number, pane) -> unless (Ink.paneAbove (number + 1) == Just number && isJust (Ink.sheetOf wet (number + 1))) do
        let above = Ink.paneAbove number >>= (`lookup` page)
            place = pane.frame.place
            highest = if isNothing above then max place.top (Ink.highestOf pane - 1) else place.top
        -- the lines of the gutter go into the margin of the page
        case Ink.sheetOf wet number of
            Just sheet -> do
                let area = widened (8, 0) (foldr (surrounding . (.frame.place)) place{top = highest, height = place.top + place.height + maybe 0 (.below) sheet.turn - highest} above)
                Window.clip window (pixels area)
                uncurry (*>) (fed plain (Just area) above (number, pane) sheet)
            Nothing -> clipped (8, 0) number pane *> written' plain pane
        chosen (number, pane)
    Window.clip window (pixels (Rectangle 0 0 1e5 1e5))
    for_ page \(_, pane) -> for_ pane.items \case
        Shadow place strength | strength > 0 -> Window.shadow window density (isDark plain) strength (inPixels density (Part 0 unslanted (inWindow pane place{top = place.top - 9, height = 9}) place))
        _ -> pure ()
    for_ over \Layer{shapes, panes} -> do
        Window.layer window
        drops metal (map pulled shapes)
        let (reaching, others) = partition (\(number, pane) -> growing windows number || goesOn pane) panes
        let inks area (number, pane) = maybe (written' (afloat plain) pane, pure ()) (fed (afloat plain) area Nothing (number, pane)) (Ink.sheetOf wet number)
        unless (null reaching) do
            Window.writing window (for_ reaching \(number, pane) -> unless (growing windows number) (clipped (20, 5) number pane) *> fst (inks (if growing windows number then Nothing else Just (areaOf (20, 5) number pane)) (number, pane)))
            drops Written [concat shapes]
            for_ reaching \(number, pane) -> clipped (0, 0) number pane *> snd (inks Nothing (number, pane))
        for_ others \(number, pane) -> clipped (0, 0) number pane *> uncurry (*>) (inks (Just (areaOf (0, 0) number pane)) (number, pane))
        traverse_ chosen panes
    -- glass on its way from pane to pane is over them all
    for_ (Set.toList (flying slosh)) \(number, item) -> for_ ((,) <$> Turn.withGlass number scene <*> Map.lookup (number, item) (bodies slosh)) \(pane, glass) -> do
        Window.layer window
        drops Glass [pulled (inPane pane glass)]
    for_ mouse \it -> do
        Window.layer window
        when (isNothing (Pointer.joined it (under it))) (drops Glass [Pointer.shape it])
        -- its middle is all rim, so that it is seen on whatever is written there
        drops metal [Pointer.bead 3.4 it]
        Window.layer window
        drops Glass [Pointer.bead 1.4 it]
  where
    -- half a row at an end of a window goes around its rim
    goesOn pane = or [line.top < pane.frame.place.top || line.top + line.height > pane.frame.place.top + pane.frame.place.height | Line{place} <- Map.elems pane.items, let line = inWindow pane place]
    inPixels density (Part blur (top, bottom) place body) = Part (blur * density) (top * density, bottom * density) (scaled density place) (scaled density body)
    scaled by (Rectangle left top width height) = Rectangle (left * by) (top * by) (width * by) (height * by)
    surrounding one other = let (left, top) = (min one.left other.left, min one.top other.top) in Rectangle left top (max (one.left + one.width) (other.left + other.width) - left) (max (one.top + one.height) (other.top + other.height) - top)
    common one other = let (left, top) = (max one.left other.left, max one.top other.top) in Rectangle left top (max 0 (min (one.left + one.width) (other.left + other.width) - left)) (max 0 (min (one.top + one.height) (other.top + other.height) - top))
