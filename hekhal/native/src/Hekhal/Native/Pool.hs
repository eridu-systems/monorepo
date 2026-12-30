-- | The ink of what changes on a pane, as drops for all that is written there: hekhal_pool.c works out where each goes.
module Hekhal.Native.Pool (
    Pool (turn, inks),
    Letter (..),
    pour,
    setOut,
    draw,
    fill,
) where

import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import Foreign (ForeignPtr, FunPtr, Ptr, alloca, newForeignPtr, nullPtr, peek, withArray, withArrayLen, withForeignPtr)
import Foreign.C (CFloat (..), CInt (..))
import GHC.Float (double2Float)
import Hekhal.Internal.Ink (Becomes (..), Room, Sheet, Turn (..), Was (..))
import Hekhal.Internal.Ink qualified as Ink
import Hekhal.Internal.Liquid qualified as Liquid
import Hekhal.Native.Window (Window)
import Hekhal.Native.Window qualified as Window
import Hekhal.Scene (Ink, Pane)

data Drops

-- | Which change it is of, how long after that it set out, the inks there are, the rooms that any of it is in, the lines by their items, and where the corner of what the pane shows was, in pixels.
data Pool = Pool {turn :: (Int, Double), late :: Double, inks :: [Ink], rooms :: [Room], lines' :: Map Int Int, corner :: (Double, Double), drops :: ForeignPtr Drops}

-- | A letter in the texture of letters, where its left top corner is in the window in pixels, its part and the item of its line, how far on the next one is, which glyph of which font it is, how large, and where its baseline is.
data Letter = Letter {area :: Window.Rectangle, left, top :: Int, part, item :: Int, ink :: Ink, advance :: Double, glyph :: (Int, Int), size :: Double, level :: Int}

-- | The pool of a sheet's change, from the one before, letters that were print, and those that they become, with the corner of what the pane shows and the top and bottom of what is seen of it in pixels.
pour :: Window -> Double -> Sheet -> Turn -> (Double, Double) -> (Double, Double) -> Maybe Pool -> [Letter] -> [Letter] -> IO Pool
pour window density sheet turn corner@(left, top) (highest, lowest) old were become = do
    covered <- Window.covered window
    drops <-
        maybe ($ nullPtr) (withForeignPtr . (.drops)) old \from ->
            withArray (concatMap oldLine (maybe [] (inOrder . (.lines')) old)) \oldLines ->
                withArrayLen (concatMap numbers were) \befores before ->
                    withArrayLen (concatMap numbers become) \afters after ->
                        withArray (offsetsOf density sheet lines') \offsets ->
                            withArray (map float [Liquid.fluid.rate, Liquid.fluid.damping, Liquid.stretchy, usual, near, grows, 1]) \spring -> withArray (map (float . Ink.paceOf turn) [0 .. parts - 1]) \paces -> withArray [fromIntegral (length (takeWhile (/= room) rooms)) | room <- turn.rooms <> [(Nothing, Nothing)]] \roomsOf ->
                                hekhal_pool_pour covered (fromIntegral Window.lettersSize) from (float (maybe 0 (\pool -> turn.begun - snd pool.turn - pool.late) old)) (float sheet.dries) oldLines (float (left - wasLeft)) (float (top - wasTop)) before (fromIntegral (befores `div` 13)) after (fromIntegral (afters `div` 13)) offsets (fromIntegral parts) paces roomsOf spring (float density) (float highest) (float lowest)
                                    >>= newForeignPtr hekhal_pool_free
    pure Pool{turn = (turn.number, turn.begun), late = 0, inks, rooms, lines', corner, drops}
  where
    (usual, near, grows) = Liquid.slowing
    (wasLeft, wasTop) = maybe corner (.corner) old
    lines' = Map.fromList (zip (map (.item) turn.becomes) [0 ..])
    inks = nub (maybe [] (.inks) old <> inksOf were <> inksOf become)
    inksOf = map (.ink)
    rooms = nub (maybe [] (.rooms) old <> turn.rooms)
    numberOf ink = length (takeWhile (/= ink) inks)
    parts = maximum (0 : [part + 1 | Was{part} <- turn.was] <> [part + 1 | Becomes{part = Just part} <- turn.becomes] <> [part + 1 | (Just part, _) <- Map.elems turn.parts])
    -- by the item: how much further down it is, its part, and the line that it goes on as
    oldLine item = case Map.lookup item turn.parts of
        Just (Just part, down) -> [float (down * density), fromIntegral part, -1]
        Just (Nothing, down) | Just index <- Map.lookup item lines' -> [float (down * density), -1, fromIntegral index]
        _ -> [0, -1, -1]
    numbers one = map fromIntegral [one.area.left, one.area.top, one.area.width, one.area.height, one.left, one.top, one.part, fromMaybe 0 (Map.lookup one.item lines'), numberOf one.ink] <> [float one.advance, fromIntegral (65536 * fst one.glyph + snd one.glyph), float one.size, fromIntegral one.level]

-- | One that was only worked out by now, and sets out now.
setOut :: Sheet -> Pool -> Pool
setOut sheet pool = pool{late = Ink.time sheet - snd pool.turn}

-- | Draws the drops of an ink into pixels of the window, as 'Window.soaking' has them, with the corner of what the pane shows at a place in pixels, and is where the letters are that go whole.
draw :: Double -> Sheet -> Pane -> (Double, Double) -> Pool -> Ink -> Ptr Word8 -> CInt -> CInt -> Ptr CInt -> IO (Ptr CFloat, CInt)
draw density sheet pane (left, top) pool ink pixels width height box =
    withForeignPtr pool.drops \drops -> withArray (offsetsOf density sheet pool.lines') \offsets -> withArray (concat [[inWindow from, inWindow to] | (from, to) <- map (Ink.roomOf sheet pane) pool.rooms]) \rooms -> do
        hekhal_pool_draw drops time (float sheet.dries) (float density) offsets rooms across down number pixels width height box
        alloca \count -> do
            letters <- hekhal_pool_letters drops time (float sheet.dries) offsets rooms across down number count
            (letters,) <$> peek count
  where
    time = float (Ink.time sheet - snd pool.turn - pool.late)
    (across, down) = (whole (left - fst pool.corner), whole (top - snd pool.corner))
    number = fromIntegral (length (takeWhile (/= ink) pool.inks))
    inWindow down' = float (top + down' * density)
    whole by = fromIntegral (round by :: Int)

-- | Draws an area of the window that is a line of ink, so much alive.
fill :: Window.Rectangle -> Double -> Ptr Word8 -> CInt -> CInt -> Ptr CInt -> IO ()
fill area alive pixels width height = hekhal_pool_fill (float alive) pixels width height (fromIntegral area.left) (fromIntegral area.top) (fromIntegral area.width) (fromIntegral area.height)

offsetsOf :: Double -> Sheet -> Map Int Int -> [CFloat]
offsetsOf density sheet = map (float . (* density) . Ink.offsetOf sheet) . inOrder

-- | The items by their numbers.
inOrder :: Map Int Int -> [Int]
inOrder lines' = Map.elems (Map.fromList [(index, item) | (item, index) <- Map.toList lines'])

float :: Double -> CFloat
float = CFloat . double2Float

foreign import ccall hekhal_pool_pour :: Ptr Word8 -> CInt -> Ptr Drops -> CFloat -> CFloat -> Ptr CFloat -> CFloat -> CFloat -> Ptr CFloat -> CInt -> Ptr CFloat -> CInt -> Ptr CFloat -> CInt -> Ptr CFloat -> Ptr CInt -> Ptr CFloat -> CFloat -> CFloat -> CFloat -> IO (Ptr Drops)

foreign import ccall unsafe hekhal_pool_draw :: Ptr Drops -> CFloat -> CFloat -> CFloat -> Ptr CFloat -> Ptr CFloat -> CFloat -> CFloat -> CInt -> Ptr Word8 -> CInt -> CInt -> Ptr CInt -> IO ()

foreign import ccall unsafe hekhal_pool_letters :: Ptr Drops -> CFloat -> CFloat -> Ptr CFloat -> Ptr CFloat -> CFloat -> CFloat -> CInt -> Ptr CInt -> IO (Ptr CFloat)

foreign import ccall unsafe hekhal_pool_fill :: CFloat -> Ptr Word8 -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> Ptr CInt -> IO ()

foreign import ccall "&hekhal_pool_free" hekhal_pool_free :: FunPtr (Ptr Drops -> IO ())
