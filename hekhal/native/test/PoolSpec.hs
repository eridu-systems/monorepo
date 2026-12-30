-- | Tests of the ink of what changes, with letters that are rectangles.
module PoolSpec (tests) where

import Data.Word (Word8)
import Foreign (Ptr, nullPtr, peek, peekArray, withArray, withArrayLen)
import Foreign.C (CFloat (..), CInt (..))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "pool"
        [ HUnit.testCase "it begins as what there was, and ends as what is to be" $ do
            pool <- poured nullPtr 0 [(2, 10, 5, 4), (12, 10, 3, 8)] [(30, 20, 6, 6), (2, 12, 4, 7), (50, 2, 1, 9)]
            shownAt 0 pool >>= (@?= filled [(2, 10, 5, 4), (12, 10, 3, 8)])
            shownAt 9 pool >>= (@?= filled [(30, 20, 6, 6), (2, 12, 4, 7), (50, 2, 1, 9)])
            hekhal_pool_free pool
        , HUnit.testCase "what is there already stays print" $ do
            pool <- poured nullPtr 0 [(2, 10, 5, 4), (12, 10, 3, 8)] [(2, 10, 5, 4), (20, 10, 3, 8)]
            alive <- map snd <$> pixelsAt 0.04 pool
            [alive !! (row * width + column) | (row, column) <- [(10, 2), (13, 6)]] @?= [0, 0]
            any (> 0) alive @?= True
            hekhal_pool_free pool
        , HUnit.testCase "a letter that goes elsewhere goes whole, and one that is changed goes as ink" $ do
            moved <- poured nullPtr 0 [(2, 10, 5, 4)] [(2, 20, 5, 4)]
            shown <- shownAt 0.015 moved
            shown `elem` [filled [(2, top, 5, 4)] | top <- [11 .. 19]] @?= True
            changed <- poured nullPtr 0 [(2, 10, 5, 4)] [(2, 20, 4, 5)]
            shown' <- shownAt 0.015 changed
            shown' `elem` [filled [(2, top, wide, 20 / wide)] | top <- [10 .. 20], wide <- [4, 5]] @?= False
            mapM_ hekhal_pool_free [moved, changed]
        , HUnit.testCase "a line that is pushed out at the top goes there whole, and so does one that comes back" $ do
            out <- poured nullPtr 0 [(2, 2, 5, 4), (2, 12, 3, 8)] [(2, 0, 3, 8)]
            shown <- shownAt 0.015 out
            shown `elem` [filled [(2, top, 5, 4), (2, top + 10, 3, 8)] | top <- [-9 .. 1]] @?= True
            back <- poured nullPtr 0 [(2, 0, 3, 8)] [(2, 2, 5, 4), (2, 12, 3, 8)]
            shown' <- shownAt 0.015 back
            shown' `elem` [filled [(2, top, 5, 4), (2, top + 10, 3, 8)] | top <- [-9 .. 1]] @?= True
            mapM_ hekhal_pool_free [out, back]
        , HUnit.testCase "one that is changed on the way goes on from where it is" $ do
            first <- poured nullPtr 0 [(2, 10, 5, 4)] [(40, 10, 5, 4)]
            second <- poured first 0.02 [] [(2, 10, 5, 4)]
            (,) <$> shownAt 0.02 first <*> shownAt 0 second >>= uncurry (@?=)
            shownAt 9 second >>= (@?= filled [(2, 10, 5, 4)])
            mapM_ hekhal_pool_free [first, second]
        , HUnit.testCase "wet ink that stays where it is goes on as if nothing else had changed" $ do
            first <- poured nullPtr 0 [] [(2, 10, 5, 4)]
            second <- poured first 0.1 [] [(2, 10, 5, 4), (40, 10, 3, 8)]
            (,) <$> pixelsAt 0.2 first <*> pixelsAt 0.1 second >>= \(one, other) -> leftOf one @?= leftOf other
            mapM_ hekhal_pool_free [first, second]
        , HUnit.testCase "what was nothing is written, and what is to be nothing goes" $ do
            new <- poured nullPtr 0 [] [(2, 10, 5, 4)]
            shownAt 0 new >>= (@?= filled [])
            shownAt 9 new >>= (@?= filled [(2, 10, 5, 4)])
            old <- poured new 9 [] []
            shownAt 0 old >>= (@?= filled [(2, 10, 5, 4)])
            shownAt 9 old >>= (@?= filled [])
            mapM_ hekhal_pool_free [new, old]
        , HUnit.testCase "a letter that has more ink a part of a pixel further on is still whole once it is dry, and goes" $ do
            let glyph wide high = [numbersOf 7 (2, 31 - high, wide, high)]
            small <- pouring nullPtr 0 (map numbers [(2, 1, 1, 1)]) (glyph 1 1)
            large <- pouring small 0.1 [] (glyph 60 30)
            gone <- pouring large 9 [] []
            shownAt 0 gone >>= (@?= filled [(2, 1, 60, 30)])
            mapM_ hekhal_pool_free [small, large, gone]
        , HUnit.testCase "ink of ten times the pace is dry in a tenth of the time, and stays so beside other ink" $ do
            let (typed, said) = ((2, 10, 5, 4), (40, 10, 3, 8))
            quick <- paced 10 nullPtr 0 [] [numbers typed]
            slow <- poured nullPtr 0 [] [typed]
            (,) <$> pixelsAt 0.11 quick <*> pixelsAt 9 slow >>= \(one, other) -> one @?= other
            (@?= False) . (== filled [typed]) =<< shownAt 0.05 slow
            both <- poured quick 0.05 [] [typed, said]
            (,) <$> pixelsAt 0.06 both <*> pixelsAt 0.11 quick >>= \(one, other) -> leftOf one @?= leftOf other
            mapM_ hekhal_pool_free [quick, slow, both]
        , HUnit.testCase "all of a change is ink at once, and only what is in its room is seen, whether it goes whole or not" $ do
            let (one, other) = ((2, 10, 5, 4), (40, 10, 3, 8))
            new <- poured nullPtr 0 [] [one, other]
            inks <- map fst <$> pixelsAt 0.05 new
            [any (> 100) [inks !! (row * width + column) | row <- [10 .. 13], column <- columns] | columns <- [[2 .. 6], [40 .. 42]]] @?= [True, True]
            moved <- poured nullPtr 0 [(2, 20, 5, 4)] [one]
            let cut (left, _, wide, _) = filled [(left, 12, wide, 1)]
            mapM (fmap (map fst) . seenBetween (12, 13) 9) [new, moved] >>= (@?= [zipWith max (cut one) (cut other), cut one])
            mapM_ hekhal_pool_free [new, moved]
        ]
  where
    width = 64 :: Int
    height = 32 :: Int
    dries = 0.7
    -- all in one part and on one line, whose letters have all that is covered
    poured old time befores afters = pouring old time (map numbers befores) (map numbers afters)
    pouring = paced 1
    paced pace old time befores afters =
        withArray [0] \rooms ->
            withArray (replicate (width * height) 255) \covered -> withArray [0, 0, -1] \lines' -> withArray [0] \offsets -> withArray [50, 0.73, 0.5, 130, 30, 0.585, 1] \liquid -> withArray [pace] \paces ->
                withArrayLen (concat befores) \size before -> withArrayLen (concat afters) \size' after ->
                    hekhal_pool_pour covered (fromIntegral width) old time dries lines' 0 0 before (fromIntegral (size `div` 13)) after (fromIntegral (size' `div` 13)) offsets 1 paces rooms liquid 1 0 (fromIntegral height)
    numbers letter@(_, _, wide, high) = numbersOf (64 * wide + high) letter
    numbersOf sign (left, top, wide, high) = [0, 0, wide, high, left, top, 0, 0, 0, wide, sign, 12, top + high]
    -- how much ink each pixel has, and how much of it is alive, with the letters that go whole
    pixelsAt :: CFloat -> Ptr Pool -> IO [(Word8, Word8)]
    pixelsAt = seenBetween (-1 / 0, 1 / 0)
    seenBetween (from, to) time pool = withArray (replicate (4 * width * height) 0) \pixels -> withArray [from, to] \rooms -> withArray [0] \offsets -> withArray [0, 0, 0, 0] \box -> withArray [0] \count -> do
        hekhal_pool_draw pool time dries 1 offsets rooms 0 0 0 pixels (fromIntegral width) (fromIntegral height) box
        letters <- hekhal_pool_letters pool time dries offsets rooms 0 0 0 count
        size <- peek count
        whole <- quads <$> peekArray (9 * fromIntegral size) letters
        drops <- chunks <$> peekArray (4 * width * height) pixels
        pure [(ink + if null on then 0 else 128, alive + sum on) | ((row, column), (ink, alive)) <- zip places drops, let on = [round (128 * lives) | (wide, high, left, top, lives) <- whole, within (left, top, wide, high) row column]]
    quads = \case _ : _ : wide : high : left : top : _ : _ : alive : more -> (wide, high, left, top, alive) : quads more; _ -> []
    chunks = \case ink : alive : _ : _ : more -> (ink, alive) : chunks more; _ -> []
    within (left, top, wide, high) row column = column >= left && column < left + wide && row >= top && row < top + high
    places = [(row, column) | row <- [0 .. fromIntegral height - 1 :: CFloat], column <- [0 .. fromIntegral width - 1 :: CFloat]]
    leftOf = map (take 20) . takeWhile (not . null) . iterate (drop width) . take (width * height)
    shownAt time pool = map fst <$> pixelsAt time pool
    filled :: [(CFloat, CFloat, CFloat, CFloat)] -> [Word8]
    filled letters = [if any (\letter -> within letter row column) letters then 128 else 0 | (row, column) <- places]

data Pool

foreign import ccall hekhal_pool_pour :: Ptr Word8 -> CInt -> Ptr Pool -> CFloat -> CFloat -> Ptr CFloat -> CFloat -> CFloat -> Ptr CFloat -> CInt -> Ptr CFloat -> CInt -> Ptr CFloat -> CInt -> Ptr CFloat -> Ptr CInt -> Ptr CFloat -> CFloat -> CFloat -> CFloat -> IO (Ptr Pool)

foreign import ccall unsafe hekhal_pool_draw :: Ptr Pool -> CFloat -> CFloat -> CFloat -> Ptr CFloat -> Ptr CFloat -> CFloat -> CFloat -> CInt -> Ptr Word8 -> CInt -> CInt -> Ptr CInt -> IO ()

foreign import ccall unsafe hekhal_pool_letters :: Ptr Pool -> CFloat -> CFloat -> Ptr CFloat -> Ptr CFloat -> CFloat -> CFloat -> CInt -> Ptr CInt -> IO (Ptr CFloat)

foreign import ccall unsafe hekhal_pool_free :: Ptr Pool -> IO ()
