-- | What shows a statement or an agent is working: braille patterns taking turns, each resuming where it left off, at a phase of the one's own name so that those working together don't spin in step.
module Hekhal.Spinner (frameOf) where

import Data.Bits (shiftR, xor)
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word64)
import Hekhal.Internal.Spinner.Patterns (patterns)

turn :: Int
turn = 100

frames :: Seq (Seq Text)
frames = Seq.fromList (Seq.fromList <$> patterns)

-- | The frame the one with this name shows after this many ticks of the spinner, a tick being a tenth of a second.
frameOf :: Text -> Int -> Text
frameOf name ticks = Seq.index loop (shown `mod` Seq.length loop)
  where
    count = Seq.length frames
    position = ticks + fromIntegral (mix (Text.foldl' (\h c -> 33 * h + fromIntegral (fromEnum c)) 5381 name) `mod` fromIntegral (count * turn))
    (rounds, inRound) = position `divMod` (count * turn)
    loop = Seq.index frames (inRound `div` turn)
    shown = rounds * turn + inRound `mod` turn

mix :: Word64 -> Word64
mix = fold 33 . (* 0xc4ceb9fe1a85ec53) . fold 33 . (* 0xff51afd7ed558ccd) . fold 33
  where
    fold k x = x `xor` (x `shiftR` k)
