-- | @pdf-measure PDF…@: how many formulas of PDFs come back the same when TeX typesets what they are read as: for each PDF a line for every formula that doesn't, and one with the numbers. @pdf-measure symbols@ makes @src/Merkavah/Viewing/PDF/symbols.tsv@.
module Main (main) where

import Compare (compared, unlike)
import Data.Foldable (for_)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Merkavah.Viewing.PDF.Internal.Document (Page (..), document)
import Merkavah.Viewing.PDF.Internal.Symbols (Meaning (..), Role (..))
import Merkavah.Viewing.PDF.Internal.Symbols qualified as Symbols
import Merkavah.Viewing.PDF.Internal.Text (Formula (..))
import Merkavah.Viewing.PDF.Internal.Trace (Glyph (..))
import Merkavah.Viewing.PDF.Internal.Trace qualified as Trace
import Symbols (symbols)
import System.Environment (getArgs)
import System.Process.Typed (proc, readProcessStdout_)

main :: IO ()
main =
    getArgs >>= \case
        ["symbols"] -> symbols
        paths -> mapM_ measured paths

measured :: FilePath -> IO ()
measured path = do
    traced <- Trace.pages <$> readProcessStdout_ (proc "mutool" ["trace", path])
    let formulas = concatMap (.formulas) (document mempty traced)
        mathematics = Set.fromList [g.order | p <- traced, g <- p.glyphs, g.level, isMathematics g]
        share some = percent (Set.size (Set.intersection mathematics (Set.fromList (concatMap (.marks) some)))) (Set.size mathematics)
    results <- zip formulas <$> compared traced formulas
    for_ results \(f, difference) -> for_ difference \d -> Text.putStrLn (Text.intercalate "\t" [if f.doubtful then "marked" else "WRONG", Text.take 300 (unlike d), f.latex])
    let same = [f | (f, Nothing) <- results]
        marked = length [() | (f, Just _) <- results, f.doubtful]
    Text.putStrLn (Text.pack path <> ": " <> shown (length same) <> " of " <> shown (length results) <> " formulas the same (" <> percent (length same) (length results) <> "), " <> shown marked <> " of the others marked; " <> share same <> " of the glyphs of mathematics are in those that are the same, " <> share formulas <> " in any")
  where
    shown = Text.pack . show
    percent a b = Text.pack (show (fromIntegral (round (1000 * fromIntegral a / fromIntegral (max 1 b) :: Double) :: Int) / 10 :: Double)) <> "%"

-- | Whether a glyph is of a font of mathematics. cmr10 has the brackets and stops for text too.
isMathematics :: Glyph -> Bool
isMathematics g = case Symbols.meaning (Symbols.fontOf g.font) g of
    Just Meaning{role = Letter _} -> False
    Just Meaning{latex} -> latex `notElem` (["(", ")", "[", "]", ":", ";", "!"] :: [Text])
    Nothing -> True
