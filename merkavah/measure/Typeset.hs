-- | Formulas typeset by TeX and traced, one on a page.
module Typeset (Typeset (..), typeset) where

import Data.ByteString.Lazy qualified as ByteString
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Encoding.Error qualified as Text
import Data.Text.IO qualified as Text
import Merkavah.Viewing.PDF.Internal.Trace (Glyph (..), Page (..))
import Merkavah.Viewing.PDF.Internal.Trace qualified as Trace
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed (proc, readProcessStdout, readProcess_, setWorkingDir)

-- | Its page, and how far it is above and below its baseline, in points.
data Typeset = Typeset {page :: Page, height, depth :: Double}

-- | Each formula as it is typeset, or what TeX says is wrong with it. The formulas are what stands in a horizontal box, and the preamble what comes before the document.
typeset :: Text -> [Text] -> IO [Either Text Typeset]
typeset preamble formulas = withSystemTempDirectory "typeset" \directory -> do
    Text.writeFile (directory </> "formulas.tex") (Text.unlines (["\\nonstopmode", preamble, "\\begin{document}"] <> zipWith page [1 :: Int ..] (map (\formula -> if closed formula then formula else "x") formulas) <> ["\\end{document}"]))
    (_, output) <- readProcessStdout (setWorkingDir directory (proc "pdflatex" ["-interaction=nonstopmode", "formulas.tex"]))
    let sections = sectionsOf (decoded output)
    made <- doesFileExist (directory </> "formulas.pdf")
    if not made
        then ioError (userError ("TeX made nothing: " <> Text.unpack (Text.takeEnd 600 (decoded output))))
        else do
            (trace, _) <- readProcess_ (setWorkingDir directory (proc "mutool" ["trace", "formulas.pdf", "1-N"]))
            let traced = Map.fromList (map numbered (Trace.pages trace))
            pure [if closed formula then together (Map.lookup n traced) (Map.lookup n sections) else Left "a group or a comment that doesn't end" | (n, formula) <- zip [1 ..] formulas]
  where
    decoded = Text.decodeUtf8With Text.lenientDecode . ByteString.toStrict
    together (Just p) (Just (Right (height, depth))) = Right Typeset{page = p, height, depth}
    together _ (Just (Left failure)) = Left failure
    together _ _ = Left "no page"
    -- the formula's number is at the top of its page
    numbered p =
        let (top, formula) = List.partition (\g -> g.y > p.height - 72 - 20) p.glyphs
         in (sum [digit * 10 ^ place | (place, g) <- zip [0 :: Int ..] (reverse top), (digit, _) <- reads (Text.unpack g.unicode)], p{glyphs = formula})
    -- A paragraph's end resets TeX's count of errors, of which it stands a hundred.
    page n formula =
        Text.unlines
            [ "\\message{^^J@@" <> Text.pack (show n) <> "^^J}\\setbox1\\vbox{\\noindent x\\par}"
            , "\\begingroup\\setbox0\\hbox{" <> formula <> "}\\message{^^J@size \\the\\ht0 \\the\\dp0^^J}\\shipout\\vbox{\\vbox to100pt{\\hbox{\\normalfont " <> Text.pack (show n) <> "}\\vfil}\\nointerlineskip\\hbox{\\kern50pt\\box0}}\\endgroup"
            ]

-- | What TeX says of each formula: a failure, or its height and depth.
sectionsOf :: Text -> Map Int (Either Text (Double, Double))
sectionsOf output = Map.fromList [(n, result (Text.lines section)) | section <- drop 1 (Text.splitOn "\n@@" output), [(n, _)] <- [reads (Text.unpack (Text.takeWhile (/= '\n') section))]]
  where
    result ls
        | failure : context <- dropWhile (not . ("! " `Text.isPrefixOf`)) ls = Left (Text.unwords (failure : take 2 context))
        | size : _ <- [rest | Just rest <- map (Text.stripPrefix "@size ") ls], [height, depth] <- [v | part <- Text.splitOn "pt" size, (v, _) <- reads (Text.unpack part)] = Right (height, depth)
        | otherwise = Left "no size"

-- | Whether what follows the formula is still outside of it.
closed :: Text -> Bool
closed = go (0 :: Int) . Text.unpack
  where
    go depth = \case
        '\\' : _ : rest -> go depth rest
        '%' : _ -> False
        '{' : rest -> go (depth + 1) rest
        '}' : rest -> depth > 0 && go (depth - 1) rest
        _ : rest -> go depth rest
        [] -> depth == 0
