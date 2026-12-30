-- | PDFs as Markdown with LaTeX formulas, read from their own glyphs.
module Merkavah.Viewing.PDF (Page (..), Place (..), Reason (..), pages, together) where

import Control.Concurrent.STM (atomically)
import Control.Exception (evaluate)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Encoding.Error qualified as Text
import Data.Text.IO qualified as Text
import Merkavah.Viewing.PDF.Internal.Document (Reason (..), document, markdownOf)
import Merkavah.Viewing.PDF.Internal.Document qualified as Document
import Merkavah.Viewing.PDF.Internal.Links qualified as Links
import Merkavah.Viewing.PDF.Internal.Trace (Area (..))
import Merkavah.Viewing.PDF.Internal.Trace qualified as Trace
import System.Exit (ExitCode (..))
import System.IO (hClose)
import System.IO.Temp (withSystemTempFile)
import System.Process.Typed qualified as Process

-- | Lengths are in points, 1/72 of an inch.
data Page = Page
    { number :: Int
    , width, height :: Double
    , markdown :: Text
    -- ^ what couldn't be read or is unsure is said there, in square brackets, with its place
    , figures :: [Place]
    , glyphs :: Int
    , leftOut :: Map Reason Int
    -- ^ how many of the glyphs aren't in the Markdown
    }
    deriving stock (Show)

-- | A box on a page, from the page's upper left corner.
data Place = Place {left, top, right, bottom :: Double}
    deriving stock (Eq, Show)

-- | The Markdown of pages one after the other, each under its number.
together :: [Page] -> Text
together = Text.intercalate "\n\n" . map \page -> "[page " <> Text.pack (show page.number) <> "]\n\n" <> page.markdown

-- | The pages of the PDF at the path, or what MuPDF's @mutool@, which has to be on the PATH, says is wrong with it.
pages :: FilePath -> IO (Either Text [Page])
pages path = withSystemTempFile "links.js" \script handle -> do
    Text.hPutStr handle Links.script
    hClose handle
    Process.withProcessWait (Process.setStdout Process.byteStringOutput (Process.setStderr Process.nullStream (Process.proc "mutool" ["run", script, path]))) \linking -> do
        (code, traced, complaint) <- Process.withProcessWait mutool \process -> do
            -- read while mutool writes, and whole before its pipe is closed
            traced <- Trace.pages <$> LazyByteString.hGetContents (Process.getStdout process)
            _ <- evaluate (sum [length p.glyphs + length p.rules + length p.pictures | p <- traced])
            (,,) <$> Process.waitExitCode process <*> pure traced <*> atomically (Process.getStderr process)
        links <- Links.links <$> atomically (Process.getStdout linking)
        pure case code of
            ExitSuccess -> Right (map page (document links traced))
            ExitFailure _ -> Left (Text.strip (decoded complaint))
  where
    mutool = Process.setStdout Process.createPipe (Process.setStderr Process.byteStringOutput (Process.proc "mutool" ["trace", path]))
    decoded = Text.decodeUtf8With Text.lenientDecode . LazyByteString.toStrict
    page p = Page{number = p.number, width = p.width, height = p.height, markdown = markdownOf p, figures = [Place{left = a.left, top = p.height - a.top, right = a.right, bottom = p.height - a.bottom} | a <- p.figures], glyphs = p.glyphs, leftOut = Map.map length p.leftOut <> Map.fromList [(Document.Unread, length p.lost) | not (null p.lost)]}
