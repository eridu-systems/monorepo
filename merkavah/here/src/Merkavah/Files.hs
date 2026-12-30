-- | Looking at files, for a model that sees text and stills.
--
-- 'view' shows the whole of a file. The others look closer at a part.
module Merkavah.Files (blob, view, pages, frames, watch, zoom, transcribe, spectrogram, Seconds) where

import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Attachment (copied, display)
import Merkavah.Me (Me, asMe)
import Merkavah.Viewing (Kind (..), Seconds, kindOf)
import Merkavah.Viewing qualified as Viewing
import Replumb.Display (Display (..))
import Replumb.Files (Glob, Path (..), filesFrom, literal, ls, only, pwd)
import Replumb.Files qualified
import System.FilePath ((</>))

-- | Shows a file: text with its lines numbered, a picture, a PDF's first pages as Markdown, or a video or GIF as eight frames, more where more moves. Several pictures are shown under their names, smaller the more they are: @view "*.png"@.
view :: Glob -> IO Display
view glob = do
    Path directory <- pwd
    paths <- ls glob
    case paths of
        [Path path] -> one (directory </> path)
        _ -> Stack . concat <$> mapM (\(Path path) -> (\shown -> [Plain (Text.pack path), shown]) . display <$> Viewing.thumbnail (length paths) (directory </> path)) paths
  where
    one path = do
        kind <- kindOf <$> ByteString.readFile path
        case kind of
            Document -> maybe (Plain "") display <$> Viewing.view 30_000 path
            _ | kind `elem` [Moving, Sound] -> maybe (Plain "") display <$> Viewing.view maxBound path
            _ -> Replumb.Files.view (literal path)

-- | The pages of a PDF from one number to another, as Markdown with LaTeX formulas: @pages (3, 5) "paper.pdf"@. What couldn't be read, or may be wrong, says so in square brackets.
pages :: (Int, Int) -> Glob -> IO Text
pages range glob = onOne "pages" glob (Viewing.pages range)

-- | At most so many frames of a video or GIF from one second to another, each under its time: the first, the last, and between them more where more moves: @frames 8 (2, 3.5) "clip.mp4"@. Fewer are larger. A stretch in which nothing moves has no frames of its own.
frames :: Int -> (Seconds, Seconds) -> Glob -> IO Display
frames most stretch glob = onOne "frames" glob (fmap display . Viewing.frames most (Just stretch))

-- | A video from one second to another as one watches it: at most so many frames, where it moves, and between them what is said, by which voice: @watch 8 (0, 60) "clip.mp4"@. It takes a tenth to a third as long as the stretch.
watch :: Int -> (Seconds, Seconds) -> Glob -> IO Display
watch most stretch glob = onOne "watch" glob (fmap display . Viewing.watch most stretch)

-- | A part of a picture in full size, by where it begins and how wide and high it is, each as a share of the whole: @zoom (0.5, 0, 0.5, 0.5) "map.png"@ is the upper right quarter. An SVG is drawn, as sharp as that needs.
zoom :: (Double, Double, Double, Double) -> Glob -> IO Display
zoom part glob = onOne "zoom" glob (fmap display . Viewing.zoom part)

-- | What is said in a sound or a video, by which voice and when. It takes a tenth to a third as long as the sound.
transcribe :: Glob -> IO Text
transcribe glob = onOne "transcribe" glob Viewing.transcribe

-- | The sound of a file or a video from one second to another as a picture, with time to the right and pitch up: @spectrogram (0, 10) "bee.ogg"@.
spectrogram :: (Seconds, Seconds) -> Glob -> IO Display
spectrogram stretch glob = onOne "spectrogram" glob (fmap display . Viewing.spectrogram stretch)

-- | A file that you were shown as @![a goat](ref:3f9a2c17)@, for whatever takes a path: @view (blob me "3f9a2c17")@. It is a copy.
blob :: Me -> Text -> Glob
blob me ref = filesFrom (asMe me \ledger _ -> pure <$> copied ledger ref)

onOne :: String -> Glob -> (FilePath -> IO a) -> IO a
onOne name glob action = do
    Path path <- only name glob
    Path directory <- pwd
    action (directory </> path)
