-- | What a statement shows, as a widget.
module Hekhal.Replumb.Shown (
    display,
) where

import Data.Char (isSpace)
import Data.List (intersperse)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Dub.Markdown (Markdown (..), link, literal)
import Hekhal.Internal.Terminal.Stream qualified as Stream
import Hekhal.View (Span (..), Style (..), plainStyle)
import Hekhal.Widget (Printed (..), Some (..), Words (..), markdown)
import Replumb.Wire (Display, Entry (..), FileDiff (..), label)
import Replumb.Wire qualified as Display
import System.FilePath ((</>))

-- | Nothing of what has nothing in it but blank space. The paths of a grid are links to the files.
display :: Display -> Maybe Some
display = \case
    Display.Plain text -> unlessBlank text (Some (Printed (Stream.spans (Stream.write (Text.dropWhileEnd (== '\n') text) Stream.empty))))
    Display.Prose text -> unlessBlank text (markdown text)
    Display.Haskell text -> unlessBlank text (markdown ("```haskell\n" <> Text.dropWhileEnd (== '\n') text <> "\n```"))
    Display.Grid directory entries -> unlessNull entries (let Markdown text = mconcat (intersperse " " [link (literal (label entry)) (Text.pack ("file:" <> directory </> entry.path)) | entry <- entries]) in markdown text)
    Display.Table rows -> unlessNull rows (markdown (Text.unlines (map rowOf (heading rows <> map (map cellOf) rows))))
    Display.Diff changes -> unlessNull changes (Some (Printed (concatMap changedLines changes)))
    Display.Stack displays -> let shown = mapMaybe display displays in unlessNull shown (Some shown)
    picture@Display.Picture{} -> Just (Some (Words (Display.plain picture)))
  where
    unlessBlank text shown = if Text.all isSpace text then Nothing else Just shown
    unlessNull list shown = if null list then Nothing else Just shown
    rowOf cells = "| " <> Text.intercalate " | " cells <> " |"
    -- Markdown's tables have a heading, which is left out where it is empty
    heading rows = let columns = maximum (0 : map length rows) in [replicate columns "", replicate columns "---"]

cellOf :: Display -> Text
cellOf = \case
    Display.Prose text -> Text.replace "|" "\\|" (oneLine text)
    Display.Haskell text | not (Text.any (`elem` ("`|" :: String)) text) -> "`" <> oneLine text <> "`"
    other -> let Markdown text = literal (oneLine (Display.plain other)) in text
  where
    oneLine = Text.unwords . Text.words

changedLines :: FileDiff -> [[Span]]
changedLines change = [[Span plainStyle{bold = True} (Text.pack path)] | Just path <- [change.path]] <> [[Span plainStyle line] | hunk <- change.hunks, line <- Text.lines (Text.show hunk)]
