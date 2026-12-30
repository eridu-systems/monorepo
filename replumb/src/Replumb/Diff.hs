{-# LANGUAGE Trustworthy #-}

-- | A line diff of two texts, in hunks of three lines of context, shown as a unified diff.
module Replumb.Diff (
    FileDiff (..),
    Hunk (..),
    Line (..),
    diff,
) where

import Data.Array qualified as Array
import Data.Text (Text)
import Data.Text qualified as Text
import Replumb.Wire (FileDiff (..), Hunk (..), Line (..))

-- | The hunks that turn the first text into the second; none if they are equal.
diff :: Text -> Text -> [Hunk]
diff old new = hunks (edits (Text.lines old) (Text.lines new))

edits :: [Text] -> [Text] -> [Line]
edits old new = fmap Context prefix <> middle <> fmap Context suffix
  where
    prefix = fmap fst (takeWhile (uncurry (==)) (zip old new))
    afterPrefix = (drop (length prefix) old, drop (length prefix) new)
    suffix = reverse (fmap fst (takeWhile (uncurry (==)) (uncurry zip (both reverse afterPrefix))))
    (oldMiddle, newMiddle) = both (\side -> take (length side - length suffix) side) afterPrefix
    middle = longestCommonSubsequenceEdits oldMiddle newMiddle
    both f (a, b) = (f a, f b)

longestCommonSubsequenceEdits :: [Text] -> [Text] -> [Line]
longestCommonSubsequenceEdits old new = walk 0 0
  where
    oldCount = length old
    newCount = length new
    oldLines = Array.listArray (0, oldCount - 1) old
    newLines = Array.listArray (0, newCount - 1) new
    lengths = Array.array ((0, 0), (oldCount, newCount)) [((i, j), cell i j) | i <- [0 .. oldCount], j <- [0 .. newCount]] :: Array.Array (Int, Int) Int
    cell i j
        | i == oldCount || j == newCount = 0
        | oldLines Array.! i == newLines Array.! j = 1 + lengths Array.! (i + 1, j + 1)
        | otherwise = max (lengths Array.! (i + 1, j)) (lengths Array.! (i, j + 1))
    walk i j
        | i == oldCount = fmap Added (drop j new)
        | j == newCount = fmap Removed (drop i old)
        | oldLines Array.! i == newLines Array.! j = Context (oldLines Array.! i) : walk (i + 1) (j + 1)
        | lengths Array.! (i + 1, j) >= lengths Array.! (i, j + 1) = Removed (oldLines Array.! i) : walk (i + 1) j
        | otherwise = Added (newLines Array.! j) : walk i (j + 1)

contextLines :: Int
contextLines = 3

hunks :: [Line] -> [Hunk]
hunks = go 1 1 []
  where
    go oldAt newAt before = \case
        [] -> []
        line@(Context _) : rest -> go (oldAt + 1) (newAt + 1) (take contextLines (line : before)) rest
        changed ->
            let (body, rest) = collect changed
                leading = reverse before
                shown = leading <> body
                oldBegin = oldAt - length leading
                newBegin = newAt - length leading
                oldCount = length (filter (not . isAdded) shown)
                newCount = length (filter (not . isRemoved) shown)
                made = Hunk (start oldBegin oldCount) oldCount (start newBegin newCount) newCount shown
             in made : go (oldBegin + oldCount) (newBegin + newCount) [] rest
    start begin count = if count == 0 then begin - 1 else begin

    collect = \case
        [] -> ([], [])
        lines'@(Context _ : _)
            | quiet > 2 * contextLines || quiet == length lines' -> splitAt contextLines lines'
            | otherwise ->
                let (inside, rest) = splitAt quiet lines'
                    (body, remaining) = collect rest
                 in (inside <> body, remaining)
          where
            quiet = length (takeWhile isContext lines')
        line : rest -> let (body, remaining) = collect rest in (line : body, remaining)
    isContext = \case Context _ -> True; _ -> False
    isAdded = \case Added _ -> True; _ -> False
    isRemoved = \case Removed _ -> True; _ -> False
