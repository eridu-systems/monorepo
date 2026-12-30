-- | Checks the texts that agents read: a skill has 10000 characters at most, and every source file says what it is for in a comment atop it: @texts-check TREE@.
module Main (main) where

import Data.Char (isAlphaNum, isSpace)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text
import System.Directory (doesDirectoryExist, listDirectory, pathIsSymbolicLink)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath (makeRelative, splitDirectories, takeExtension, (</>))
import System.IO (stderr)

main :: IO ()
main = do
    [tree] <- getArgs
    wrong <- concat <$> (traverse (\file -> faults (makeRelative tree file) <$> Text.readFile file) . filter (isText . makeRelative tree) =<< filesBelow tree)
    if null wrong then pure () else Text.hPutStrLn stderr (Text.intercalate "\n" wrong) >> exitFailure

filesBelow :: FilePath -> IO [FilePath]
filesBelow path = do
    link <- pathIsSymbolicLink path
    directory <- doesDirectoryExist path
    if
        | link -> pure []
        | directory -> concat <$> (traverse (filesBelow . (path </>)) =<< listDirectory path)
        | otherwise -> pure [path]

isText :: FilePath -> Bool
isText file = isSkill file || takeExtension file `elem` [".hs", ".nix", ".py", ".sh"] && "fixtures" `notElem` splitDirectories file

isSkill :: FilePath -> Bool
isSkill file = case splitDirectories file of
    ["config", "nixos", "skills", _, "SKILL.md"] -> True
    _ -> False

faults :: FilePath -> Text -> [Text]
faults file text
    | isSkill file = [Text.pack file <> " has " <> Text.pack (show size) <> " characters, more than " <> Text.pack (show limit) | size > limit]
    | otherwise = [Text.pack file <> " doesn't start with a doc comment" | not documented]
  where
    size = Text.length (Text.drop 5 (snd (Text.breakOn "\n---\n" text)))
    documented
        | takeExtension file == ".hs" = any (says "-- |") (takeWhile (not . Text.isPrefixOf "module ") (Text.lines text))
        | otherwise = any (\line -> says "#" line || says "\"\"\"" line) (take 1 (dropWhile (\line -> "#!" `Text.isPrefixOf` line || Text.all isSpace line) (Text.lines text)))
    says mark = maybe False (Text.any isAlphaNum) . Text.stripPrefix mark

-- | A skill that is over it is cut, by what the code or another text says already, and the number stays.
limit :: Int
limit = 10000
