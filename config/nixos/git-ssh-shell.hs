-- | The forced command of the user @git@ (git-ssh.nix): git's transport and the merge runner's commands, on repositories below the root that it is given.
module Main (main) where

import Data.Bifunctor (first)
import Data.Char (isDigit, isSpace)
import Data.List (isPrefixOf, stripPrefix)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import System.Environment (getArgs, getEnvironment)
import System.Exit (die)
import System.FilePath (normalise, splitDirectories)
import System.Posix.Process (executeFile)

main :: IO ()
main = do
    [root] <- getArgs
    environment <- Map.fromList <$> getEnvironment
    case allowed root =<< wordsOf (fromMaybe "" (Map.lookup "SSH_ORIGINAL_COMMAND" environment)) of
        Nothing -> die "git: only git's own transport and the merge runner's commands run here, on the repositories"
        Just arguments -> executeFile "git" True arguments (Just (Map.toList (identity <> environment)))
  where
    identity = Map.fromList [("GIT_" <> role <> field, value) | role <- ["AUTHOR", "COMMITTER"], (field, value) <- [("_NAME", "merge-runner"), ("_EMAIL", "merge-runner@eridu.systems")]]

-- | What git is run with for a command.
allowed :: FilePath -> [String] -> Maybe [String]
allowed root = \case
    ["git-upload-pack", path] | isRepository path -> Just ["upload-pack", path]
    ["git-receive-pack", path] | isRepository path -> Just ["receive-pack", path]
    "git" : "-C" : path : arguments | isRepository path, isMergeRunners arguments -> Just ("-C" : path : arguments)
    _ -> Nothing
  where
    isRepository path = case stripPrefix (splitDirectories root) (splitDirectories (normalise path)) of
        Just below@(_ : _) -> not (any (`elem` ["..", "passwords.git"]) below)
        _ -> False

-- | Each whole, as an option such as log's @--output@ writes files.
isMergeRunners :: [String] -> Bool
isMergeRunners = \case
    ["rev-parse", "refs/heads/main"] -> True
    ["merge-base", "--is-ancestor", old, new] -> isCommit old && isCommit new
    ["update-ref", "refs/ci/live", commit] -> isCommit commit
    "log" : "--format=%an" : commits : "--" : _ | (old, '.' : '.' : new) <- break (== '.') commits -> isCommit old && isCommit new
    _ -> False
  where
    isCommit word = let (hash, rest) = splitAt 40 word in length hash == 40 && all isHex hash && rest `elem` ["", "~1"]
    isHex character = isDigit character || character `elem` ['a' .. 'f']

-- | The words of a command as a shell has them, if its quotes close.
wordsOf :: String -> Maybe [String]
wordsOf command = case dropWhile isSpace command of
    "" -> Just []
    text -> word text >>= \(found, rest) -> (found :) <$> wordsOf rest
  where
    word = \case
        '\'' : text | (quoted, '\'' : rest) <- break (== '\'') text -> first (quoted <>) <$> word rest
        '"' : text -> inDoubleQuotes text
        '\\' : character : rest -> first (character :) <$> word rest
        character : rest | not (isSpace character), character `notElem` ("'\\" :: String) -> first (character :) <$> word rest
        rest | any (`isPrefixOf` rest) ["'", "\\"] -> Nothing
        rest -> Just ("", rest)
    inDoubleQuotes = \case
        '"' : rest -> word rest
        '\\' : character : rest | character `elem` ("\"\\" :: String) -> first (character :) <$> inDoubleQuotes rest
        character : rest -> first (character :) <$> inDoubleQuotes rest
        "" -> Nothing
