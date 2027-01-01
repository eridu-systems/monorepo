{-# LANGUAGE Trustworthy #-}

-- | The user's @git@ as functions, for a qualified import: @import Replumb.Git qualified as Git@, then @Git.commit "message"@. Each runs @git@ in the process's current directory ('Replumb.Files.cd'), with no editor. Those that act show what git prints as it prints it, stdout and stderr (with progress for the commands that talk to a remote); those that ask return what is asked for, as values that a host draws by their type ('status', 'log', 'diff', 'branches', 'remoteGetURL'). A failure throws 'GitFailure': with git's stderr for those that ask, and 'GitExited' with the exit code for those that act, which have shown stderr already.
module Replumb.Git (
    Rev (..),
    GitFailure (..),
    Status (..),
    StatusEntry (..),
    FileState (..),
    Commit (..),
    status,
    log,
    diff,
    diffStaged,
    diffRev,
    add,
    addAll,
    rm,
    rmCached,
    commit,
    commitAll,
    push,
    pull,
    pullRev,
    fetch,
    fetchRev,
    checkout,
    switch,
    branch,
    branches,
    merge,
    rebase,
    rebaseContinue,
    rebaseAbort,
    reset,
    resetHard,
    clone,
    remoteAdd,
    remoteRemove,
    remoteGetURL,
    remoteSetURL,
) where

import Control.Exception qualified as Exception
import Control.Monad.IO.Class qualified as MonadIO
import Control.Monad.IO.Unlift (MonadUnliftIO)
import Data.Maybe qualified as Maybe
import Data.String (IsString)
import Data.Text (Text)
import Data.Text qualified as Text
import Replumb.Command qualified as Command
import Replumb.Complete (Complete (..), Completion (..), Path (..))
import Replumb.Diff (FileDiff (..), Hunk (..))
import Replumb.Diff qualified as Diff
import Replumb.Display (Display (..), ToDisplay (..))
import Replumb.Internal.Completion.Prefix (startingWith)
import Replumb.Internal.Session qualified as Session
import Replumb.Message qualified as Message
import System.Exit (ExitCode (..))
import Text.Read (readMaybe)
import Prelude hiding (log)

-- | Anything that names a commit: a branch, a remote-tracking branch, a tag, a hash, @HEAD~2@. Completes with the first four in the repository of the current directory.
newtype Rev = Rev Text
    deriving (Eq, Ord, Show)
    deriving newtype (IsString)

-- | How git failed: with what it said on stderr, or, for the commands that show what git prints as it prints it, with its exit code alone (the host has shown stderr already).
data GitFailure = GitFailure Text | GitExited Int
    deriving (Eq, Show)

instance Exception.Exception GitFailure where
    displayException = \case
        GitFailure stderr -> Text.unpack (Message.gitFailed stderr)
        GitExited code -> Text.unpack (Message.gitExited code)

run :: (MonadUnliftIO m) => [Text] -> m Command.CommandResult
run = Command.capture . gitCommand

gitCommand :: [Text] -> Command.Command
gitCommand arguments = Command.command "git" ("-c" : "core.editor=true" : arguments)

output :: (MonadUnliftIO m) => [Text] -> m Text
output arguments =
    run arguments >>= \result -> case result.exitCode of
        ExitSuccess -> pure result.stdout
        ExitFailure _ -> MonadIO.liftIO (Exception.throwIO (GitFailure result.stderr))

shown :: (MonadUnliftIO m) => [Text] -> m ()
shown arguments = do
    colours <- MonadIO.liftIO Session.coloured
    exitCode <- Command.stream (gitCommand ((if colours then concat [["-c", "color." <> setting <> "=always"] | setting <- ["ui", "transport", "advice", "remote"]] else []) <> arguments)) \case
        Command.Stdout bytes -> MonadIO.liftIO (Session.emit Session.Standard bytes)
        Command.Stderr bytes -> MonadIO.liftIO (Session.emit Session.Error bytes)
    case exitCode of
        ExitSuccess -> pure ()
        ExitFailure code -> MonadIO.liftIO (Exception.throwIO (GitExited code))

revArgument :: Rev -> Text
revArgument (Rev text) = text

paths :: [Path] -> [Text]
paths files = "--" : [Text.pack path | Path path <- files]

-- | What a file is in the index or the working tree, as the letters of @git status --short@ say.
data FileState = Unmodified | Modified | TypeChanged | Added | Deleted | Renamed | Copied | Unmerged | Untracked | Ignored
    deriving (Eq, Show, Enum, Bounded)

stateLetters :: [(Char, FileState)]
stateLetters = [(' ', Unmodified), ('M', Modified), ('T', TypeChanged), ('A', Added), ('D', Deleted), ('R', Renamed), ('C', Copied), ('U', Unmerged), ('?', Untracked), ('!', Ignored)]

-- | A file that is not as committed: its state in the index and in the working tree, and where it was if it was renamed or copied.
data StatusEntry = StatusEntry {staged :: FileState, unstaged :: FileState, path :: Path, original :: Maybe Path}
    deriving (Eq, Show)

-- | The branch, with how it stands to its upstream as git says it, and the files that are not as committed.
data Status = Status {branch :: Text, entries :: [StatusEntry]}
    deriving (Eq, Show)

-- | The branch above a table of the files, each with its two states as @git status --short@ writes them.
instance ToDisplay Status where
    toDisplay Status{branch = onBranch, entries} = pure (Stack (Plain onBranch : [Table [[Plain (Text.pack [letter entry.staged, letter entry.unstaged]), Plain (Text.pack (named entry))] | entry <- entries] | not (null entries)]))
      where
        letter state = Maybe.fromMaybe '?' (lookup state [(found, character) | (character, found) <- stateLetters])
        named entry = case (entry.path, entry.original) of
            (Path new, Just (Path old)) -> old <> " -> " <> new
            (Path new, Nothing) -> new

-- | The branch and the files that are not as committed.
status :: (MonadUnliftIO m) => m Status
status = parseStatus <$> output ["status", "--porcelain=v1", "--branch", "-z"]

parseStatus :: Text -> Status
parseStatus text = case Text.splitOn "\0" text of
    first : rest -> Status{branch = Text.drop 3 first, entries = entriesOf rest}
    [] -> Status{branch = "", entries = []}
  where
    entriesOf = \case
        field : rest
            | [staged, unstaged, ' '] <- Text.unpack (Text.take 3 field)
            , Just stagedState <- lookup staged stateLetters
            , Just unstagedState <- lookup unstaged stateLetters ->
                let path = Path (Text.unpack (Text.drop 3 field))
                 in case rest of
                        original : later | Renamed `elem` [stagedState, unstagedState] || Copied `elem` [stagedState, unstagedState] -> StatusEntry stagedState unstagedState path (Just (Path (Text.unpack original))) : entriesOf later
                        _ -> StatusEntry stagedState unstagedState path Nothing : entriesOf rest
        _ : rest -> entriesOf rest
        [] -> []

-- | A commit as the log gives it: its abbreviated hash, the refs that point at it, and its subject.
data Commit = Commit {hash :: Text, refs :: Text, subject :: Text}
    deriving (Eq, Show)

-- | A table of the commits.
instance ToDisplay [Commit] where
    toDisplay commits = pure (Table [[Plain entry.hash, Plain entry.refs, Plain entry.subject] | entry <- commits])

instance ToDisplay Commit where
    toDisplay entry = toDisplay [entry]

-- | The last 20 commits.
log :: (MonadUnliftIO m) => m [Commit]
log = fmap commitOf . Text.lines <$> output ["log", "-n", "20", "--format=%h%x1f%D%x1f%s"]
  where
    commitOf line = case Text.splitOn "\x1f" line of
        [hash, refs, subject] -> Commit{hash, refs, subject}
        _ -> Commit{hash = line, refs = "", subject = ""}

diffOf :: (MonadUnliftIO m) => [Text] -> m [FileDiff]
diffOf arguments = parseDiff <$> output (["diff", "--no-color", "--no-ext-diff", "--no-renames"] <> arguments)

parseDiff :: Text -> [FileDiff]
parseDiff = files . Text.lines
  where
    files = \case
        header : rest
            | Just names <- Text.stripPrefix "diff --git " header ->
                let (body, later) = break ("diff --git " `Text.isPrefixOf`) rest
                 in FileDiff (Just (Text.unpack (pathIn names))) (hunksIn (dropWhile (not . ("@@ " `Text.isPrefixOf`)) body)) : files later
        _ : rest -> files rest
        [] -> []
    pathIn names = case Text.stripPrefix "\"a/" names of
        Just quoted -> fst (Text.breakOn "\" \"b/" quoted)
        Nothing -> Text.take ((Text.length names - 5) `div` 2) (Text.drop 2 names)
    hunksIn = \case
        header : rest ->
            let (body, later) = break ("@@ " `Text.isPrefixOf`) rest
             in maybe id (:) (hunkOf header (concatMap lineOf body)) (hunksIn later)
        [] -> []
    lineOf line = case Text.uncons line of
        Just (' ', text) -> [Diff.Context text]
        Just ('-', text) -> [Diff.Removed text]
        Just ('+', text) -> [Diff.Added text]
        _ -> []
    hunkOf header changed = do
        [old, new] <- Just (Text.words (fst (Text.breakOn " @@" (Text.drop 3 header))))
        (oldStart, oldCount) <- range '-' old
        (newStart, newCount) <- range '+' new
        pure Hunk{oldStart, oldCount, newStart, newCount, lines = changed}
    range sign text = do
        (first, numbers) <- Text.uncons text
        if first /= sign then Nothing else Just ()
        case Text.splitOn "," numbers of
            [start] -> (,1) <$> readMaybe (Text.unpack start)
            [start, count] -> (,) <$> readMaybe (Text.unpack start) <*> readMaybe (Text.unpack count)
            _ -> Nothing

-- | The unstaged changes.
diff :: (MonadUnliftIO m) => m [FileDiff]
diff = diffOf []

-- | The staged changes.
diffStaged :: (MonadUnliftIO m) => m [FileDiff]
diffStaged = diffOf ["--staged"]

-- | The changes of the working tree against the rev.
diffRev :: (MonadUnliftIO m) => Rev -> m [FileDiff]
diffRev rev = diffOf [revArgument rev]

-- | Stages the files.
add :: (MonadUnliftIO m) => [Path] -> m ()
add files = shown ("add" : paths files)

-- | Stages every change.
addAll :: (MonadUnliftIO m) => m ()
addAll = shown ["add", "--all"]

-- | Removes the files and stages that.
rm :: (MonadUnliftIO m) => [Path] -> m ()
rm files = shown ("rm" : paths files)

-- | Untracks the files and keeps them.
rmCached :: (MonadUnliftIO m) => [Path] -> m ()
rmCached files = shown ("rm" : "--cached" : paths files)

-- | Commits what is staged, with the message.
commit :: (MonadUnliftIO m) => Text -> m ()
commit message = shown ["commit", "--message", message]

-- | Commits the changes of the files git tracks.
commitAll :: (MonadUnliftIO m) => Text -> m ()
commitAll message = shown ["commit", "--all", "--message", message]

-- | Pushes the current branch.
push :: (MonadUnliftIO m) => m ()
push = shown ["push", "--progress"]

-- | Pulls the current branch, merging without an editor.
pull :: (MonadUnliftIO m) => m ()
pull = shown ["pull", "--progress", "--no-edit"]

-- | Pulls the rev from the remote of that name.
pullRev :: (MonadUnliftIO m) => Text -> Rev -> m ()
pullRev remote rev = shown ["pull", "--progress", "--no-edit", remote, revArgument rev]

-- | Fetches from the default remote.
fetch :: (MonadUnliftIO m) => m ()
fetch = shown ["fetch", "--progress"]

-- | Fetches the rev from the remote of that name.
fetchRev :: (MonadUnliftIO m) => Text -> Rev -> m ()
fetchRev remote rev = shown ["fetch", "--progress", remote, revArgument rev]

-- | Checks out the rev.
checkout :: (MonadUnliftIO m) => Rev -> m ()
checkout rev = shown ["checkout", revArgument rev]

-- | Switches to the branch of the rev.
switch :: (MonadUnliftIO m) => Rev -> m ()
switch rev = shown ["switch", revArgument rev]

-- | Creates a branch at @HEAD@.
branch :: (MonadUnliftIO m) => Text -> m ()
branch name = shown ["branch", name]

-- | The local branches.
branches :: (MonadUnliftIO m) => m [Rev]
branches = fmap Rev . Text.lines <$> output ["for-each-ref", "--format=%(refname:short)", "refs/heads"]

-- | Merges the rev into the current branch, without an editor.
merge :: (MonadUnliftIO m) => Rev -> m ()
merge rev = shown ["merge", "--no-edit", revArgument rev]

-- | Rebases the current branch onto the rev.
rebase :: (MonadUnliftIO m) => Rev -> m ()
rebase rev = shown ["rebase", revArgument rev]

-- | Continues the rebase in progress.
rebaseContinue :: (MonadUnliftIO m) => m ()
rebaseContinue = shown ["rebase", "--continue"]

-- | Abandons the rebase in progress.
rebaseAbort :: (MonadUnliftIO m) => m ()
rebaseAbort = shown ["rebase", "--abort"]

-- | Moves @HEAD@ to the rev and unstages, keeping the working tree.
reset :: (MonadUnliftIO m) => Rev -> m ()
reset rev = shown ["reset", revArgument rev]

-- | Moves @HEAD@ to the rev and discards the changes of the working tree.
resetHard :: (MonadUnliftIO m) => Rev -> m ()
resetHard rev = shown ["reset", "--hard", revArgument rev]

-- | Clones the repository at the URL into the directory.
clone :: (MonadUnliftIO m) => Text -> Path -> m ()
clone url (Path directory) = shown ["clone", "--progress", url, Text.pack directory]

-- | A remote of the name, at the URL.
remoteAdd :: (MonadUnliftIO m) => Text -> Text -> m ()
remoteAdd name url = shown ["remote", "add", name, url]

-- | Removes the remote of the name.
remoteRemove :: (MonadUnliftIO m) => Text -> m ()
remoteRemove name = shown ["remote", "remove", name]

-- | The URL of the remote of the name.
remoteGetURL :: (MonadUnliftIO m) => Text -> m Text
remoteGetURL name = Text.strip <$> output ["remote", "get-url", name]

-- | Points the remote of the name to the URL.
remoteSetURL :: (MonadUnliftIO m) => Text -> Text -> m ()
remoteSetURL name url = shown ["remote", "set-url", name, url]

-- | The refs, then the last 50 commits' hashes, each with its subject; none outside a repository.
instance Complete Rev where
    complete _ partial = do
        refs <- listing ["for-each-ref", "--format=%(refname:short)\t%(symref)\t%(subject)", "refs/heads", "refs/remotes", "refs/tags"]
        commits <- listing ["log", "-n", "50", "--format=%h\t\t%s"]
        pure [Completion (Text.unpack name) True (Just (Text.unpack subject)) Nothing | (name, symref, subject) <- startingWith partial (\(name, _, _) -> Text.unpack name) (refs <> commits), Text.null symref]
      where
        listing arguments =
            Exception.try @Exception.SomeException (run arguments) >>= \case
                Right Command.CommandResult{exitCode = ExitSuccess, stdout} -> pure (fmap fields (Text.lines stdout))
                _ -> pure []
        fields line = case Text.splitOn "\t" line of
            [name, symref, subject] -> (name, symref, subject)
            _ -> (line, "", "")
