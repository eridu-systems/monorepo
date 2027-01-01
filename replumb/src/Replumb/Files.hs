{-# LANGUAGE Trustworthy #-}

-- | Files without a shell. Read and change files with these, not with sed, awk, cat or redirections. A @Glob@ is a string literal, which may have wildcards. Other modules' IO (@System.Directory@) doesn't follow @cd@: give it whole paths (@home </> "notes.md"@).
module Replumb.Files (
    Path (..),
    Glob,
    only,
    expand,
    literal,
    files,
    filesFrom,
    FilesFailure (..),
    pwd,
    cd,
    exists,
    ls,
    mkdir,
    cp,
    cpTree,
    mv,
    rm,
    rmTree,
    rmdir,
    find,
    ln,
    chmod,
    which,
    size,
    modified,
    grep,
    replace,
    view,
    viewRange,
    edit,
    editAll,
    write,
    Change (..),
    Hunk (..),
    Line (..),
    diff,
) where

import Control.Concurrent.Async qualified as Async
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.IO.Class qualified as MonadIO
import Data.Bits (complement, (.&.), (.|.))
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.Function ((&))
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Data.Text.Encoding.Error qualified as Encoding
import Data.Time (UTCTime)
import Foreign.C.Error (Errno (..), eXDEV)
import GHC.IO.Exception qualified as Exception (IOException (ioe_errno))
import Replumb.BuildTime (builtIn)
import Replumb.Complete (Complete (..), Completion (..), Path (..))
import Replumb.Diff (Hunk (..), Line (..), diff)
import Replumb.Display (Display (..), ToDisplay (..))
import Replumb.Display qualified as Display
import Replumb.Entry (Entry (..), entriesIn, entryOf, isHidden, ordered)
import Replumb.Internal.Directory qualified as Directory
import Replumb.Internal.Glob qualified as Glob
import Replumb.Internal.Home (expandHome)
import Replumb.Internal.Session qualified as Session
import Replumb.Match (Match (..), Position (..))
import Replumb.Message qualified as Message
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.FilePath qualified as FilePath
import System.IO.Error qualified as IO.Error
import System.Posix.Files qualified as Posix
import System.Posix.Temp qualified as Temp
import System.Process qualified as Process
import Text.Read qualified as Read

-- | What a file operation that failed says.
newtype FilesFailure = FilesFailure String
    deriving (Eq, Show)

instance Exception.Exception FilesFailure where
    displayException (FilesFailure message) = message

attempt :: (MonadIO m) => String -> Path -> IO a -> m a
attempt operation (Path path) action = MonadIO.liftIO (Exception.try action >>= either (Exception.throwIO . failure) pure)
  where
    failure problem
        | IO.Error.isDoesNotExistError problem = failed Message.doesNotExist
        | IO.Error.isPermissionError problem = failed Message.permissionDenied
        | IO.Error.isAlreadyExistsError problem = failed Message.alreadyExists
        | otherwise = failed (Text.pack (IO.Error.ioeGetErrorString problem))
    failed = FilesFailure . Text.unpack . Message.pathFailed (Text.pack operation) (Text.pack path)

refuse :: (MonadIO m) => String -> Path -> Text -> m a
refuse operation (Path path) reason = MonadIO.liftIO (Exception.throwIO (FilesFailure (Text.unpack (Message.pathFailed (Text.pack operation) (Text.pack path) reason))))

-- | Paths, found when it runs. A string literal is a shell pattern, which it expands: @*@, @**@, @?@, @[a-z]@, @{a,b}@ and @~@, with @\\@ to quote. A wildcard that matches nothing is an error, and matches a dotfile only if it starts with a dot; without one it is that path, there or not. '<>' joins them, and a relative one starts at the statement's directory. An operation on one file (@edit@, @view@, @size@, @cd@) fails if several match; the others take each.
data Glob
    = Pattern String
    | Literal FilePath
    | Paths (IO [FilePath])

instance IsString Glob where
    fromString = Pattern

-- | Concatenates patterns as text, escaping a 'literal' combined with a pattern. Combining 'files' joins the paths they give.
instance Semigroup Glob where
    Pattern left <> Pattern right = Pattern (left <> right)
    Literal left <> Literal right = Literal (left <> right)
    Literal left <> Pattern right = Pattern (escapePattern left <> right)
    Pattern left <> Literal right = Pattern (left <> escapePattern right)
    left <> right = Paths ((<>) <$> expand left <*> expand right)

escapePattern :: FilePath -> String
escapePattern = concatMap (\character -> ['\\' | character `elem` ['*', '?', '[', '{', '}', ',', '\\']] ++ [character])

-- | A grid of the paths it matches.
instance ToDisplay Glob where
    toDisplay glob = expand glob >>= toDisplay . fmap Path

-- | Runs a 'Glob': the paths it gives.
expand :: Glob -> IO [FilePath]
expand (Pattern pattern) = expansion pattern
expand (Literal path) = pure <$> expandHome path
expand (Paths paths) = paths

-- | The one path, with no globbing and no check that it is there. A leading @~@ is the home directory, so a file of that name is @./~@.
literal :: FilePath -> Glob
literal = Literal

-- | The paths as they are.
files :: [FilePath] -> Glob
files = Paths . pure

-- | The paths that the action gives, which runs when the 'Glob' does.
filesFrom :: IO [FilePath] -> Glob
filesFrom = Paths

-- | Completes as a 'Path' does. A pattern completes as what it would match with anything after it: @src/*/ma@ offers every path that @src/*/ma*@ matches. When those are files, they are offered as patterns that match the same ones: @*.@ in a directory of @.ogg@ files completes to @*.ogg@, and @*@ in one of @.ogg@ and @.flac@ files and a @.jpg@ offers @*.flac@, @*.ogg@ and @*.jpg@, those that match the most first. Files that no longer pattern covers are offered by name, as are those that only match in another case.
instance Complete Glob where
    complete _ partial
        | any isPattern (Glob.components partial) = do
            fitting <- matched id
            others <- filter (`Set.notMember` Set.fromList fitting) <$> matched Glob.ignoringCase
            concat <$> traverse (fmap (offered . ordered) . traverse entryOf) [fitting, others]
        | otherwise = complete (Proxy @Path) partial
      where
        matched change = either (const []) id <$> Exception.try @FilesFailure (expansionAs change (if "*" `List.isSuffixOf` partial then partial else partial ++ "*"))
        isPattern (Glob.Name _) = False
        isPattern _ = True
        completion entry = Completion (entry.path ++ ['/' | entry.directory]) (not entry.directory) Nothing (Just entry.kind)
        offered entries
            | any (.directory) entries = map completion entries
            | [entry] <- entries = [completion entry]
            | otherwise = concatMap offerGroup (List.sortOn (negate . length) (Map.elems (Map.fromListWith (flip (<>)) [(extension (baseName entry.path), [entry]) | entry <- entries])))
        offerGroup group = case (widest (baseName . (.path) <$> group), group) of
            (Just suffix, entry : _) -> [Completion (partial ++ escaped suffix) True Nothing (Just entry.kind)]
            _ -> map completion group
        widest names = List.find covers (List.tails (shared names))
          where
            covers suffix = not (null suffix) && all (matchesPartial suffix) names
        shared = \case
            [name] -> extension name
            names -> commonSuffix names
        matchesPartial suffix name = case Glob.components (baseName partial ++ escaped suffix) of
            [Glob.Pattern tokens] -> Glob.matches tokens name
            [Glob.Name expected] -> expected == name
            _ -> False
        baseName = reverse . takeWhile (/= '/') . reverse
        extension name = case break (== '.') (reverse name) of
            (_, []) -> ""
            (found, _) -> '.' : reverse found
        escaped = concatMap \character -> ['\\' | character `elem` ['*', '?', '[', '\\']] ++ [character]
        commonSuffix names = reverse (foldr1 commonPrefix (reverse <$> names))
        commonPrefix (a : as) (b : bs) | a == b = a : commonPrefix as bs
        commonPrefix _ _ = []

expansion :: String -> IO [FilePath]
expansion = expansionAs id

expansionAs :: ([Glob.Component] -> [Glob.Component]) -> String -> IO [FilePath]
expansionAs change pattern = do
    found <- concat <$> traverse (alternative change) alternatives
    if null found && not (all (all isName . Glob.components) alternatives)
        then Exception.throwIO (FilesFailure (Text.unpack (Message.pathFailed "glob" (Text.pack pattern) Message.matchesNothing)))
        else pure (Set.toAscList (Set.fromList found))
  where
    alternatives = Glob.alternatives pattern

isName :: Glob.Component -> Bool
isName = \case Glob.Name _ -> True; _ -> False

alternative :: ([Glob.Component] -> [Glob.Component]) -> String -> IO [FilePath]
alternative change pattern = do
    found <- case parts of
        Glob.Name name@('~' : _) : rest | take 1 pattern == "~" -> expandHome name >>= \home -> walk home rest
        _ -> walk (if take 1 pattern == "/" then "/" else "") parts
    if all isName parts then pure found else Monad.filterM exists' found
  where
    parts = change (Glob.components pattern)
    exists' path = either (const False) (const True) <$> Exception.try @IO.Error.IOError (Directory.getSymbolicLinkStatus path)

walk :: FilePath -> [Glob.Component] -> IO [FilePath]
walk base [] = pure [base]
walk base (Glob.Name name : rest) = walk (base `under` name) rest
walk base [Glob.AnyDepth] = concat <$> (listVisible base >>= traverse (\entry -> (base `under` entry :) <$> descend (base `under` entry)))
  where
    descend path = isRealDirectory path >>= \directory -> if directory then walk path [Glob.AnyDepth] else pure []
walk base (Glob.AnyDepth : rest) = do
    here <- walk base rest
    below <- listVisible base >>= Monad.filterM (isRealDirectory . under base)
    (here <>) . concat <$> traverse (\entry -> walk (base `under` entry) (Glob.AnyDepth : rest)) below
walk base (Glob.Pattern tokens : rest) = do
    entries <- listing base
    let matching = filter (\entry -> Glob.matches tokens entry && (take 1 entry /= "." || Glob.reachesHidden tokens)) entries
    concat <$> traverse (descendInto . under base) matching
  where
    descendInto path
        | null rest = pure [path]
        | otherwise = Directory.doesDirectoryExist path >>= \directory -> if directory then walk path rest else pure []

under :: FilePath -> FilePath -> FilePath
under "" name = name
under base name = base </> name

listing :: FilePath -> IO [FilePath]
listing base = either (const []) id <$> Exception.try @IO.Error.IOError (Directory.listDirectory (if null base then "." else base))

listVisible :: FilePath -> IO [FilePath]
listVisible base = filter ((/= ".") . take 1) <$> listing base

isRealDirectory :: FilePath -> IO Bool
isRealDirectory path = (&&) <$> Directory.doesDirectoryExist path <*> (not <$> Directory.pathIsSymbolicLink path)

targets :: (MonadIO m) => Glob -> m [Path]
targets glob = MonadIO.liftIO (fmap Path <$> expand glob)

-- | The one path that the glob matches, which the operation named in the failure needs; several fail.
only :: (MonadIO m) => String -> Glob -> m Path
only operation glob =
    targets glob >>= \case
        [path] -> pure path
        paths -> MonadIO.liftIO (Exception.throwIO (FilesFailure (Text.unpack (Message.severalPaths (Text.pack operation) (Text.pack . (\(Path text) -> text) <$> paths)))))

-- | The directory the statement runs in.
pwd :: (MonadIO m) => m Path
pwd = Path <$> MonadIO.liftIO Session.workingDirectory

-- | Changes the directory the statement runs in, which commands run in, and that the statements after it start in.
cd :: (MonadIO m) => Glob -> m ()
cd glob = do
    path@(Path text) <- only "cd" glob
    directory <- isDirectory path
    if directory then attempt "cd" path (Session.changeDirectory text) else refuse "cd" path Message.isNotADirectory

-- | Whether anything is at the path.
exists :: (MonadIO m) => Glob -> m Bool
exists glob = MonadIO.liftIO (either (const False) (not . null) <$> Exception.try @FilesFailure (expand glob >>= Monad.filterM Directory.doesPathExist))

existsAt :: (MonadIO m) => Path -> m Bool
existsAt (Path path) = MonadIO.liftIO (Directory.doesPathExist path)

isDirectory :: (MonadIO m) => Path -> m Bool
isDirectory (Path path) = MonadIO.liftIO (Directory.doesDirectoryExist path)

-- | The entries of each directory that aren't hidden, in the order of 'Replumb.Entry.ordered', each under the directory's path (a directory named @.@ adds none); a file is its own only entry, hidden or not.
ls :: (MonadIO m) => Glob -> m [Path]
ls glob = concat <$> (targets glob >>= traverse (\path@(Path text) -> filter (\(Path found) -> found == text || not (isHidden found)) <$> listOne path))

listOne :: (MonadIO m) => Path -> m [Path]
listOne path@(Path text) = do
    directory <- isDirectory path
    if directory
        then fmap (\entry -> Path (if text == "." then entry.path else text </> entry.path)) <$> attempt "ls" path (entriesIn text)
        else do
            present <- existsAt path
            if present then pure [path] else refuse "ls" path Message.doesNotExist

-- | Makes the directory and the ones above it that are missing; one that is there already is fine.
mkdir :: (MonadIO m) => Glob -> m ()
mkdir glob = only "mkdir" glob >>= makeDirectory

makeDirectory :: (MonadIO m) => Path -> m ()
makeDirectory path@(Path text) = do
    present <- existsAt path
    directory <- isDirectory path
    if present && not directory then refuse "mkdir" path Message.existsAndIsNotADirectory else attempt "mkdir" path (Directory.createDirectoryIfMissing True text)

destination :: (MonadIO m) => Path -> Path -> m Path
destination (Path source) target@(Path text) = do
    directory <- isDirectory target
    pure (if directory then Path (text </> FilePath.takeFileName (FilePath.dropTrailingPathSeparator source)) else target)

-- | Copies files, which replace those at the destination; several go into a destination that is a directory. It refuses directories, which 'cpTree' copies.
cp :: (MonadIO m) => Glob -> Glob -> m ()
cp sources target = eachInto "cp" sources target copyOne

eachInto :: (MonadIO m) => String -> Glob -> Glob -> (Path -> Path -> m ()) -> m ()
eachInto operation sources targets' action = do
    target <- only operation targets'
    paths <- targets sources
    directory <- isDirectory target
    Monad.when (length paths > 1 && not directory) (refuse operation target Message.isNotADirectory)
    Monad.forM_ paths (`action` target)

copyOne :: (MonadIO m) => Path -> Path -> m ()
copyOne source@(Path from) target = do
    directory <- isDirectory source
    Monad.when directory (refuse "cp" source Message.isADirectoryUseCpTree)
    Path to <- destination source target
    attempt "cp" source (Directory.copyFileWithMetadata from to)

-- | Copies the contents of directories into the destination, like @cp -a SOURCE/. DESTINATION/@: symbolic links are copied as links, not followed, permissions and times are kept, and a destination directory that is there is merged into, its files of the same names replaced. A file where a directory is wanted, or the reverse, is an error.
cpTree :: (MonadIO m) => Glob -> Glob -> m ()
cpTree sources target = eachInto "cpTree" sources target copyTreeOne

copyTreeOne :: (MonadIO m) => Path -> Path -> m ()
copyTreeOne source target = do
    directory <- isDirectory source
    Monad.unless directory (refuse "cpTree" source Message.isNotADirectory)
    MonadIO.liftIO (copyDirectory source target)

lookInto :: FilePath -> IO (Maybe Posix.FileStatus)
lookInto path = Exception.try @IO.Error.IOError (Directory.getSymbolicLinkStatus path) >>= either (const (pure Nothing)) (pure . Just)

copyDirectory :: Path -> Path -> IO ()
copyDirectory source@(Path from) target@(Path to) = do
    present <- lookInto to
    case present of
        Nothing -> attempt "cpTree" target (Directory.createDirectoryIfMissing False to)
        Just status | Posix.isDirectory status -> pure ()
        Just _ -> clash target
    entries <- Exception.try @FilesFailure (listOne source)
    either Exception.throwIO (Monad.mapM_ copyEntry) entries
    attempt "cpTree" target do
        original <- Directory.getFileStatus from
        Directory.setFileMode to (Posix.fileMode original)
        Directory.setFileTimesHiRes to (Posix.accessTimeHiRes original) (Posix.modificationTimeHiRes original)
  where
    copyEntry entry@(Path found) = copyBelow entry (Path (to </> FilePath.takeFileName found))

copyBelow :: Path -> Path -> IO ()
copyBelow source@(Path from) target@(Path to) = do
    status <- Directory.getSymbolicLinkStatus from
    present <- lookInto to
    let isDirectoryThere = maybe False Posix.isDirectory present
    if
        | Posix.isSymbolicLink status -> do
            Monad.when isDirectoryThere (clash target)
            attempt "cpTree" source do
                Monad.when (Maybe.isJust present) (Directory.removeFile to)
                Directory.getSymbolicLinkTarget from >>= (`Directory.createFileLink` to)
        | Posix.isDirectory status -> copyDirectory source target
        | otherwise -> do
            Monad.when isDirectoryThere (clash target)
            attempt "cpTree" source (Directory.copyFileWithMetadata from to)

clash :: Path -> IO a
clash path = refuse "cpTree" path Message.differentTypes

-- | Moves files or directories, also to another file system, where the source is removed once all of it is copied. They replace a file or an empty directory at the destination, and several go into a destination that is a directory.
mv :: (MonadIO m) => Glob -> Glob -> m ()
mv sources target = eachInto "mv" sources target moveOne

moveOne :: (MonadIO m) => Path -> Path -> m ()
moveOne (Path given) target = MonadIO.liftIO do
    let from = FilePath.dropTrailingPathSeparator given
        source = Path from
    status <- lookInto from >>= maybe (refuse "mv" source Message.doesNotExist) pure
    Path to <- (\(Path path) -> Path (FilePath.dropTrailingPathSeparator path)) <$> destination source target
    replaced <- lookInto to
    filled <- if maybe False Posix.isDirectory replaced then not . null <$> attempt "mv" (Path to) (Directory.listDirectory to) else pure False
    Monad.when filled (refuse "mv" (Path to) Message.isNotEmpty)
    Exception.tryJust (Monad.guard . isBetweenFileSystems) (Directory.renamePath from to) & attempt "mv" source >>= either (\() -> across source status (Path to) replaced) pure
  where
    isBetweenFileSystems problem = fmap Errno (Exception.ioe_errno problem) == Just eXDEV

-- The copy gets the destination's name when it is whole, which replaces what a rename would and nothing else. Two mounts can show the same file, which would be removed with its source.
across :: Path -> Posix.FileStatus -> Path -> Maybe Posix.FileStatus -> IO ()
across source@(Path from) status target@(Path to) replaced = do
    Monad.when (fmap identity replaced == Just (identity status)) (refuse "mv" source (Message.isTheSameAs (Text.pack to)))
    directory <- FilePath.takeDirectory <$> Session.resolve to
    Exception.bracket (attempt "mv" target (Temp.mkdtemp (directory </> ".mv-"))) (\copy -> attempt "mv" (Path copy) (Directory.removePathForcibly copy)) \copy -> do
        attempt "mv" (Path copy) (Directory.removeDirectory copy)
        clone source copy
        attempt "mv" target (Directory.renamePath copy to)
    Exception.try (Directory.removePathForcibly from) >>= either (refuse "mv" source . Message.copiedButNotRemoved (Text.pack to) . Text.pack . IO.Error.ioeGetErrorString) pure
  where
    identity found = (Posix.deviceID found, Posix.fileID found)

-- With everything that a file has, links between files too, and without copying the bytes where the file system can share them.
clone :: Path -> FilePath -> IO ()
clone source@(Path from) to = do
    original <- Session.resolve from
    program <- Session.program "cp"
    let process = (Process.proc program ["--archive", "--reflink=auto", "--no-target-directory", "--", original, to]){Process.std_in = Process.NoStream, Process.std_out = Process.NoStream, Process.std_err = Process.CreatePipe, Process.close_fds = True}
    (code, problem) <- attempt "mv" source $ Process.withCreateProcess process \_ _ errors handle ->
        ((\problem code -> (code, problem)) <$> ByteString.hGetContents (Maybe.fromJust errors) <*> Process.waitForProcess handle)
            `Exception.onException` (Process.terminateProcess handle >> Process.waitForProcess handle)
    Monad.when (code /= ExitSuccess) (refuse "mv" source (Text.strip (decode problem)))

-- | Removes files or symbolic links, and refuses directories: 'rmdir' removes an empty one, 'rmTree' a whole one.
rm :: (MonadIO m) => Glob -> m ()
rm glob = targets glob >>= traverse_ removeOne

removeOne :: (MonadIO m) => Path -> m ()
removeOne path@(Path text) = do
    directory <- isDirectory path
    Monad.when directory (refuse "rm" path Message.isADirectoryUseRmTree)
    attempt "rm" path (Directory.removeFile text)

-- | Removes empty directories, and refuses a directory with anything in it and a file.
rmdir :: (MonadIO m) => Glob -> m ()
rmdir glob = targets glob >>= traverse_ removeEmptyOne

removeEmptyOne :: (MonadIO m) => Path -> m ()
removeEmptyOne path@(Path text) = do
    directory <- isDirectory path
    Monad.unless directory (refuse "rmdir" path Message.isNotADirectory)
    attempt "rmdir" path (Directory.removeDirectory text)

-- | Removes directories and everything in them.
rmTree :: (MonadIO m) => Glob -> m ()
rmTree glob = targets glob >>= traverse_ removeTreeOne

removeTreeOne :: (MonadIO m) => Path -> m ()
removeTreeOne path@(Path text) = do
    directory <- isDirectory path
    Monad.unless directory (refuse "rmTree" path Message.isNotADirectory)
    attempt "rmTree" path (Directory.removeDirectoryRecursive text)

-- | Everything below each directory, however deep, that the predicate accepts, sorted within each; symbolic links to directories are not entered, and hidden entries are searched.
find :: (MonadIO m) => Glob -> (Path -> Bool) -> m [Path]
find roots accepts = concat <$> (targets roots >>= traverse (`findBelow` accepts))

findBelow :: (MonadIO m) => Path -> (Path -> Bool) -> m [Path]
findBelow root accepts = do
    entries <- List.sortOn (\(Path text) -> text) <$> listOne root
    concat <$> traverse below entries
  where
    below entry@(Path text) = do
        directory <- isDirectory entry
        link <- MonadIO.liftIO (Directory.pathIsSymbolicLink text)
        deeper <- if directory && not link then findBelow entry accepts else pure []
        pure ([entry | accepts entry] <> deeper)

-- | Makes a symbolic link at the second path to the first.
ln :: (MonadIO m) => FilePath -> Glob -> m ()
ln target glob = only "ln" glob >>= \link@(Path text) -> attempt "ln" link (Directory.createFileLink target text)

-- | Sets whether the owner may read, write and execute; the other permissions stay.
chmod :: (MonadIO m) => Bool -> Bool -> Bool -> Glob -> m ()
chmod readable writable executable glob =
    targets glob >>= traverse_ \path@(Path text) -> attempt "chmod" path do
        mode <- Posix.fileMode <$> Directory.getFileStatus text
        Directory.setFileMode text (foldr change mode [(Posix.ownerReadMode, readable), (Posix.ownerWriteMode, writable), (Posix.ownerExecuteMode, executable)])
  where
    change (bit, wanted) mode = if wanted then mode .|. bit else mode .&. complement bit

-- | The executable that a command of this name runs: found in the directories that 'Replumb.Nix' adds, then on the session's @PATH@, then on the process's.
which :: (MonadIO m) => Text -> m (Maybe Path)
which name = MonadIO.liftIO do
    fmap Path <$> Session.findProgram (Text.unpack name)

-- | The bytes of a file.
size :: (MonadIO m) => Glob -> m Integer
size glob = only "size" glob >>= \path@(Path text) -> attempt "size" path (Directory.getFileSize text)

-- | When the file was last changed.
modified :: (MonadIO m) => Glob -> m UTCTime
modified glob = only "modified" glob >>= \path@(Path text) -> attempt "modified" path (Directory.getModificationTime text)

-- A pattern that names a line's end spans lines. The others don't, as a [^"] would then match one too.
ripgrep :: String -> Text -> [String] -> IO ByteString.ByteString
ripgrep operation pattern arguments = do
    directory <- Session.workingDirectory
    let process = (Process.proc $(builtIn "rg") ("--no-config" : ["--multiline" | any (`Text.isInfixOf` pattern) ["\n", "\\n"]] <> ["-e", Text.unpack pattern] <> arguments)){Process.cwd = Just directory, Process.std_out = Process.CreatePipe, Process.std_err = Process.CreatePipe, Process.close_fds = True}
    (code, output, problem) <- Process.withCreateProcess process \_ output' error' handle -> do
        (output, problem) <- Async.concurrently (ByteString.hGetContents (Maybe.fromJust output')) (ByteString.hGetContents (Maybe.fromJust error'))
        code <- Process.waitForProcess handle
        pure (code, output, problem)
    case code of
        ExitFailure 1 -> pure ByteString.empty
        ExitFailure _ -> Exception.throwIO (FilesFailure (Text.unpack (Message.searchFailed (Text.pack operation) (decode problem))))
        ExitSuccess -> pure output

decode :: ByteString.ByteString -> Text
decode = Encoding.decodeUtf8With Encoding.lenientDecode

-- | The lines matching a regular expression (Rust's syntax), each with where it is, in the files, and in the files below the directories, except those that @.gitignore@ and hidden-ness exclude, as ripgrep does. It names the missing paths on stderr, and fails if all are missing.
grep :: (MonadIO m) => Text -> Glob -> m [Match Position Text]
grep pattern roots = MonadIO.liftIO do
    paths <- expand roots
    missing <- Monad.filterM (fmap not . Directory.doesPathExist) paths
    let problem = Text.intercalate "\n" [Message.pathFailed "grep" (Text.pack path) Message.doesNotExist | path <- missing]
    Monad.unless
        (null missing)
        if missing == paths
            then Exception.throwIO (FilesFailure (Text.unpack problem))
            else Session.emit Session.Error (Encoding.encodeUtf8 (problem <> "\n"))
    search pattern (paths List.\\ missing)

search :: Text -> [FilePath] -> IO [Match Position Text]
search pattern paths = do
    output <- ripgrep "grep" pattern (["--null", "--line-number", "--column", "--no-require-git", "--sort=path", "--no-heading", "--with-filename", "--color=never", "--"] <> paths)
    pure (Maybe.mapMaybe match (Text.lines (decode output)))
  where
    match entry = do
        let (file, afterFile) = Text.breakOn "\0" entry
            (line', afterLine) = Text.breakOn ":" (Text.drop 1 afterFile)
            (column', afterColumn) = Text.breakOn ":" (Text.drop 1 afterLine)
        line <- Read.readMaybe (Text.unpack line')
        column <- Read.readMaybe (Text.unpack column')
        pure Match{location = Position{path = Path (Text.unpack file), line, column}, body = Text.drop 1 afterColumn}

-- | Replaces what the regular expression matches in the files that 'grep' finds, with the replacement, in which @$1@ or @${name}@ is a capture group and @$$@ a dollar sign (ripgrep's syntax); gives the files that changed.
replace :: (MonadIO m) => Text -> Text -> Glob -> m [Path]
replace pattern replacement root = MonadIO.liftIO do
    matches <- expand root >>= search pattern
    Maybe.catMaybes <$> traverse rewrite (List.nub [match.location.path | match <- matches])
  where
    rewrite file@(Path text) = do
        before <- attempt "replace" file (Directory.readFile text)
        rewritten <- ripgrep "replace" pattern ["--passthru", "--no-line-number", "--no-filename", "--color=never", "--replace", Text.unpack replacement, "--", text]
        let after = if ByteString.isSuffixOf "\n" before then rewritten else ByteString.dropEnd 1 rewritten
        if before == after then pure Nothing else Just file <$ attempt "replace" file (Directory.writeFile text after)

readExisting :: (MonadIO m) => String -> Path -> m Text
readExisting operation path@(Path text) = do
    bytes <- attempt operation path (Directory.readFile text)
    either (const (refuse operation path Message.isNotUTF8)) pure (Encoding.decodeUtf8' bytes)

-- | The file's lines, each after its number and a @→@, or the picture that it is, which the model of an agent is shown. An SVG is its source.
view :: (MonadIO m) => Glob -> m Display
view glob = do
    path@(Path text) <- only "view" glob
    bytes <- attempt "view" path (Directory.readFile text)
    maybe (Plain . numbered <$> either (const (refuse "view" path Message.isNotUTF8)) pure (Encoding.decodeUtf8' bytes)) pure (Display.picture bytes)

-- | The file's lines from the first number to the second, both included, as 'view' shows them.
viewRange :: (MonadIO m) => Glob -> Int -> Int -> m Text
viewRange glob from to = do
    path <- only "viewRange" glob
    text <- readExisting "viewRange" path
    if from < 1 || to < from
        then refuse "viewRange" path (Message.lineRangeInvalid (Text.pack (show from)) (Text.pack (show to)))
        else pure (Text.unlines (take (to - from + 1) (drop (from - 1) (numberedLines text))))

-- | In the form of Claude Code's Read tool, which models are trained on.
numberedLines :: Text -> [Text]
numberedLines = zipWith render [1 :: Int ..] . Text.lines
  where
    render number line = Text.justifyRight 6 ' ' (Text.pack (show number)) <> "→" <> line

numbered :: Text -> Text
numbered = Text.unlines . numberedLines

-- | What an edit or a write did to a file. It shows nothing in a statement; 'show' gives the path and the lines added and removed, and under them the diff as unified hunks with their line numbers, unless the file is new, when the count is all there is; the diff is also its hunks.
data Change = Change {path :: Path, hunks :: [Hunk]}

instance Show Change where
    show Change{path = Path path, hunks} =
        path <> ": +" <> show (count isAdded) <> " -" <> show (count isRemoved) <> shownHunks
      where
        count wanted = length (filter wanted (concatMap (.lines) hunks))
        created = all (\hunk -> hunk.oldCount == 0) hunks
        shownHunks = if created then "" else "\n" <> show hunks
        isAdded = \case Added _ -> True; _ -> False
        isRemoved = \case Removed _ -> True; _ -> False

-- | Nothing: a change is silent, and the statement's value is there for code that uses it.
instance ToDisplay Change where
    toDisplay _ = pure (Plain "")

-- | Replaces the one occurrence of each old text with the new one: @edit "Main.hs" [("one goat", "two goats"), ("a sack", "nine sacks")]@.
edit :: (MonadIO m) => Glob -> [(Text, Text)] -> m Change
edit glob pairs = only "edit" glob >>= \path -> replacing "edit" (== 1) path pairs

-- | Replaces every occurrence of the old text, of which there is at least one.
editAll :: (MonadIO m) => Glob -> Text -> Text -> m Change
editAll glob old new = only "editAll" glob >>= \path -> replacing "editAll" (>= 1) path [(old, new)]

-- | Creates the file, and its directories, or replaces its text.
write :: (MonadIO m) => Glob -> Text -> m Change
write glob new = only "write" glob >>= \path -> writeTo path new

writeTo :: (MonadIO m) => Path -> Text -> m Change
writeTo path@(Path text) new = do
    present <- existsAt path
    old <- if present then attempt "write" path (decode <$> Directory.readFile text) else pure ""
    attempt "write" path (Directory.createDirectoryIfMissing True (FilePath.takeDirectory text) *> Directory.writeFile text (Encoding.encodeUtf8 new))
    pure (Change path (diff old new))

replacing :: (MonadIO m) => String -> (Int -> Bool) -> Path -> [(Text, Text)] -> m Change
replacing operation acceptable path@(Path text) pairs = do
    before <- readExisting operation path
    after <- Monad.foldM replaced before pairs
    attempt operation path (Directory.writeFile text (Encoding.encodeUtf8 after))
    pure (Change path (diff before after))
  where
    replaced now (old, new) = do
        let occurrences = Text.count old now
        Monad.when (occurrences == 0) (refuse operation path (Message.oldTextAbsent old))
        Monad.unless (acceptable occurrences) (refuse operation path (Message.oldTextRepeated old (Text.pack (show occurrences))))
        pure (Text.replace old new now)
