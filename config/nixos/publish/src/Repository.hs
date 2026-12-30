-- | The bare repository in which main's commits are made into public ones.
--
-- A public commit has the tree, the message and the time of main's, our swarm as its author, and its signature, which is by an Ed25519 key and so always the same: making it twice gives the same hash. The first is all of main in one commit, and only what descends from that commit of main is made after it: a branch from before it is in the merge that brought it, and not by itself.
module Repository (
    Repository (..),
    Commit,
    create,
    fetch,
    published,
    anchor,
    asOne,
    made,
    unpublished,
    messageOf,
    Change (..),
    changes,
    contentOf,
    diffOf,
    binaries,
    printLog,
    follows,
    verify,
    send,
) where

import Control.Monad (foldM, unless, void, when)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import System.Directory (doesDirectoryExist)
import System.Environment (getEnvironment)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed

-- | Its directory, where main's newest commit is (a repository and a ref), the file of the SSH key that signs, and the public repository, once there is one.
data Repository = Repository {directory :: FilePath, source :: (String, String), signingKey :: FilePath, remotes :: [String]}

type Commit = Text

-- | No attribute of the tree counts, as one could hide a file from a diff.
git :: Repository -> [String] -> ProcessConfig () () ()
git repository arguments = proc "git" (["--git-dir=" <> repository.directory, "-c", "attr.tree=4b825dc642cb6eb9a060e54bf8d69288fbee4904", "-c", "core.attributesFile=/dev/null", "-c", "core.quotePath=false"] <> arguments)

run :: ProcessConfig () () () -> IO Text
run process = Text.strip . decodeUtf8Lenient . Lazy.toStrict <$> readProcessStdout_ process

create :: Repository -> IO ()
create repository = doesDirectoryExist repository.directory >>= \there -> unless there (void (run (proc "git" ["init", "--quiet", "--bare", repository.directory])))

ref :: Repository -> String -> IO (Maybe Commit)
ref repository name = do
    (code, out) <- readProcessStdout (git repository ["rev-parse", "--quiet", "--verify", name])
    pure case code of
        ExitSuccess -> Just (Text.strip (decodeUtf8Lenient (Lazy.toStrict out)))
        ExitFailure _ -> Nothing

setRef :: Repository -> String -> Commit -> IO ()
setRef repository name commit = void (run (git repository ["update-ref", name, Text.unpack commit]))

-- | Brings main's newest commit, which it gives, and what is public.
fetch :: Repository -> IO Commit
fetch repository = do
    let (place, name) = repository.source
    _ <- run (git repository ["fetch", "--quiet", "--no-tags", place, "+" <> name <> ":refs/main"])
    for_ (listToMaybe repository.remotes) \remote -> do
        there <- run (git repository ["ls-remote", remote, "refs/heads/main"])
        unless (Text.null there) (void (run (git repository ["fetch", "--quiet", "--no-tags", remote, "+refs/heads/main:refs/public"])))
    run (git repository ["rev-parse", "refs/main"])

-- | The newest public commit.
published :: Repository -> IO (Maybe Commit)
published repository = ref repository "refs/public"

-- | The public commit that main was put into as one, from which the later ones are made.
anchor :: Repository -> IO (Maybe Commit)
anchor repository = ref repository "refs/anchor"

-- | All that isn't public yet as one commit with the message.
asOne :: Repository -> Text -> Commit -> IO Commit
asOne repository message commit = do
    parent <- published repository
    one <- commitLike repository commit (maybe [] pure parent) message
    one <$ remember repository one commit one

-- | The public commit for main's, which descends from the anchor, and those between that aren't made yet.
made :: Repository -> Commit -> Commit -> IO Commit
made repository start commit = do
    before <- Map.fromList . map (\(_, from, public) -> (from, public)) . filter (\(begin, _, _) -> begin == start) <$> remembered repository
    first <- maybe (fail (Text.unpack start <> " wasn't made here")) pure (listToMaybe [from | (from, public) <- Map.toList before, public == start])
    lines' <- Text.lines <$> run (git repository ["rev-list", "--reverse", "--topo-order", "--parents", "--ancestry-path", Text.unpack (first <> ".." <> commit)])
    after <- foldM next before (map Text.words lines')
    maybe (fail (Text.unpack commit <> " doesn't descend from " <> Text.unpack first)) pure (Map.lookup commit after)
  where
    next :: Map Commit Commit -> [Commit] -> IO (Map Commit Commit)
    next known = \case
        from : parents | Map.notMember from known -> do
            message <- messageOf repository from
            public <- commitLike repository from (mapMaybe (`Map.lookup` known) parents) message
            remember repository start from public
            pure (Map.insert from public known)
        _ -> pure known

-- | A public commit with the tree and the time of main's.
commitLike :: Repository -> Commit -> [Commit] -> Text -> IO Commit
commitLike repository commit parents message = do
    times <- Text.words <$> run (git repository ["show", "--no-patch", "--format=%at %ct", Text.unpack commit])
    environment <- getEnvironment
    let given =
            [("GIT_" <> who <> "_" <> field, value) | who <- ["AUTHOR", "COMMITTER"], (field, value) <- [("NAME", "Eridu Systems Software Swarm"), ("EMAIL", "swarm@eridu.systems")]]
                <> zip ["GIT_AUTHOR_DATE", "GIT_COMMITTER_DATE"] ["@" <> Text.unpack time <> " +0000" | time <- times]
        arguments = ["-c", "gpg.format=ssh", "-c", "user.signingKey=" <> repository.signingKey, "commit-tree", "--gpg-sign", Text.unpack commit <> "^{tree}"] <> concat [["-p", Text.unpack parent] | parent <- parents]
    run (setStdin (byteStringInput (Lazy.fromStrict (encodeUtf8 (message <> "\n")))) (setEnv (given <> filter ((`notElem` map fst given) . fst) environment) (git repository arguments)))

remember :: Repository -> Commit -> Commit -> Commit -> IO ()
remember repository start from = setRef repository (Text.unpack ("refs/made/" <> start <> "/" <> from))

-- | The anchor, main's commit and the public one, of each that was made.
remembered :: Repository -> IO [(Commit, Commit, Commit)]
remembered repository = mapMaybe (parts . Text.words) . Text.lines <$> run (git repository ["for-each-ref", "--format=%(refname) %(objectname)", "refs/made"])
  where
    parts = \case
        [name, public] | [_, _, start, from] <- Text.splitOn "/" name -> Just (start, from, public)
        _ -> Nothing

-- | The anchor from which the public commit was made here, if it was.
madeOf :: Repository -> Commit -> IO (Maybe Commit)
madeOf repository commit = (\all' -> listToMaybe [start | (start, _, public) <- all', public == commit]) <$> remembered repository

-- | What sending the public commit would send, the oldest first.
unpublished :: Repository -> Commit -> IO [Commit]
unpublished repository commit = do
    public <- published repository
    Text.lines <$> run (git repository (["rev-list", "--reverse", "--topo-order", Text.unpack commit] <> notPublic public))

notPublic :: Maybe Commit -> [String]
notPublic = maybe [] \public -> ["--not", Text.unpack public]

messageOf :: Repository -> Commit -> IO Text
messageOf repository commit = run (git repository ["show", "--no-patch", "--format=%B", Text.unpack commit])

-- | A file as a commit leaves it: its path, and git's name for what is in it.
data Change = Change {path :: FilePath, blob :: Text}
    deriving (Eq, Ord, Show)

-- | The files that a commit adds or changes, against each of its parents.
changes :: Repository -> Commit -> IO [Change]
changes repository commit = do
    listed <- run (git repository ["diff-tree", "-r", "-m", "--root", "--no-commit-id", "--no-renames", "--diff-filter=d", "-z", Text.unpack commit])
    pure (pairs (Text.splitOn "\0" listed))
  where
    pairs = \case
        meta : path : rest | [_, mode, _, blob, _] <- Text.words meta -> [Change{path = Text.unpack path, blob} | mode /= "160000"] <> pairs rest
        _ -> []

contentOf :: Repository -> Text -> IO ByteString
contentOf repository blob = Lazy.toStrict <$> readProcessStdout_ (git repository ["cat-file", "blob", Text.unpack blob])

-- | What a commit changes, as a person reads it; of a merge, what it has beyond merging.
diffOf :: Repository -> Commit -> IO Text
diffOf repository commit = decodeUtf8Lenient . Lazy.toStrict <$> readProcessStdout_ (git repository (["show", "--format="] <> asRead <> [Text.unpack commit]))

-- | The files that a commit changes and whose changes 'diffOf' doesn't show, as they aren't text.
binaries :: Repository -> Commit -> IO [Text]
binaries repository commit = do
    counted <- run (git repository ["show", "--format=", "--numstat", "--no-renames", "--diff-filter=d", "-m", "--root", Text.unpack commit])
    pure [path | line <- Text.lines counted, ["-", "-", path] <- [Text.splitOn "\t" line]]

asRead :: [String]
asRead = ["--stat", "--patch", "--diff-merges=remerge", "--no-ext-diff", "--no-textconv"]

-- | Prints the commits that sending this one would send, with their diffs.
printLog :: Repository -> Commit -> IO ()
printLog repository commit = do
    public <- published repository
    runProcess_ (git repository (["--no-pager", "log", "--reverse", "--topo-order", "--format=fuller"] <> asRead <> [Text.unpack commit] <> notPublic public))

-- | Whether what is public would only grow by the commit.
follows :: Repository -> Commit -> IO Bool
follows repository commit =
    published repository >>= \case
        Nothing -> pure True
        Just public -> (== ExitSuccess) <$> runProcess (git repository ["merge-base", "--is-ancestor", Text.unpack public, Text.unpack commit])

-- | Fails unless the commit's signature is good by the @allowed_signers@ of its own tree, as whoever has only the public repository checks it.
verify :: Repository -> Commit -> IO ()
verify repository commit = withSystemTempDirectory "publish" \directory -> do
    let signers = directory </> "allowed_signers"
    (_, listed) <- readProcessStdout (setStderr nullStream (git repository ["cat-file", "blob", Text.unpack commit <> ":allowed_signers"]))
    Lazy.writeFile signers listed
    (code, _, _) <- readProcess (git repository ["-c", "gpg.ssh.allowedSignersFile=" <> signers, "verify-commit", Text.unpack commit])
    unless (code == ExitSuccess) do
        key <- Text.unwords . take 2 . Text.words <$> run (proc "ssh-keygen" ["-y", "-f", repository.signingKey])
        fail (Text.unpack ("the file allowed_signers of " <> commit <> " hasn't the key that signs: swarm@eridu.systems namespaces=\"git\" " <> key))

-- | Puts exactly this commit, and what it descends from, on the public main line. Git refuses it if that has something else.
send :: Repository -> Commit -> IO ()
send repository commit = do
    when (null repository.remotes) (fail "there is no public repository to send to")
    start <- madeOf repository commit >>= maybe (fail (Text.unpack commit <> " wasn't made here")) pure
    verify repository commit
    -- the first last, as what it has counts as sent
    for_ (reverse repository.remotes) \remote -> run (git repository ["push", "--quiet", remote, Text.unpack commit <> ":refs/heads/main"])
    setRef repository "refs/public" commit
    setRef repository "refs/anchor" start
