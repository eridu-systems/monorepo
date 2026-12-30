{-# LANGUAGE MultilineStrings #-}

-- | The tests and builds of the worktree of eridu that the session is in. Both happen on the machine for builds, to which the tree goes from another one.
--
-- > test "kushim" "fork"
-- > build "checks.x86_64-linux.config-deploy"
module Building (test, build, Failed (..)) where

import Building.Suite qualified as Suite
import Control.Concurrent (newQSem, signalQSem, waitQSem)
import Control.Concurrent.Async (forConcurrently)
import Control.Exception (Exception (..), bracket_, throwIO)
import Control.Monad (when)
import Data.Aeson (FromJSON (..), eitherDecodeFileStrict, withObject, (.:), (.:?))
import Data.Bifunctor (first)
import Data.Either (partitionEithers)
import Data.Foldable (for_)
import Data.List (intercalate, nub)
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Replumb.Command (Command, CommandResult (..), capture, command, quote)
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))

-- | Why it isn't built, or what failed.
newtype Failed = Failed Text
    deriving (Eq, Show)

instance Exception Failed where
    displayException (Failed why) = Text.unpack why

-- | Builds the project (@"hekhal"@), and runs those of its tests that have the text in their names, with the groups before it and dots between: every test, if it is empty. That none has it is an error too.
test :: Text -> Text -> IO ()
test project text = onBuilder ["test", project, text] do
    top <- Text.strip <$> said (command "git" ["rev-parse", "--show-toplevel"])
    isCabal <- doesFileExist (Text.unpack top </> Text.unpack project </> "cabal.project")
    outcomes <- if isCabal then testedWithCabal top project text else tested top project text
    case partitionEithers outcomes of
        ([], passed) | sum passed == 0 -> throwIO (Failed ("No test of " <> project <> " has " <> Text.pack (show text) <> " in its name."))
        ([], _) -> pure ()
        (failed, _) -> throwIO (Failed (Text.intercalate "\n" failed))

-- | Runs the flake's scripts of the project's tests.
tested :: Text -> Text -> Text -> IO [Either Text Int]
tested top project text = do
    scripts <- Text.unpack . (<> "/bin") . Text.strip <$> said (bash building ["legacyPackages.x86_64-linux.tests." <> project])
    names <- listDirectory scripts
    room <- newQSem 8
    forConcurrently names \name -> bracket_ (waitQSem room) (signalQSem room) do
        let suite = project <> " " <> Text.pack name
        ran suite (Text.unpack top </> ".run-tests" </> Text.unpack project </> name) (command (Text.pack (scripts </> name)) ("--timeout=300s" : selecting text))

-- | Runs a suite, whose output goes to the file, and says how many tests passed.
ran :: Text -> FilePath -> Command -> IO (Either Text Int)
ran name file suite = do
    createDirectoryIfMissing True (takeDirectory file)
    outcome <- Suite.run 600 file suite
    for_ outcome \passed -> when (passed > 0) (Text.IO.putStrLn (name <> ": " <> Text.pack (show passed) <> " passed"))
    pure (first (\failed -> name <> ":\n" <> failed <> "All it wrote: " <> Text.pack file) outcome)

testedWithCabal :: Text -> Text -> Text -> IO [Either Text Int]
testedWithCabal top project text = do
    shell <- Text.strip <$> said (bash compiling [top, project])
    let products = Text.unpack top </> Text.unpack project </> "dist-newstyle"
    Plan programs <- eitherDecodeFileStrict (products </> "cache/plan.json") >>= either (throwIO . Failed . Text.pack) pure
    let path = Text.pack (intercalate ":" (nub [takeDirectory program.file | program <- programs, program.kind == "exe"]))
        run suite = do
            let file = products </> "logs" </> Text.unpack (suite.package <> "-" <> suite.name <> ".txt")
            ran (suite.package <> " " <> suite.name) file (bash inShell ([shell, Text.pack suite.directory, path, Text.pack suite.file, "--color=never", "--timeout=300s"] <> selecting text))
    traverse run (filter ((== "test") . (.kind)) programs)

-- | Builds an output of the flake, and prints where in the store of the machine for builds it is.
build :: Text -> IO ()
build attribute = onBuilder ["build", attribute] (said (bash building [attribute]) >>= Text.IO.putStr)

-- | What cabal's plan has of the project's own programs.
newtype Plan = Plan [Program]

data Program = Program {package, kind, name :: Text, file, directory :: FilePath}

instance FromJSON Plan where
    parseJSON = withObject "plan" \plan -> Plan . catMaybes <$> (plan .: "install-plan" >>= traverse program)
      where
        program = withObject "unit" \unit -> do
            component <- unit .:? "component-name"
            file <- unit .:? "bin-file"
            style <- unit .:? "style"
            case (Text.breakOn ":" <$> component, file) of
                (Just (kind, name), Just binary) | style == Just ("local" :: Text) -> do
                    source <- unit .: "pkg-src"
                    directory <- source .: "path"
                    package <- unit .: "pkg-name"
                    pure (Just Program{package, kind, name = Text.drop 1 name, file = binary, directory})
                _ -> pure Nothing

-- | Tasty's arguments for the tests whose name contains the text, which is an expression of its own language otherwise.
selecting :: Text -> [Text]
selecting text = if Text.null text then [] else ["-p", "$0 ~ /" <> Text.replace "/" "\\/" (Text.replace "\\" "\\\\" text) <> "/"]

said :: Command -> IO Text
said running =
    capture running >>= \result -> case result.exitCode of
        ExitSuccess -> pure result.stdout
        ExitFailure _ -> throwIO (Failed (Text.unlines (told (filter (not . isProgress) (Text.lines result.stderr)))))
  where
    -- of a build's failures, what their logs say
    told written = case mapMaybe (Text.stripPrefix "> " . Text.stripStart) written of
        [] -> written
        logs -> nub logs
    isProgress line = "[" `Text.isPrefixOf` line && any (`Text.isInfixOf` line) ["] Compiling ", "] Linking "]

bash :: Text -> [Text] -> Command
bash script arguments = command "bash" (["-euc", script, "bash"] <> arguments)

-- | Does it here on the machine for builds, and otherwise has the program @building@ do it there, in a copy of the worktree that is kept for the next time. What the tests write comes back.
onBuilder :: [Text] -> IO () -> IO ()
onBuilder arguments here = do
    isElsewhere <- doesFileExist "/etc/eridu/build-host"
    if isElsewhere then said (bash shipping [Text.unwords ("building" : map quote arguments)]) >>= Text.IO.putStr else here

shipping :: Text
shipping =
    """
    cd "$(git rev-parse --show-toplevel)"
    host=$(cat /etc/eridu/build-host)
    there=subagents/work/$(id -un)-$(basename "$PWD")
    # by what files say, so that only what changed is new to cabal
    synced() { rsync -rlpc --exclude=/.git --filter=':- .gitignore' "$@"; }
    synced --delete-after ./ "$host:$there"
    # it ends there when its input does, which is when this ends
    held=$(mktemp -u)
    mkfifo "$held"
    exec 3<> "$held"
    status=0
    { rm "$held"; ssh -o ServerAliveInterval=30 "$host" "cd $there && git init -q && git add -A && $1"; } < "$held" 3>&- || status=$?
    synced --update "$host:$there/" ./
    exit $status
    """

-- | Prints the file with the environment of the project's dev shell, which is made anew once a file changes that the shell may be made of: any but the project's own Haskell.
compiling :: Text
compiling =
    """
    cd "$1"
    products=$1/$2/dist-newstyle
    mkdir -p "$products"
    exec 9> "$products/lock"
    flock 9
    key=$(git ls-files -z --cached --others --exclude-standard -- ":!$2/*.hs" | xargs -0 sha256sum 2> /dev/null | sha256sum | cut -c1-16)
    shell=$products/shell-$key
    cd "$2"
    if [ ! -e "$shell.sh" ]; then
      rm -rf "$products"/shell-*
      nix print-dev-env --no-warn-dirty --profile "$shell" "..#$2" > "$shell.new"
      # without the caller's variables, and the temporary directory that it makes
      env -i HOME="$HOME" PATH="$PATH" bash -c 'source "$1" > /dev/null; rmdir "$NIX_BUILD_TOP"; unset NIX_BUILD_TOP TMP TMPDIR TEMP TEMPDIR PWD OLDPWD SHLVL; export -p' bash "$shell.new" > "$shell.part"
      mv "$shell.part" "$shell.sh"
    fi
    echo "$shell.sh"
    source "$shell.sh"
    renice -n 19 $$ > /dev/null
    ionice -c3 -p $$
    compile() { cabal build --enable-tests all "$@"; }
    if compile --dry-run 2>&1 | grep -q '^Up to date'; then exit; fi
    build-turn 2048 0
    compile >&2
    """

inShell :: Text
inShell =
    """
    source "$1"
    # for sessions that the tests make, which load the project's own packages
    export GHC_PACKAGE_PATH=$(echo "$(dirname "$1")"/packagedb/ghc-*):
    cd "$2"
    export PATH=$3:$PATH
    shift 3
    exec "$@"
    """

-- | What evaluates is gone while it builds, as it takes up to 3 GB.
building :: Text
building =
    """
    cd "$(git rev-parse --show-toplevel)"
    build-turn
    derivation=$(nix path-info --no-warn-dirty --derivation ".#$1")
    nix build --no-link --print-out-paths --quiet --keep-going --log-lines 200 "$derivation^*"
    """
