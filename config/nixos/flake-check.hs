-- | @flake-check FLAKE [slow]@: what @nix flake check@ does, in about a gigabyte: evaluates each output of the flake, and builds its checks, and the slow ones if asked. It takes 'atOnce' times that.
--
-- @nix flake check@ keeps all that it evaluated until its end, some GB for a few NixOS systems. Here a @nix eval@ evaluates 'piece' outputs in turn until it goes over the budget, and another starts from the output that it was at. (nix-eval-jobs does the same, but its workers never collect garbage.) An output that goes over it alone has failed. 'atOnce' of them run beside each other, and the checks build as soon as they are evaluated.
module Main (main) where

import Control.Concurrent (forkIO, modifyMVar, newEmptyMVar, newMVar, putMVar, readMVar, threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception (IOException, try)
import Control.Monad (replicateM_, unless, void, when)
import Data.Aeson (FromJSON, ToJSON, toJSON)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Char (isSpace)
import Data.Foldable (fold, traverse_)
import Data.IORef
import Data.List (mapAccumL, nub, partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Text.IO.Utf8 qualified as Text
import GHC.Generics (Generic)
import System.Environment (getArgs, getEnvironment)
import System.Exit (ExitCode (..), exitFailure)
import System.IO
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process hiding (system)
import System.Timeout (timeout)

-- | The names that lead to an output of the flake.
type Path = [Text]

data Output = Output {path :: Path, derivation :: Text}

newtype Metadata = Metadata {url :: Text}
    deriving (Generic)

instance FromJSON Metadata

data Found = Found {slow :: [Text], paths :: [Path]}
    deriving (Generic)

instance FromJSON Found

-- | nix, and the MiB that an output may take, and by the last of its names those that may take more.
data Settings = Settings {nix :: FilePath, budget :: Int, larger :: Map Text Int, url :: Text}

piece, atOnce :: Int
piece = 20
atOnce = 3

main :: IO ()
main = do
    nix : budget : larger : flake : level <- getArgs
    Metadata{url} <- decoded =<< run nix ["flake", "metadata", "--json", flake]
    -- to unpack a large input takes most of the budget of the output that needs it
    _ <- run nix ["flake", "prefetch-inputs", flake]
    system <- Text.strip <$> run nix ["config", "show", "system"]
    taking <- decoded (Text.pack larger)
    let settings = Settings{nix, url, budget = read budget, larger = taking}
    Found{slow = slowNames, paths} <- decoded =<< run nix (ofOutputs settings pathsOf (toJSON system))
    let (checks, others) = partition ((== ["checks", system]) . take 2) paths
        evaluations = map (map (evaluate settings) . pieces) [checks, [["slowChecks", system, name] | not (null level), name <- slowNames], others]
    results <- pooled atOnce evaluations
    broken <- newIORef []
    case map (fmap fold . sequence) results of
        [evaluatedChecks, evaluatedSlow, evaluatedOthers] -> do
            (fast, badFast) <- evaluatedChecks
            builtFast <- build settings broken fast
            (late, badLate) <- evaluatedSlow
            (rest, badRest) <- evaluatedOthers
            let failed = length (badFast <> badLate <> badRest)
            say (Text.show (length (fast <> late <> rest)) <> " outputs evaluate, " <> Text.show failed <> " don't")
            builtLate <- build settings broken late
            atFault <- nub . reverse <$> readIORef broken
            unless (null atFault) (sayWhy settings atFault)
            unless (builtFast && builtLate && failed == 0) exitFailure
        _ -> pure ()

decoded :: (FromJSON a) => Text -> IO a
decoded = either fail pure . Aeson.eitherDecodeStrict . encodeUtf8

pieces :: [a] -> [[a]]
pieces [] = []
pieces list = let (now, later) = splitAt piece list in now : pieces later

-- | Runs the actions in their order, so many beside each other, and gives what waits for each.
pooled :: Int -> [[IO a]] -> IO [[IO a]]
pooled workers groups = do
    started <- traverse (traverse (\action -> (action,) <$> newEmptyMVar)) groups
    queue <- newMVar (concat started)
    let work =
            modifyMVar queue (pure . \case [] -> ([], Nothing); next : later -> (later, Just next)) >>= traverse_ \(action, result) -> do
                action >>= putMVar result
                work
    replicateM_ workers (forkIO work)
    pure (map (map (readMVar . snd)) started)

-- * Evaluating

pathsOf :: Text
pathsOf =
    "outputs: system: let names = builtins.attrNames;\n\
    \  each = kind: builtins.concatMap (system: map (name: [ kind system name ]) (names outputs.${kind}.${system})) (names (outputs.${kind} or { }));\n\
    \in {\n\
    \  slow = names (outputs.slowChecks.${system} or { });\n\
    \  paths = each \"checks\" ++ each \"packages\" ++ each \"devShells\"\n\
    \    ++ map (system: [ \"formatter\" system ]) (names (outputs.formatter or { }))\n\
    \    ++ map (name: [ \"nixosConfigurations\" name \"config\" \"system\" \"build\" \"toplevel\" ]) (names (outputs.nixosConfigurations or { }));\n\
    \}"

evaluated :: Text
evaluated =
    "outputs: builtins.foldl' (_: path:\n\
    \  let output = builtins.foldl' (value: name: value.${name}) outputs path;\n\
    \  in builtins.trace \"flake-check ${output.drvPath}\" null) null"

ofOutputs :: Settings -> Text -> Aeson.Value -> [String]
ofOutputs settings function argument = ["eval", "--json", "--expr", Text.unpack ("(" <> function <> ") (builtins.getFlake " <> json settings.url <> ").outputs (builtins.fromJSON " <> json (json argument) <> ")")]
  where
    json :: (ToJSON a) => a -> Text
    json = decodeUtf8Lenient . ByteString.Lazy.toStrict . Aeson.encode

run :: FilePath -> [String] -> IO Text
run nix arguments = withCreateProcess (proc nix arguments){std_out = CreatePipe} \_ out _ process -> do
    said <- foldMap ByteString.hGetContents out
    waitForProcess process >>= \case
        ExitSuccess -> pure (decodeUtf8Lenient said)
        ExitFailure _ -> exitFailure

-- | Those of the outputs that evaluate, and the paths of the others.
evaluate :: Settings -> [Path] -> IO ([Output], [Path])
evaluate _ [] = pure ([], [])
evaluate settings paths = do
    environment <- getEnvironment
    nowhere <- openFile "/dev/null" WriteMode
    done <- newIORef []
    over <- newIORef False
    let budgetOf path = Map.findWithDefault settings.budget (last path) settings.larger
        command =
            (proc settings.nix (ofOutputs settings evaluated (toJSON paths)))
                { std_out = UseHandle nowhere
                , std_err = CreatePipe
                , -- a heap that grows by a tenth between collections, not a third
                  env = Just (Map.toList (Map.insert "GC_FREE_SPACE_DIVISOR" "10" (Map.fromList environment)))
                }
        watch process =
            getPid process >>= mapM_ \pid -> do
                at <- length <$> readIORef done
                resident <- residentMiB pid
                when (resident > maximum (map budgetOf (take 1 (drop at paths) <> [last paths | at >= length paths]))) do
                    writeIORef over True
                    signalProcess sigKILL pid
                threadDelay 50_000
                watch process
    withCreateProcess command \_ _ from process -> withAsync (watch process) \_ -> do
        traverse_
            ( `eachLine`
                \line -> case Text.stripPrefix "trace: flake-check " line of
                    Just derivation -> modifyIORef' done (derivation :)
                    _ -> say line
            )
            from
        void (waitForProcess process)
    outputs <- zipWith Output paths . reverse <$> readIORef done
    tooLarge <- readIORef over
    case drop (length outputs) paths of
        path : later | null outputs || not tooLarge -> do
            when tooLarge (say ("error: it takes more than the " <> Text.show (budgetOf path) <> " MiB that an output may"))
            sayFailed "evaluate" path
            (outputs, [path]) `andThen` evaluate settings later
        left -> (outputs, []) `andThen` evaluate settings left
  where
    andThen before = fmap (before <>)

residentMiB :: Pid -> IO Int
residentMiB pid = do
    pages <- words <$> (readFile ("/proc/" <> show pid <> "/statm") `orElse` "")
    pure case pages of
        _ : resident : _ -> read resident * 4096 `div` 2 ^ (20 :: Int)
        _ -> 0

-- | In the words that ci-failed-checks looks for (ci/default.nix).
sayFailed :: Text -> Path -> IO ()
sayFailed what path = say ("error: failed to " <> what <> " attribute '" <> fromMaybe name (Text.stripSuffix ".config.system.build.toplevel" name) <> "'")
  where
    name = Text.intercalate "." path

-- * Building

-- | Whether they all build. The derivations at fault, if they don't, come before those that are there.
build :: Settings -> IORef [Text] -> [Output] -> IO Bool
build _ _ [] = pure True
build settings broken outputs = do
    ended <-
        timeout
            7_200_000_000
            ( withCreateProcess command \to _ from process -> do
                traverse_ (\input -> ByteString.hPut input (encodeUtf8 (Text.unlines [it.derivation <> "^*" | it <- outputs])) >> hClose input) to
                previous <- newIORef Nothing
                traverse_
                    ( `eachLine`
                        \line -> do
                            say line
                            readIORef previous >>= traverse_ \derivation -> unless ("dependenc" `Text.isInfixOf` line) (modifyIORef' broken (derivation :))
                            writeIORef previous (cannotBuild line)
                    )
                    from
                waitForProcess process
            )
    when (isNothing ended) (say "error: the builds took more than 2 hours")
    if ended == Just ExitSuccess
        then pure True
        else do
            traverse_ (\it -> isThere it.derivation >>= \there -> unless there (sayFailed "build" it.path)) outputs
            pure False
  where
    command = (proc settings.nix ["build", "--stdin", "--no-link", "--keep-going", "--print-build-logs"]){std_in = CreatePipe, std_err = CreatePipe}
    isThere derivation = (\(code, _, _) -> code == ExitSuccess) <$> readProcessWithExitCode settings.nix ["path-info", Text.unpack derivation <> "^*"] ""
    cannotBuild line = case Text.breakOn "Cannot build '" line of
        (_, found) | (path, end) <- Text.breakOn "'" (Text.drop 14 found), not (Text.null end) -> Just path
        _ -> Nothing

-- | At the very end, from the line that the merge runner and ci-status look for.
sayWhy :: Settings -> [Text] -> IO ()
sayWhy settings derivations = do
    say "What failed, and why:"
    traverse_ (\derivation -> logOf derivation >>= say . Text.intercalate "\n  " . (nameOf derivation <> ":" :) . why . Text.lines) derivations
  where
    logOf derivation = do
        nowhere <- openFile "/dev/null" WriteMode
        withCreateProcess (proc settings.nix ["log", Text.unpack derivation]){std_out = CreatePipe, std_err = UseHandle nowhere} \_ out _ _ -> decodeUtf8Lenient <$> foldMap ByteString.hGetContents out
    nameOf derivation = let name = Text.drop 44 derivation in fromMaybe name (Text.stripSuffix ".drv" name)

-- | The lines of a build's log that say why it failed: what tasty and the VM tests' driver mark, each with the twelve at most that are indented below it, or else the last ones.
why :: [Text] -> [Text]
why logged = map (Text.take 300) (take 40 (if null said then drop (length logged - 15) logged else said))
  where
    said = catMaybes (snd (mapAccumL next Nothing logged))
    next below line
        | isMarked line = (Just (indent line, 12 :: Int), Just line)
        | Just (outer, left) <- below, left > 0, indent line > outer = (Just (outer, left - 1), Just line)
        | otherwise = (Nothing, Nothing)
    indent = Text.length . Text.takeWhile isSpace
    isMarked line = " !!! Test " `Text.isInfixOf` line || any (isResult (withoutTime line)) ["FAIL", "TIMEOUT"]
    isResult line result = maybe False (\before -> " " `Text.isSuffixOf` before && ":" `Text.isSuffixOf` Text.stripEnd before) (Text.stripSuffix result line)
    withoutTime line
        | ")" `Text.isSuffixOf` line, (before, _) <- Text.breakOnEnd " (" line, not (Text.null before) = Text.dropEnd 2 before
        | otherwise = line

-- * Lines

eachLine :: Handle -> (Text -> IO ()) -> IO ()
eachLine from action = do
    end <- hIsEOF from
    unless end do
        ByteString.Char8.hGetLine from >>= action . decodeUtf8Lenient
        eachLine from action

say :: Text -> IO ()
say line = Text.hPutStr stderr (line <> "\n")

orElse :: IO a -> a -> IO a
orElse action fallback = either (\(_ :: IOException) -> fallback) id <$> try action
