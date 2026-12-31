-- | Sessions in this process, which share one GHC: a further one costs little memory, and none sees another's names.
module Replumb.Interpreter (
    Interpreter,
    withInterpreter,
    Home (..),
    start,
) where

import Control.Concurrent.Async (Async, asyncWithUnmask, waitCatch)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar, withMVar)
import Control.Concurrent.STM (STM, atomically, check, newTVarIO, readTVar, retry, writeTVar)
import Control.Exception (SomeAsyncException (..), SomeException, catch, finally, fromException, throwIO)
import Control.Monad (foldM, forM_, join, unless, void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import GHC qualified
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import Replumb.Client
import Replumb.Files qualified as Files
import Replumb.Haskell qualified as Haskell
import Replumb.Internal.Log qualified as Log
import Replumb.Internal.REPL.Bridge (Captured (..))
import Replumb.Internal.Renamed (renamed, renamedFile)
import Replumb.Internal.Session (Layer (..), replaceSessionLayer, sessionLayer)
import Replumb.Protocol (Home (..))
import Replumb.REPL (REPL)
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure (REPLFailure (..), explaining, notInScope, render)
import Replumb.REPL.Failure qualified as Failure
import Replumb.REPL.Part (Origin, Part, Shown)
import Replumb.REPL.Part qualified as Part
import Replumb.REPL.Statement (Bound (..), ExecResult (..), Item (..), Kind (..), Ran (..))
import Replumb.Snapshot (hashOfBytes, needed, reachable)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath (dropDrive, takeDirectory, (</>))

-- | GHC, and the directory for what sessions write.
data Interpreter = Interpreter {repl :: REPL IO, directory :: FilePath}

-- | Runs the action with an interpreter, and with the process's standard output and error taken over for the sessions' statements. A process has one.
withInterpreter :: FilePath -> (Interpreter -> IO a) -> IO a
withInterpreter directory action = do
    createDirectoryIfMissing True directory
    repl <- REPL.newREPL REPL.ioConfiguration
    REPL.withProcessOutput repl (action Interpreter{repl, directory})

-- | A session made from the snapshot, given what has the bytes of its values. A definition is compiled, and a value read, once code has a use for it.
start :: Interpreter -> Home -> (Hash -> IO (Maybe ByteString)) -> Snapshot -> IO Session
start interpreter home fetch snapshot = do
    directory <- maybe (pure home.directory) (\path -> doesDirectoryExist path >>= \there -> pure (if there then path else home.directory)) snapshot.place.directory
    repl <- REPL.newScope interpreter.repl directory home.environment
    REPL.inSession repl (replaceSessionLayer Layer{directories = snapshot.place.paths, environment = (renamed snapshot).place.variables})
    state <- newMVar (initially snapshot)
    let live = Live{repl, state, fetch, directory = interpreter.directory}
    statements <- newMVar Map.empty
    pure
        Session
            { start = \name code -> modifyMVar statements \running -> case Map.lookup name running of
                Just (statement, _) -> pure (running, statement)
                Nothing -> do
                    (statement, thread) <- begin live code (modifyMVar_ statements (pure . Map.delete name))
                    pure (Map.insert name (statement, thread) running, statement)
            , find = \name -> fmap fst . Map.lookup name <$> readMVar statements
            , snapshot = withMVar state (fullSnapshot live)
            , end = do
                started <- modifyMVar statements \running -> pure (Map.empty, Map.elems running)
                forM_ started \(statement, _) -> statement.stop
                forM_ started \(_, thread) -> waitCatch thread
                modifyMVar_ state \now -> now{owners = Map.empty, parts = Map.empty} <$ onSession repl (Part.forget (Map.keysSet now.owners))
            }

-- | A session, as its statements have it.
data Live = Live {repl :: REPL IO, state :: MVar State, fetch :: Hash -> IO (Maybe ByteString), directory :: FilePath}

data State = State
    { definitions :: Map Hash Definition
    , allSettings :: Map Hash Settings
    , current :: Maybe Hash
    -- ^ The settings of the session now.
    , files :: [(FilePath, Hash)]
    , parts :: Map Hash Part
    -- ^ What of the definitions is in the interpreter.
    , owners :: Map Origin (Map Name Hash)
    -- ^ The definition that a name of the interpreter's is of.
    , pending :: Map Hash (Set Name)
    -- ^ The snapshot's scope, as far as nothing has needed it yet.
    , failures :: Map Hash Text
    , blanks :: Map Hash Blank
    , saved :: Map Hash ByteString
    , begun :: Bool
    , told :: Snapshot
    -- ^ What the results so far have said, and how many those are.
    , results :: Int
    , running :: Int
    , kept :: Int
    -- ^ How many parts the last 'forgetting' left.
    }

-- | A scope with some settings, and nothing defined, and the imports of the settings that GHC no longer takes, with why.
data Blank = Blank {repl :: REPL IO, refused :: [(Text, SomeException)]}

initially :: Snapshot -> State
initially snapshot =
    State
        { definitions = today.definitions
        , allSettings = today.allSettings
        , current = today.settings
        , files = snapshot.place.files
        , parts = Map.empty
        , owners = Map.empty
        , pending = snapshot.scope
        , failures = Map.empty
        , blanks = Map.empty
        , saved = Map.empty
        , begun = False
        , told = snapshot
        , results = snapshot.number
        , running = 0
        , kept = 0
        }
  where
    today = renamed snapshot

-- Statements

begin :: Live -> Code -> IO () -> IO (Statement, Async Result)
begin live code forget = do
    written <- Log.open live.directory
    stopped <- newTVarIO False
    sink <- REPL.textSink 0 \stream text -> Log.append written Chunk{stream = streamOf stream, text}
    thread <- asyncWithUnmask \unmask -> unmask (REPL.withOutput live.repl sink (executed (readTVar stopped >>= check))) `finally` Log.finish written
    pure (Statement{output = Log.source written, result = waitCatch thread >>= either throwIO pure, stop = atomically (writeTVar stopped True), forget}, thread)
  where
    executed interruption = do
        modifyMVar_ live.state \state -> pure state{running = state.running + 1}
        outcome <- execute live interruption code
        modifyMVar live.state \state -> do
            let ended = state{results = state.results + 1, running = state.running - 1}
            (now, kept) <-
                if ended.begun
                    then liveScope live ended >>= \shown -> (,) <$> snapshotOf live shown ended <*> forgetting live shown ended
                    else pure (ended.told, ended)
            let result =
                    Result
                        { shown = either (Left . render) (Right . (.shown)) outcome
                        , bound = either (const []) (List.nub . filter (/= "it") . (.bound)) outcome
                        , change = difference state.told now
                        , values = state.saved
                        }
            pure (kept{told = now, saved = Map.empty}, result)
    streamOf = \case
        REPL.Standard -> Standard
        REPL.Error -> Error
        REPL.Value -> Shown

execute :: Live -> STM () -> Code -> IO (Either REPLFailure ExecResult)
execute live interruption code = (REPL.execStatement (REPL.preparing restoring live.repl) (const (REPL.Runner id)) (modifyMVar_ live.state . record live) interruption code >>= either (fmap Left . explained) (pure . Right)) `catch` unrestored
  where
    -- what goes wrong as the session is made again is the statement's failure, not its client's
    unrestored why = case fromException why of
        Just (SomeAsyncException _) -> throwIO why
        Nothing -> pure (Left (Failure.failure why))
    restoring submitted = modifyMVar_ live.state (\state -> prepared live state >>= restoreFor live submitted)
    explained failure = withMVar live.state \state ->
        pure (explaining (\name -> listToMaybe [why | (hash, names) <- Map.toList state.pending, any ((== name) . textOf) names, Just why <- [Map.lookup hash state.failures]]) failure)

-- | The state once the session has its files and settings, which it gets for its first statement: whoever is asked for the texts of the files has the session by then.
prepared :: Live -> State -> IO State
prepared live state
    | state.begun = pure state
    | otherwise = do
        (files, saved) <- filesToday live state
        loadFiles live{fetch = \hash -> maybe (live.fetch hash) (pure . Just) (Map.lookup hash saved)} files
        let ready = state{begun = True, files, saved}
        case state.current >>= (`Map.lookup` state.allSettings) of
            Just settings -> ready <$ onSession live.repl (Part.set (partSettings settings))
            Nothing -> do
                imported <- newIORef ready
                REPL.execStatement live.repl (const (REPL.Runner id)) (\ran -> readIORef imported >>= record live ran >>= writeIORef imported) retry "import Replumb\nimport Replumb.Introspection" >>= either throwIO (const (readIORef imported))

-- | The files, and the texts of those that the modules' names of today change.
filesToday :: Live -> State -> IO ([(FilePath, Hash)], Map Hash ByteString)
filesToday live state = case renamedFile state.told of
    Nothing -> pure (state.files, Map.empty)
    Just renaming -> fmap Map.unions . unzip <$> traverse today state.files
      where
        today (path, hash) = do
            before <- fileText live path hash
            pure case encodeUtf8 . renaming . decodeUtf8Lenient <$> before of
                Just text | Just text /= before -> ((path, hashOfBytes text), Map.singleton (hashOfBytes text) text)
                _ -> ((path, hash), Map.empty)

-- What statements define

record :: Live -> Ran -> State -> IO State
record live ran state = case ran.item.kind of
    Import -> resettled
    Setting -> resettled >>= reloaded
    Declaration -> pure (source ran.item.source)
    Let -> pure (source ran.item.source)
    Action -> foldM bindName state (List.nub ran.item.names)
  where
    resettled = do
        Part.Settings{imports, extensions} <- onSession live.repl Part.settings
        let kept = Settings{imports, extensions}
        pure state{allSettings = Map.insert (hashOf kept) kept state.allSettings, current = Just (hashOf kept)}
    reloaded now = do
        paths <- REPL.loadedFiles live.repl
        texts <- traverse ByteString.readFile paths
        let files = [(path, hashOfBytes text) | (path, text) <- zip paths texts]
        pure if files == now.files then now else now{files, blanks = Map.empty, saved = now.saved <> Map.fromList [(hashOfBytes text, text) | text <- texts]}
    settings = fromMaybe (hashOf ()) state.current
    scope = scopeOf state ran.scope
    source text = define state Nothing Definition{content = Written text, uses, settings, instances}
      where
        mentioned = Part.mentions text
        own = foldMap (Set.map nameOf) (Part.names ran.part)
        uses = using (Map.keysSet (Map.filter (any (\name -> textOf name `Set.member` mentioned && name `Set.notMember` own)) scope)) Map.empty
    using direct named = Map.fromSet (\hash -> Map.findWithDefault Set.empty hash scope <> Map.findWithDefault Set.empty hash named) (needed state.definitions (Map.keysSet state.parts) direct)
    -- Those that are of no class or type of the item's own, and a declaration that makes nothing with a name, such as a @default@, which all code may use.
    instances =
        [madeBy state heads | heads <- Part.instanceHeads ran.part, Set.disjoint heads ran.part.origins]
            <> [Set.empty | Map.null (Part.names ran.part), null (Part.instanceHeads ran.part)]
    bindName now name = do
        (captured, derived) <- maybe (pure (Unserialisable, mempty)) saving bound
        shown <- case captured of
            Captured _ -> pure Nothing
            _ -> maybe (pure Nothing) (join . onSession live.repl . (.glimpsed)) bound
        let types = scopeOf now (Part.typesIn ran.part)
            stays why = define now (Just name) Definition{content = Stays{variable = name, why = name <> " " <> why, source = Text.strip ran.item.source, shown}, uses = Map.empty, settings, instances = []}
        pure case captured of
            Captured Binding{typeName, modules, bytes} ->
                let value = hashOfBytes bytes
                    known = define now (Just name) Definition{content = Saved{variable = name, typeName, modules, shape = shapeIn name ran.part, value, derived = scopeOf now derived}, uses = using (Map.keysSet types) types, settings, instances = []}
                 in known{saved = Map.insert value bytes known.saved}
            TooLarge -> stays "was too large to save, and stayed in the session that bound it"
            Unserialisable -> stays "can't be saved, and stayed in the session that bound it"
      where
        bound = List.find ((== name) . (.name)) ran.bounds
        saving found =
            found.serialised >>= \case
                Unserialisable -> onSession live.repl found.derivedly >>= maybe (pure (Unserialisable, mempty)) (\(action, types) -> (,types) <$> action)
                captured -> pure (captured, mempty)
    define now only definition =
        now
            { definitions = Map.insert hash definition now.definitions
            , parts = Map.insert hash ran.part now.parts
            , owners = Map.unionWith (<>) (owned hash only ran.part) now.owners
            , failures = Map.delete hash now.failures
            }
      where
        hash = hashOf definition

-- The names of the part are the definition's: all of them, or the one.
owned :: Hash -> Maybe Text -> Part -> Map Origin (Map Name Hash)
owned hash only part = Map.unionWith (<>) (Map.map (Map.fromSet (const hash) . Set.filter ours . Set.map nameOf) (Part.names part)) (Map.fromSet (const Map.empty) part.origins)
  where
    ours name = maybe True (== textOf name) only

shapeIn :: Text -> Part -> Hash
shapeIn variable part = hashOf (Map.lookup variable (Part.shapes part))

madeBy :: State -> Set Origin -> Set Hash
madeBy state origins = foldMap (Set.fromList . Map.elems) (Map.restrictKeys state.owners origins)

scopeOf :: State -> Shown -> Map Hash (Set Name)
scopeOf state shown = Map.fromListWith (<>) [(hash, Set.singleton name) | (origin, names) <- Map.toList shown, Just ours <- [Map.lookup origin state.owners], name <- map nameOf (Set.toList names), Just hash <- [Map.lookup name ours]]

liveScope :: Live -> State -> IO (Map Hash (Set Name))
liveScope live state = scopeOf state <$> onSession live.repl (Part.shown . GHC.hsc_IC <$> GHC.getSession)

-- | Of what is in the interpreter, and what is still to be put there.
fullSnapshot :: Live -> State -> IO Snapshot
fullSnapshot live state = if state.begun then liveScope live state >>= \shown -> snapshotOf live shown state else pure state.told

-- | The snapshot, given what of the definitions is in scope.
snapshotOf :: Live -> Map Hash (Set Name) -> State -> IO Snapshot
snapshotOf live inScope state = do
            let shown = Set.delete (Value "it") <$> inScope
            Layer{directories, environment} <- REPL.inSession live.repl sessionLayer
            Files.Path directory <- REPL.inSession live.repl Files.pwd
            program <- lookupEnv "REPLUMB_PROGRAM"
            let loose = Map.fromSet (const Set.empty) (Set.filter (isLoose state) (Map.keysSet state.parts))
                kept hash names = not (Set.null names) || isLoose state hash
                scope = Map.filterWithKey kept (Map.unionsWith (<>) [shown, withoutNames shown state.pending, loose])
                definitions = Map.restrictKeys state.definitions (reachable state.definitions (Map.keysSet scope))
                allSettings = Map.restrictKeys state.allSettings (foldMap Set.singleton state.current <> foldMap (Set.singleton . (.settings)) definitions)
            pure Snapshot{definitions, allSettings, scope, settings = state.current, place = Place{directory = Just directory, paths = directories, variables = environment, files = state.files, program}, number = state.results}

-- | Without the definitions that nothing of those in scope leads to, which leave the interpreter too. That looks at all of them, so it waits until there are some more. A statement that runs may still use what another has replaced.
forgetting :: Live -> Map Hash (Set Name) -> State -> IO State
forgetting live shown state
    | state.running > 0 || Map.size state.parts <= state.kept + state.kept `div` 32 = pure state
    | otherwise = do
        let kept = leadingTo (Map.keysSet shown <> Map.keysSet state.pending <> Set.filter (isLoose state) (Map.keysSet state.definitions))
            parts = Map.restrictKeys state.parts kept
            origins = foldMap (.origins) parts
            isGone origin names = Set.notMember origin origins && Set.disjoint kept (Set.fromList (Map.elems names))
            (gone, owners) = Map.partitionWithKey isGone state.owners
        unless (Map.null gone) (onSession live.repl (Part.forget (Map.keysSet gone)))
        pure state{definitions = Map.restrictKeys state.definitions kept, parts, owners, failures = Map.restrictKeys state.failures kept, kept = Map.size parts}
  where
    -- A value that isn't saved doesn't say what types it has.
    leadingTo from
        | types `Set.isSubsetOf` found = found
        | otherwise = leadingTo (found <> types)
      where
        found = reachable state.definitions from
        types = foldMap (Map.keysSet . scopeOf state . Part.typesIn) (Map.restrictKeys state.parts found)

isLoose :: State -> Hash -> Bool
isLoose state hash = maybe False (not . null . (.instances)) (Map.lookup hash state.definitions)

-- A name that was bound since isn't what it was.
withoutNames :: Map Hash (Set Name) -> Map Hash (Set Name) -> Map Hash (Set Name)
withoutNames shown = fmap (Set.\\ Set.unions (Map.elems shown))

-- What snapshots define

-- | Puts what the code may use of the snapshot into the session.
restoreFor :: Live -> Code -> State -> IO State
restoreFor live code state
    | Map.null state.pending = pure state
    | otherwise = do
        shown <- liveScope live state
        let waiting = withoutNames shown state.pending
            mentioned = Set.unions (Part.mentions code.text : map (Part.mentions . (.typeName)) code.bindings)
            used = Map.keysSet (Map.filter (any ((`Set.member` mentioned) . textOf)) (Map.unionWith (<>) shown waiting))
            wanted = inOrder state.definitions (needed state.definitions (Set.filter (isLoose state) (Map.keysSet waiting)) used)
        restored <- foldM (restore live) state{pending = waiting} wanted
        let brought = [(hash, part) | hash <- wanted, Map.notMember hash state.parts, Just part <- [Map.lookup hash restored.parts]]
        void (onSession live.repl (forM_ brought \(hash, part) -> Part.include (foldMap (Set.map haskellName) (Map.lookup hash waiting)) part))
        pure restored{pending = Map.withoutKeys waiting (Set.fromList (map fst brought))}

-- | Those that others use before them.
inOrder :: Map Hash Definition -> Set Hash -> [Hash]
inOrder definitions = List.sortOn (Set.size . reachable definitions . Set.singleton) . Set.toList

-- | Compiles the definition in a scope that has what it was compiled with, and nothing else.
restore :: Live -> State -> Hash -> IO State
restore live state hash
    | Map.member hash state.parts || Map.member hash state.failures = pure state
    | otherwise = case Map.lookup hash state.definitions of
        Nothing -> pure (failed state "its definition is missing from the snapshot")
        Just definition -> case definition.content of
            Stays{why, source, shown} -> pure (failed state (why <> ": " <> source <> foldMap ("\nit showed: " <>) shown))
            Written source -> do
                used <- foldM (restore live) state (inOrder state.definitions (Map.keysSet definition.uses))
                compiling definition used \scope ran -> void <$> REPL.execStatement scope (const (REPL.Runner id)) ran retry Code{text = source, bindings = []}
            Saved{variable, typeName, modules, value, derived} ->
                live.fetch value >>= \case
                    Nothing -> pure (failed state (variable <> "'s value is no longer kept"))
                    Just bytes -> do
                        used <- foldM (restore live) state (inOrder state.definitions (Map.keysSet definition.uses))
                        let unasked = Map.fromListWith (<>) [(origin, Set.singleton (haskellName name)) | (origin, names) <- Map.toList used.owners, (name, owner) <- Map.toList names, maybe False (Set.member name) (Map.lookup owner derived)]
                        compiling definition used \scope -> REPL.rebind scope unasked Binding{variable, typeName, modules, bytes}
  where
    failed now why = now{failures = Map.insert hash why now.failures}
    compiling definition now run' = do
        (blank, ready) <- blankWith live definition.settings now
        scope <- REPL.copyScope blank.repl
        void (onSession scope (forM_ (inOrder now.definitions (Map.keysSet definition.uses)) \used -> forM_ (Map.lookup used now.parts) (Part.include (foldMap (Set.map haskellName) (Map.lookup used definition.uses)))))
        made <- newIORef mempty
        -- What the definitions hide was told when they first ran.
        REPL.withOutput scope REPL.Sink{write = \_ _ -> pure (), value = const (pure ()), colours = False, identity = 0} (run' scope (\ran -> modifyIORef' made (<> ran.part))) >>= \case
            Right () -> do
                part <- readIORef made
                pure if hasChanged definition.content part then failed ready (maybe "" (<> "'s type has changed since it was saved") (variableOf definition.content)) else ready{parts = Map.insert hash part ready.parts, owners = Map.unionWith (<>) (owned hash (variableOf definition.content) part) ready.owners}
            Left failure -> pure (failed ready (because definition blank now failure))
    hasChanged content part = case content of
        Saved{variable, shape} -> shapeIn variable part /= shape
        _ -> False
    variableOf = \case
        Written _ -> Nothing
        bound -> Just bound.variable
    because definition blank now failure =
        fromMaybe
            (Text.intercalate "\n" (ended definition.content : described definition.content : render failure : [import' <> ": " <> render (Failure.failure why) | (import', why) <- blank.refused]))
            (listToMaybe [excerpt (described definition.content) <> " uses " <> missing <> ": " <> why | missing <- notInScope failure, (used, names) <- Map.toList definition.uses, any ((== missing) . textOf) names, Just why <- [Map.lookup used now.failures]])
    ended = \case
        Written _ -> "it no longer compiles:"
        _ -> "it can no longer be read:"
    described = \case
        Written source -> source
        Saved{variable, typeName} -> variable <> " :: " <> typeName
        bound -> bound.variable

blankWith :: Live -> Hash -> State -> IO (Blank, State)
blankWith live settings state = case Map.lookup settings state.blanks of
    Just blank -> pure (blank, state)
    Nothing -> do
        repl <- REPL.blankScope live.repl
        refused <- maybe (pure []) (onSession repl . Part.set . partSettings) (Map.lookup settings state.allSettings)
        let blank = Blank{repl, refused}
        pure (blank, state{blanks = Map.insert settings blank state.blanks})

-- | Loads the files, each from its path if it is as it was, and else as it was.
loadFiles :: Live -> [(FilePath, Hash)] -> IO ()
loadFiles live files = forM_ files \(path, hash) -> do
    asItWas <- isAsItWas path hash
    found <-
        if asItWas
            then pure (Just path)
            else
                live.fetch hash >>= traverse \text -> do
                    let copy = live.directory </> "files" </> dropDrive path
                    createDirectoryIfMissing True (takeDirectory copy)
                    copy <$ ByteString.writeFile copy text
    forM_ found (REPL.load live.repl)

fileText :: Live -> FilePath -> Hash -> IO (Maybe ByteString)
fileText live path hash = isAsItWas path hash >>= \asItWas -> if asItWas then Just <$> ByteString.readFile path else live.fetch hash

isAsItWas :: FilePath -> Hash -> IO Bool
isAsItWas path hash = doesFileExist path >>= \there -> if there then (== hash) . hashOfBytes <$> ByteString.readFile path else pure False

-- Names

textOf :: Name -> Text
textOf = \case
    Value text -> text
    Type text -> text

nameOf :: Haskell.Name -> Name
nameOf name = if name.namespace == Just Haskell.Types then Type name.text else Value name.text

haskellName :: Name -> Haskell.Name
haskellName = \case
    Value text -> Haskell.Name (Just Haskell.Values) text
    Type text -> Haskell.Name (Just Haskell.Types) text

partSettings :: Settings -> Part.Settings
partSettings Settings{imports, extensions} = Part.Settings{imports, extensions}

onSession :: REPL IO -> GHC.Ghc a -> IO a
onSession repl action = REPL.onSession repl action >>= either throwIO pure

firstLine :: Text -> Text
firstLine = Text.strip . Text.takeWhile (/= '\n') . Text.stripStart

excerpt :: Text -> Text
excerpt source = if Text.length source > 120 || Text.any (== '\n') (Text.strip source) then Text.take 120 (firstLine source) <> " …" else Text.strip source
