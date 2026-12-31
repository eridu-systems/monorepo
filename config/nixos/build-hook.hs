-- | nix's build-hook: nix asks it @try@ for each derivation, and it answers @decline@ (build it here), @postpone@ (ask again later) or @accept@. It picks the machine and has @nix __build-remote@, given that machine alone, do the rest.
-- usage: build-hook NIX CONFIG VERBOSITY
module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.Async (Async, async, forConcurrently, poll, wait)
import Control.Exception (IOException, bracket, try)
import Control.Monad (forever, unless, void)
import Data.Aeson (FromJSON)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.IORef
import Data.List (elemIndex, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import GHC.Clock (getMonotonicTime)
import GHC.Generics (Generic)
import Network.Socket qualified as Socket
import System.Environment (getArgs)
import System.Exit (ExitCode, die, exitSuccess, exitWith)
import System.IO
import System.Posix.Files (fileOwner, getFileStatus)
import System.Posix.Process (getParentProcessID)
import System.Posix.User (getUserEntryForID, userName)
import System.Process hiding (system)
import System.Timeout (timeout)
import Text.Read (readMaybe)

data Machine = Machine
    { hostName, address, system, sshUser, sshKey :: Text
    , maxJobs :: Int
    , speedFactor :: Double
    , supportedFeatures :: [Text]
    , preferLocalBuildOnly :: Bool
    }
    deriving (Generic)

instance FromJSON Machine

data Config = Config
    { reportPort :: Int
    , turn :: [String]
    -- ^ the command of build-turn, if heavy builds wait here
    , first :: [Text]
    , heavyBuild :: Int
    , sizes :: Map Text Int
    , machines :: [Machine]
    , here :: Machine
    }
    deriving (Generic)

instance FromJSON Config

data Hook = Hook
    { nix :: FilePath
    , verbosity :: String
    , config :: Config
    , settings :: Map ByteString ByteString
    , goesFirst :: Maybe Int
    -- ^ the place in 'first' of the user whose builds these are
    , turn :: IORef (Maybe Turn)
    , reported :: IORef (Double, Maybe Report)
    -- ^ what this machine reported, and when
    }

-- | A place in the queue of the heavy builds (build-turn.hs), for any that takes no more than so many MiB.
data Turn = Turn {size :: Int, process :: ProcessHandle, come :: Async ExitCode}

-- | The memory in KiB that builds may still use, the cores, and the threads that run now.
data Report = Report {available, cores, load :: Double}

data Request = Request {slotHere :: Bool, system :: Text, derivation :: ByteString, features :: [Text]}

main :: IO ()
main = do
    [nix, file, verbosity] <- getArgs
    mapM_ (`hSetBinaryMode` True) [stdin, stderr]
    config <- either die pure =<< Aeson.eitherDecodeFileStrict file
    settings <- Map.fromList <$> readSettings
    goesFirst <- rankOfClient config.first
    turn <- newIORef Nothing
    reported <- newIORef (-10, Nothing)
    let hook = Hook{..}
    forever (readRequest >>= answer hook >>= \said -> ByteString.hPut stderr ("# " <> said <> "\n"))

-- * What nix says

readBytes :: Int -> IO ByteString
readBytes count = do
    bytes <- ByteString.hGet stdin count
    if ByteString.length bytes < count then exitSuccess else pure bytes

readInt :: IO Int
readInt = ByteString.foldr (\byte rest -> fromIntegral byte + 256 * rest) 0 <$> readBytes 8

readString :: IO ByteString
readString = do
    size <- readInt
    ByteString.take size <$> readBytes ((size + 7) `div` 8 * 8)

readSettings :: IO [(ByteString, ByteString)]
readSettings =
    readInt >>= \case
        0 -> pure []
        _ -> (:) <$> ((,) <$> readString <*> readString) <*> readSettings

readRequest :: IO Request
readRequest = do
    asked <- readString
    unless (asked == "try") exitSuccess
    slotHere <- (/= 0) <$> readInt
    system <- decodeUtf8Lenient <$> readString
    derivation <- readString
    count <- readInt
    features <- mapM (const (decodeUtf8Lenient <$> readString)) [1 .. count]
    pure Request{..}

int :: Int -> Builder.Builder
int = Builder.word64LE . fromIntegral

string :: ByteString -> Builder.Builder
string value = int (ByteString.length value) <> Builder.byteString value <> Builder.byteString (ByteString.replicate (negate (ByteString.length value) `mod` 8) 0)

-- * Which machine

answer :: Hook -> Request -> IO ByteString
answer hook request = do
    prefersLocal <- isLocal <$> ByteString.readFile (ByteString.Char8.unpack request.derivation)
    let here = hook.config.here
        allowed machine = prefersLocal || not machine.preferLocalBuildOnly
        able machine = request.system == machine.system && all (`elem` machine.supportedFeatures) request.features && allowed machine
        -- none, for a machine that sent the build here, or --builders ''
        others = if Map.lookup "builders" hook.settings == Just "" then [] else filter able hook.config.machines
        buildHere = buildOn hook request
        refusal = encodeUtf8 here.hostName <> " builds only what has preferLocalBuild, not " <> request.derivation
        choose [] = if request.slotHere && allowed here then buildHere else pure "postpone"
        choose (Nothing : _) = buildHere
        choose (Just machine : rest) = send hook machine request >> choose rest
    if null others
        then if allowed here then buildHere else pure refusal
        else choose =<< ranked hook.config.reportPort ([(machine, Just machine) | machine <- others] <> [(here, Nothing) | request.slotHere, allowed here, able here])
  where
    isLocal text = any (`ByteString.isInfixOf` text) ["(\"preferLocalBuild\",\"1\")", "\\\"preferLocalBuild\\\":true"]

-- | Those whose machines answer, the best first.
ranked :: Int -> [(Machine, a)] -> IO [a]
ranked port machines = do
    reports <- forConcurrently machines \(machine, choice) -> fmap (\said -> (score machine said, choice)) <$> report port machine
    pure (map snd (sortOn (Down . fst) [scored | Just scored <- reports]))

-- | The speed that the load leaves, and less of it where there isn't the memory that most builds do with.
score :: Machine -> Report -> Double
score machine said = min said.available (3 * 2 ^ (20 :: Int)) * machine.speedFactor / (1 + said.load / said.cores)

report :: Int -> Machine -> IO (Maybe Report)
report port machine =
    either (\(_ :: IOException) -> Nothing) (parsed =<<)
        <$> try
            ( timeout 2_000_000 do
                target : _ <- Socket.getAddrInfo (Just Socket.defaultHints{Socket.addrSocketType = Socket.Stream}) (Just (Text.unpack machine.address)) (Just (show port))
                bracket (Socket.openSocket target) Socket.close \socket -> do
                    Socket.connect socket (Socket.addrAddress target)
                    bracket (Socket.socketToHandle socket ReadMode) hClose hGetLine
            )
  where
    parsed line = case mapM readMaybe (words line) of
        Just [available, cores, load] -> Just Report{..}
        _ -> Nothing

-- * Building there

-- | Has the machine build it, and doesn't return, or returns because it has no slot or can't be reached.
send :: Hook -> Machine -> Request -> IO ()
send hook machine request = do
    (Just to, _, Just from, remote) <- createProcess (proc hook.nix ["__build-remote", hook.verbosity]){std_in = CreatePipe, std_err = CreatePipe}
    hSetBinaryMode from True
    Builder.hPutBuilder to do
        Map.foldMapWithKey (\name value -> int 1 <> string name <> string value) (Map.fromList [("builders", builder machine), ("max-jobs", "0")] <> hook.settings)
            <> int 0
            <> string "try"
            <> int 0
            <> string (encodeUtf8 request.system)
            <> string request.derivation
            <> int (length request.features)
            <> foldMap (string . encodeUtf8) request.features
    hFlush to
    let listen =
            hIsEOF from >>= \case
                True -> pure ()
                False ->
                    ByteString.Char8.hGetLine from >>= \case
                        "# accept" -> do
                            ByteString.hPut stderr "# accept\n"
                            -- it has this process's standard error, whose end tells nix that the build is done
                            readIORef hook.turn >>= mapM_ giveUp
                            void (forkIO (forward stdin to >> hClose to))
                            forward from stderr
                            exitWith =<< waitForProcess remote
                        line | "# " `ByteString.isPrefixOf` line -> pure ()
                        line -> ByteString.hPut stderr (line <> "\n") >> listen
    listen
    hClose to
    hClose from
    void (waitForProcess remote)

builder :: Machine -> ByteString
builder machine =
    encodeUtf8 $
        Text.unwords
            [ "ssh-ng://" <> machine.sshUser <> "@" <> machine.hostName
            , machine.system
            , machine.sshKey
            , Text.show machine.maxJobs
            , Text.show machine.speedFactor
            , if null machine.supportedFeatures then "-" else Text.intercalate "," machine.supportedFeatures
            ]

forward :: Handle -> Handle -> IO ()
forward from to = do
    chunk <- ByteString.hGetSome from 65536
    unless (ByteString.null chunk) (ByteString.hPut to chunk >> hFlush to >> forward from to)

-- * Building here

-- | The answer for a build that is this machine's to do: a heavy one, which is one that needs a feature of the machine and not only of its nix, waits for its turn, and a light one while the machine is busy. Nix asks about one derivation at a time, and all others wait meanwhile, so nothing waits for long here.
buildOn :: Hook -> Request -> IO ByteString
buildOn hook request
    | not request.slotHere || null hook.config.turn = pure "decline"
    | null features = do
        -- those who go first have the threads
        busy <- if isJust hook.goesFirst then pure False else isBusy hook
        pure if busy then "postpone" else "decline"
    | otherwise = do
        waiting <- readIORef hook.turn
        turn <- case waiting of
            Just turn | turn.size >= size -> pure turn
            _ -> mapM_ giveUp waiting >> enqueue hook size
        come <- isJust <$> poll turn.come
        writeIORef hook.turn (if come then Nothing else Just turn)
        pure if come then "decline" else "postpone"
  where
    size = maximum [Map.findWithDefault hook.config.heavyBuild feature hook.config.sizes | feature <- features]
    features = filter (/= "ca-derivations") request.features

-- | Waits long enough for a turn that comes at once, as nix asks again only after a second.
enqueue :: Hook -> Int -> IO Turn
enqueue hook size = do
    (_, _, _, process) <- createProcess (proc command (arguments <> [show size, show (fromMaybe 9 hook.goesFirst)])){close_fds = True}
    come <- async (waitForProcess process)
    void (timeout 300_000 (wait come))
    pure Turn{..}
  where
    (command, arguments) = (concat (take 1 hook.config.turn), drop 1 hook.config.turn)

giveUp :: Turn -> IO ()
giveUp turn = terminateProcess turn.process >> void (wait turn.come)

-- | Whether this machine has threads or memory for no more light builds, by what it reported in the last 2 s.
isBusy :: Hook -> IO Bool
isBusy hook = do
    now <- getMonotonicTime
    (since, _) <- readIORef hook.reported
    unless (now - since <= 2) (report hook.config.reportPort hook.config.here >>= \said -> writeIORef hook.reported (now, said))
    maybe False (\said -> said.load > busy * said.cores || said.available < fromIntegral hook.config.heavyBuild * 1024) . snd <$> readIORef hook.reported
  where
    -- the threads that run for each core
    busy = 1.5

-- | nix-daemon runs each client's builds in a process of its own, the parent of this one, whose argument is the client's pid.
rankOfClient :: [Text] -> IO (Maybe Int)
rankOfClient names =
    either (\(_ :: IOException) -> Nothing) id <$> try do
        parent <- getParentProcessID
        arguments <- ByteString.Char8.split '\0' <$> ByteString.readFile ("/proc/" <> show parent <> "/cmdline")
        case arguments of
            _ : client : _ | Just (pid, "") <- ByteString.Char8.readInt client -> do
                owner <- fileOwner <$> getFileStatus ("/proc/" <> show pid)
                user <- getUserEntryForID owner
                pure (elemIndex (Text.pack (userName user)) names)
            _ -> pure Nothing
