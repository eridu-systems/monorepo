-- | What the specs share.
module Support (
    Loaded (..),
    withREPL,
    withLoaded,
    withLoadedOn,
    reload,
    rebuild,
    buildModule,
    runSetup,
    succeeded,
    exec,
    showing,
    plainShown,
    statementIn,
    codeOf,
    runCode,
    uninterrupted,
    rejected,
    importedModules,
    emitted,
    rc,
    volumeModule,
    writeDevShellFlake,
    failing,
    plainDocOf,
    bindGates,
    collecting,
) where

import Control.Concurrent.MVar qualified as MVar
import Control.Concurrent.STM qualified as STM
import Control.Monad qualified as Monad
import Data.ByteString qualified as ByteString
import Data.Functor ((<&>))
import Data.IORef qualified as IORef
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Text.IO qualified as Text.IO
import GHC qualified
import Replumb.Code (Code)
import Replumb.Code qualified as Code
import Replumb.Display (ToDisplay (..))
import Replumb.Display qualified as Display
import Replumb.Generation qualified as Generation
import Replumb.Generation.Build qualified as Build
import Replumb.Haskell (Name (..))
import Replumb.Internal.REPL.Bridge qualified as Bridge
import Replumb.Internal.Session qualified as Session
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.REPL.Statement qualified as Statement
import System.Directory qualified as Directory
import System.FilePath ((</>))
import System.IO.Temp qualified as Temp
import Test.Tasty.HUnit qualified as HUnit

type REPL = REPL.REPL IO

-- | A fresh REPL, and a directory for what its code writes.
withREPL :: (REPL -> FilePath -> IO a) -> IO a
withREPL action = Temp.withSystemTempDirectory "replumb" \directory -> REPL.newREPL REPL.ioConfiguration >>= (`action` directory)

-- | A REPL with an RC module loaded, and where.
data Loaded host = Loaded {configuration :: REPL.Configuration host, repl :: REPL.REPL host, path :: FilePath, directory :: FilePath}

-- | Runs the action with a REPL that has the RC lines loaded.
withLoaded :: [String] -> (Loaded IO -> IO a) -> IO a
withLoaded = withLoadedOn REPL.ioConfiguration

-- | Runs the action with a REPL of the configuration that has the RC lines loaded.
withLoadedOn :: REPL.Configuration host -> [String] -> (Loaded host -> IO a) -> IO a
withLoadedOn configuration contents action = Temp.withSystemTempDirectory "replumb" \directory -> do
    repl <- REPL.newREPL configuration
    let loaded = Loaded{configuration, repl, path = directory </> "rc.hs", directory}
    reload loaded contents
    action loaded

logging :: FilePath -> [String]
logging directory =
    [ "emit :: String -> IO ()"
    , "emit line = appendFile " <> show (directory </> "log") <> " (line <> \"\\n\")"
    ]

-- | The lines that the RC code has emitted.
emitted :: FilePath -> IO [Text.Text]
emitted directory =
    Directory.doesFileExist (directory </> "log") >>= \case
        True -> Text.lines <$> Text.IO.readFile (directory </> "log")
        False -> pure []

-- | An RC module's lines.
rc :: [String]
rc =
    [ "import Data.Text qualified as Text"
    , "import Replumb.Command"
    , "-- | The number of the beast."
    , "beast :: Int"
    , "beast = 666"
    , "setup :: IO ()"
    , "setup = emit \"set up\""
    ]

-- | Declarations to add to the RC module, which show how a data type, a class and an instance are written as documentation.
volumeModule :: [String]
volumeModule =
    [ "-- | How loud."
    , "data Volume"
    , "    = Quiet"
    , "    -- ^ Barely there."
    , "    | Loud"
    , "        { decibels :: Int"
    , "        -- ^ How many."
    , "        , echo :: Bool"
    , "        }"
    , "    deriving (Show)"
    , ""
    , "-- | What can be turned up."
    , "class Adjustable a where"
    , "    -- | One step louder."
    , "    louder :: a -> a"
    , "    quieter :: a -> a"
    , ""
    , "instance Adjustable Volume where"
    , "    louder = id"
    , "    quieter = id"
    ]

-- | Writes the RC module, the lines and what it says that it ran with, builds a generation of it and loads that.
reload :: Loaded host -> [String] -> IO ()
reload loaded@Loaded{path, directory} contents = do
    let source = unlines ("module RC where" : contents <> logging directory)
    writeFile path source
    rebuild loaded

-- | Builds a generation of the RC file as it is now, and loads it.
rebuild :: Loaded host -> IO ()
rebuild Loaded{configuration, repl, path, directory} = do
    generation <- readFile path >>= buildModule configuration directory >>= succeeded
    REPL.loadGeneration repl generation >>= succeeded

-- | Builds a generation of the RC module in a directory of its own below the directory's @generations@.
buildModule :: REPL.Configuration host -> FilePath -> String -> IO (Either REPLFailure.REPLFailure Generation.Generation)
buildModule configuration directory source = do
    Directory.createDirectoryIfMissing True (directory </> "generations")
    built <- Temp.createTempDirectory (directory </> "generations") "generation"
    Build.build configuration built (Text.pack source) Map.empty ["Data.Text"] "Data.Text.empty"

-- | The RC module's @setup@, run.
runSetup :: Loaded IO -> IO ()
runSetup Loaded{repl} = REPL.evaluate (REPL.introspection repl) [] 'Bridge.asAction "RC.setup" >>= succeeded >>= id

-- | The result, failing the test if it is a failure.
succeeded :: Either REPLFailure.REPLFailure a -> IO a
succeeded = either (HUnit.assertFailure . Text.unpack . REPLFailure.render) pure

-- | Runs the statement, which the interruption can cancel.
statementIn :: REPL -> STM.STM () -> Text.Text -> IO (Either REPLFailure.REPLFailure Statement.ExecResult)
statementIn repl interruption = REPL.execStatement repl (const (REPL.Runner id)) mempty interruption . Code.plain

-- | What the REPL's variable holds, which is code.
codeOf :: REPL -> Text.Text -> IO Code
codeOf repl name = REPL.evaluate (REPL.introspection repl) [] 'id (Code.plain name) >>= succeeded

-- | The code, run in the REPL it was made in, as the receiver runs it.
runCode :: REPL -> Code -> IO Statement.ExecResult
runCode repl code = REPL.execStatement repl (const (REPL.Runner id)) mempty uninterrupted code >>= succeeded

-- | An interruption that never comes.
uninterrupted :: STM.STM ()
uninterrupted = STM.retry

-- | Runs the statement.
exec :: REPL -> Text.Text -> IO Statement.ExecResult
exec repl statement = statementIn repl uninterrupted statement >>= succeeded

-- | The statement's shown result, as text.
showing :: REPL -> Text.Text -> IO (Maybe Text.Text)
showing repl statement = plainShown <$> exec repl statement

-- | What the statement showed, as text.
plainShown :: Statement.ExecResult -> Maybe Text.Text
plainShown result = Display.plain <$> result.shown

-- | Asserts that GHC rejects the statement.
rejected :: REPL -> Text.Text -> HUnit.Assertion
rejected repl statement =
    statementIn repl uninterrupted statement >>= \case
        Left (REPLFailure.GhcRejected _ _) -> pure ()
        Left other -> HUnit.assertFailure ("not rejected: " <> show other)
        Right result -> HUnit.assertFailure ("ran: " <> show result)

-- | The modules the REPL's scope imports.
importedModules :: REPL -> IO [String]
importedModules repl = REPL.onSession repl (GHC.getContext <&> \context -> [GHC.moduleNameString (GHC.unLoc (GHC.ideclName declaration)) | GHC.IIDecl declaration <- context]) >>= succeeded

-- | A flake in the directory, whose dev shell has @hello@ and sets @REPLUMB_GREETING@ to @hi@.
writeDevShellFlake :: FilePath -> IO ()
writeDevShellFlake flake = do
    Directory.createDirectory flake
    writeFile (flake </> "flake.nix") "{ inputs.nixpkgs.url = \"nixpkgs\"; outputs = { nixpkgs, ... }: let pkgs = nixpkgs.legacyPackages.x86_64-linux; in { devShells.x86_64-linux.default = pkgs.mkShell { packages = [ pkgs.hello ]; REPLUMB_GREETING = \"hi\"; }; }; }"

-- | What the statement fails with.
failing :: REPL.REPL IO -> Text.Text -> IO Text.Text
failing repl statement = statementIn repl uninterrupted statement >>= either (pure . REPLFailure.render) (HUnit.assertFailure . ("ran: " <>) . show)

-- | A name's documentation without colours.
plainDocOf :: REPL.REPL IO -> Name -> IO Text.Text
plainDocOf repl name = (REPL.introspection repl).docOf name >>= succeeded >>= fmap Display.plain . toDisplay

-- | Variables of the session, each bound to an empty 'MVar'.
bindGates :: REPL.REPL IO -> [Text.Text] -> IO [MVar.MVar ()]
bindGates repl names = do
    _ <- exec repl "import Control.Concurrent.MVar"
    Monad.forM names \name -> do
        gate <- MVar.newEmptyMVar
        REPL.bind repl (Name Nothing name) gate >>= succeeded
        pure gate

-- | A sink, and what it was given.
collecting :: IO (Session.Sink, IO [(REPL.Stream, ByteString.ByteString)])
collecting = do
    heard <- IORef.newIORef []
    pure (Session.Sink{write = \stream bytes -> IORef.modifyIORef' heard (<> [(stream, bytes)]), value = \display -> IORef.modifyIORef' heard (<> [(REPL.Value, Text.Encoding.encodeUtf8 (Session.valueText display))]), colours = False, identity = 0}, IORef.readIORef heard)
