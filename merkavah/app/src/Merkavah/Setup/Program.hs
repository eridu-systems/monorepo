-- | The one program that a user's agents are: `main.hs` in their configuration, which this compiles and runs, as xmonad does its own.
module Merkavah.Setup.Program (Directories (..), directories, compile, run) where

import Control.Monad (void, when)
import Data.Aeson (FromJSON, ToJSON)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import GHC.Generics (Generic)
import System.Directory (XdgDirectory (..), createDirectoryIfMissing, doesFileExist, getXdgDirectory, setCurrentDirectory)
import System.Environment (getEnv, lookupEnv, setEnv)
import System.Exit (ExitCode (..), die)
import System.FilePath (takeDirectory, (</>))
import System.IO (stderr)
import System.Posix.Process (executeFile)
import System.Process (proc, readCreateProcessWithExitCode)

-- | What there is of merkavah in the user's home.
data Directories = Directories
    { configuration :: FilePath
    -- ^ The agents: `main.hs`, their notes, and what else they keep there.
    , private :: FilePath
    -- ^ The keys, which are in no repository, and the agents' identity of facetious.
    , state :: FilePath
    -- ^ The ledger.
    , cache :: FilePath
    , program :: FilePath
    -- ^ Merkavah itself, in all its versions.
    }
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

directories :: IO Directories
directories = Directories <$> xdg XdgConfig <*> xdg XdgData <*> xdg XdgState <*> xdg XdgCache <*> (version <$> getEnv "MERKAVAH_PROGRAM")
  where
    xdg kind = getXdgDirectory kind "merkavah"
    -- it is in bin, of a version
    version = takeDirectory . takeDirectory . takeDirectory

-- | The program, or what GHC has against it.
compile :: Directories -> IO (Either Text FilePath)
compile Directories{configuration, cache} = do
    createDirectoryIfMissing True cache
    ghc <- getEnv "MERKAVAH_GHC"
    (exit, out, err) <- readCreateProcessWithExitCode (proc ghc ["-v1", "-i" <> configuration, "-outputdir", cache </> "objects", "-o", agents, configuration </> "main.hs"]) ""
    pure case exit of
        ExitSuccess -> Right agents
        -- one that is killed says nothing itself
        ExitFailure code -> Left (Text.strip (Text.pack (out <> err)) <> "\n\nGHC ended with exit code " <> Text.show code <> ".")
  where
    agents = cache </> "agents"

-- | Runs the agents, in their directory, or the one of a conversation (@$MERKAVAH_BRANCH@) where that is. If `main.hs` doesn't compile, what did last goes on.
run :: IO ()
run = do
    here <- directories
    let before = here.cache </> "agents"
    program <-
        compile here >>= \case
            Right program -> pure program
            Left why -> do
                Text.hPutStrLn stderr why
                there <- doesFileExist before
                if there then before <$ Text.hPutStrLn stderr "main.hs doesn't compile, so the agents run as they last did." else die "main.hs doesn't compile."
    conversation <- lookupEnv "MERKAVAH_BRANCH"
    when (isNothing conversation) do
        setCurrentDirectory here.configuration
        -- so that over facetious they are somebody else than the user
        setEnv "XDG_DATA_HOME" here.private
    void (executeFile program False [] Nothing)
