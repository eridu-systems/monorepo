-- | What the questions depend on, and nobody has to answer.
module Merkavah.Setup.Computer (Computer (..), lookAt) where

import Control.Monad (filterM)
import Data.Aeson (FromJSON, ToJSON)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Merkavah.Setup.Program (Directories (..))
import Merkavah.Setup.Provider (Accepted, Key (..), Local, Provider (..), companies)
import Merkavah.Setup.Provider qualified as Provider
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Posix.User (getEffectiveUserName)

data Computer = Computer
    { here :: Directories
    , person :: Text
    , hasAgents :: Bool
    , anthropic :: Text
    -- ^ Where Anthropic's API is.
    , keys :: [Text]
    -- ^ The variables of the environment that have one.
    , locals :: [Local]
    , accepted :: Map Text Accepted
    -- ^ By what the provider is called.
    , refused :: Map Text Text
    -- ^ Why the key of the environment didn't do.
    }
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

lookAt :: Directories -> IO Computer
lookAt here = do
    person <- Text.pack <$> getEffectiveUserName
    hasAgents <- doesFileExist (here.configuration </> "main.hs")
    -- what Anthropic's own programs read, for who has a proxy: without the version
    anthropic <- maybe "https://api.anthropic.com" (Text.dropWhileEnd (== '/') . Text.pack) <$> lookupEnv "ANTHROPIC_BASE_URL"
    keys <- filterM (fmap (maybe False (/= "")) . lookupEnv . Text.unpack) [key.variable | Provider{key = Just key} <- companies anthropic]
    locals <- if hasAgents then pure [] else Provider.locals
    pure Computer{here, person, hasAgents, anthropic, keys, locals, accepted = mempty, refused = mempty}
