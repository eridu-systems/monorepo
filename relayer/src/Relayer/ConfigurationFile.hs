-- | The file that @relayer serve@ is run with.
module Relayer.ConfigurationFile (
    ConfigurationFile (..),
) where

import Data.Aeson qualified as Aeson
import Data.Time (NominalDiffTime)
import GHC.Generics (Generic)
import Relayer.Account qualified as Account

-- | A JSON object with these keys, all of them required and no others. Times are in seconds. @claude@ and @agy@ are the executables of the accounts that name none; the rest is as in "Relayer.Configuration".
data ConfigurationFile = ConfigurationFile
    { host :: String
    , port :: Int
    , stateDirectory :: FilePath
    , keyFile :: FilePath
    , claude :: FilePath
    , agy :: FilePath
    , idleGrace :: NominalDiffTime
    , cacheLifetime :: NominalDiffTime
    , refreshes :: Int
    , toolTimeout :: NominalDiffTime
    , accounts :: [Account.Description]
    }
    deriving (Generic)

instance Aeson.FromJSON ConfigurationFile where
    parseJSON = Aeson.genericParseJSON Aeson.defaultOptions{Aeson.rejectUnknownFields = True}
