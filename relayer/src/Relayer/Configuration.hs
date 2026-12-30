-- | What a relayer is run with.
module Relayer.Configuration (
    Configuration (..),
    Backend (..),
) where

import Data.ByteString (ByteString)
import Data.IORef (IORef)
import Data.Text (Text)
import Data.Time (NominalDiffTime)
import Relayer.RateLimits (Windows)

-- | The CLI that answers the requests of a configuration's sessions.
data Backend = ClaudeCode | Antigravity
    deriving (Eq, Show)

-- | The server's settings: the prompt cache's lifetime, and how many times a session's cache is refreshed to keep it warm. The state directory holds the CLI's configuration (its login among it) and its working directory; @bridge@ is the socket that the CLI's tool shims call, which every account of a server shares. @rateLimits@ holds the subscription's usage windows as the CLI last reported them. @report@ takes what the server tells its operator, such as a CLI's retries of a request. An account of a server has a configuration of its own, made from the server's.
data Configuration = Configuration
    { stateDirectory :: FilePath
    , bridge :: FilePath
    , backend :: Backend
    , claude :: FilePath
    , agy :: FilePath
    , shimCommand :: [String]
    , apiKey :: ByteString
    , oauthTokenFile :: Maybe FilePath
    , idleGrace :: NominalDiffTime
    , cacheLifetime :: NominalDiffTime
    , refreshes :: Int
    , toolTimeout :: NominalDiffTime
    , rateLimits :: IORef Windows
    , report :: Text -> IO ()
    }
