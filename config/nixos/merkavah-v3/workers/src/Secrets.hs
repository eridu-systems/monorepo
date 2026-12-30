-- | The secrets that an agent has fakes of, from the proxy that puts the real ones in their place (config/nixos/secrets).
module Secrets (secrets) where

import Data.Aeson (FromJSON, eitherDecode)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import GHC.Generics (Generic)
import Network.HTTP.Client (defaultManagerSettings, httpLbs, newManager, parseUrlThrow, responseBody)
import Replumb.Scope qualified as Scope

data Secret = Secret {name :: Text, sites, places :: [Text], fake :: Text}
    deriving (Generic, FromJSON)

-- | Prints your secrets: where each may go, and its fake, which becomes the real one there and nowhere else. Commands that you run from now on have the fakes in variables of these names.
secrets :: IO ()
secrets = do
    address <- Scope.variable "SECRETS" >>= maybe (ioError (userError "this agent has no secrets' proxy")) pure
    answer <- newManager defaultManagerSettings >>= \manager -> parseUrlThrow address >>= (`httpLbs` manager)
    known <- either (ioError . userError) pure (eitherDecode (responseBody answer))
    Scope.setVariables (Map.fromList [(Text.unpack secret.name, Text.unpack secret.fake) | secret <- known])
    mapM_ (Text.IO.putStrLn . shown) known
  where
    shown Secret{name, sites, places, fake} = name <> "=" <> fake <> " at " <> Text.intercalate ", " sites <> ", in " <> Text.intercalate ", " places
