-- | The secrets by name, their file, and what the operator asks of them.
module Store (Store, openStore, secrets, Command (..), New (..), Known (..), answer) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Control.Exception (IOException, try)
import Data.Aeson (FromJSON, ToJSON, decodeStrict, encode)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Char (isAlpha, isAlphaNum, isAscii)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import System.Directory (doesFileExist)
import System.Exit (die)
import System.Posix.User (getUserEntryForName)

import PrivateFile (replaceFile)
import Secret

data Store = Store {path :: FilePath, current :: MVar (Map Text Secret)}

openStore :: FilePath -> IO Store
openStore path = do
    exists <- doesFileExist path
    -- the parser's own words would have pieces of the file in them
    known <- if exists then maybe (die "the file of the secrets can't be read") pure . decodeStrict =<< ByteString.readFile path else pure Map.empty
    Store path <$> newMVar known

secrets :: Store -> IO (Map Text Secret)
secrets store = readMVar store.current

data New = New {name, value :: Text, sites :: [Text], places :: [Place], users :: [Text]}
    deriving (Generic, FromJSON, ToJSON)

data Command = Add New | Remove Text | List
    deriving (Generic, FromJSON, ToJSON)

-- | What may be known of a secret.
data Known = Known {name :: Text, sites :: [Text], places :: [Place], users :: [Text]}
    deriving (Generic, FromJSON, ToJSON)

-- | Does what the operator asks, and gives what may be known of the secrets: never a value.
answer :: Store -> Command -> IO (Either Refusal [Known])
answer store command = modifyMVar store.current \old -> case command of
    List -> pure (old, Right (listed old))
    Remove name
        | Map.member name old -> keep (Map.delete name old)
        | otherwise -> pure (old, Left NoSecret)
    Add new
        | not (isVariable new.name) -> pure (old, Left NotAVariable)
        | otherwise -> do
            users <- traverse (try @IOException . getUserEntryForName . Text.unpack) new.users
            case sequence users of
                Left _ -> pure (old, Left NoUser)
                Right _ -> newSecret new.value new.sites new.places new.users >>= either (\refusal -> pure (old, Left refusal)) (\secret -> keep (Map.insert new.name secret old))
  where
    keep new = do
        replaceFile store.path (Lazy.toStrict (encode new))
        pure (new, Right (listed new))
    listed known = [Known name secret.sites secret.places (Map.keys secret.fakes) | (name, secret) <- Map.toList known]

isVariable :: Text -> Bool
isVariable name = Text.all (\c -> isAscii c && (isAlphaNum c || c == '_')) name && Text.any (\c -> isAlpha c || c == '_') (Text.take 1 name)
