-- | A login with ChatGPT, by which relayer may use its owner's plan: OpenAI's "Sign in with ChatGPT" for locally hosted apps (<https://developers.openai.com/siwc/token-sharing-open-source>). It is a file, readable by its owner alone, which 'signIn' writes and 'token' keeps fresh: an access token lives an hour, and each refresh replaces the refresh token too.
--
-- Meant to be imported qualified, as @Login@.
module Relayer.ChatGPT.Login (
    openAI,
    resource,
    signIn,
    Login,
    open,
    file,
    token,
) where

import Control.Concurrent.MVar qualified as MVar
import Control.Monad qualified as Monad
import Crypto.Hash qualified as Hash
import Crypto.Random qualified as Random
import Data.Aeson ((.:))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.Bifunctor qualified as Bifunctor
import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Time (UTCTime)
import Data.Time qualified as Time
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID.V4
import GHC.Generics (Generic)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as HTTP
import Relayer.OpenAI.API qualified as API
import Relayer.Session qualified as Session
import System.Directory qualified as Directory
import System.FilePath qualified as FilePath
import System.IO qualified as IO

-- | Who issues the logins.
openAI :: Text
openAI = "https://auth.openai.com"

-- | The API that a login is for.
resource :: Text
resource = "https://api.openai.com/v1"

-- | What the file holds. OpenAI issues the client's ID at the first sign-in, for this account; the host's ID is this installation's own.
data Kept = Kept {issuer :: Text, clientID :: Text, hostID :: Text, accessToken :: Text, refreshToken :: Text, expires :: UTCTime}
    deriving (Generic)

instance Aeson.FromJSON Kept
instance Aeson.ToJSON Kept

-- | The login that a file holds, or will once someone has signed in.
data Login = Login {file :: FilePath, turn :: MVar.MVar ()}

-- | The login of the file.
open :: FilePath -> IO Login
open path = Login path <$> MVar.newMVar ()

-- | Where the login is kept.
file :: Login -> FilePath
file login = login.file

read' :: FilePath -> IO (Maybe Kept)
read' path =
    Directory.doesFileExist path >>= \case
        True -> Aeson.decodeFileStrict path
        False -> pure Nothing

save :: FilePath -> Kept -> IO ()
save path kept = do
    -- A temporary file is its owner's alone.
    (new, handle) <- IO.openBinaryTempFile (FilePath.takeDirectory path) (FilePath.takeFileName path)
    ByteString.Lazy.hPut handle (Aeson.encode kept)
    IO.hClose handle
    Directory.renameFile new path

-- | A token to call the API with, refreshed if it is about to expire. One request refreshes at a time, as a refresh token works once.
token :: HTTP.Manager -> Login -> IO (Either Session.Failure Text)
token manager login = MVar.withMVar login.turn \() ->
    read' login.file >>= \case
        Nothing -> pure (Left (signedOut "nobody has signed in"))
        Just kept -> do
            now <- Time.getCurrentTime
            if Time.addUTCTime 300 now < kept.expires
                then pure (Right kept.accessToken)
                else
                    tokens manager kept.issuer kept.clientID [("grant_type", "refresh_token"), ("refresh_token", kept.refreshToken)] >>= \case
                        Left Session.Rejected{status} | status `elem` [400, 401] -> pure (Left (signedOut "it has lapsed"))
                        Left why -> pure (Left why)
                        Right granted -> Right granted.accessToken <$ save login.file (renewed now granted kept)

signedOut :: Text -> Session.Failure
signedOut why = Session.Rejected{status = 401, kind = Session.kindOfStatus 401, message = "no ChatGPT login: " <> why <> "; run relayer sign-in"}

data Granted = Granted {scopes :: [Text], accessToken :: Text, refreshToken :: Text, lifetime :: Integer}

renewed :: UTCTime -> Granted -> Kept -> Kept
renewed now Granted{accessToken, refreshToken, lifetime} kept = kept{accessToken, refreshToken, expires = Time.addUTCTime (fromInteger lifetime) now}

tokens :: HTTP.Manager -> Text -> Text -> [(ByteString, Text)] -> IO (Either Session.Failure Granted)
tokens manager issuer clientID grant = do
    request <- HTTP.parseRequest (Text.unpack issuer <> "/api/accounts/oauth/token")
    let form = Bifunctor.second Text.Encoding.encodeUtf8 <$> (("client_id", clientID) : ("resource", resource) : grant)
    API.send manager "OpenAI" (HTTP.urlEncodedBody form request) \response -> do
        body <- ByteString.concat <$> HTTP.brConsume response.responseBody
        pure (maybe (Left (Session.Broken "the answer has no tokens")) Right (Aeson.decodeStrict body >>= Aeson.Types.parseMaybe granted))
  where
    granted = Aeson.withObject "tokens" \answer -> Granted <$> (Text.words <$> answer .: "scope") <*> answer .: "access_token" <*> answer .: "refresh_token" <*> answer .: "expires_in"

-- | Signs in and writes the login to the file, or says why not. The function shows the user the address to open in a browser, and gives back the address that the browser ends on: a page of this machine's that doesn't exist, whose address has what OpenAI answered. An earlier login of the file is renewed as the same client.
signIn :: HTTP.Manager -> Text -> FilePath -> (Text -> IO Text) -> IO (Either Text ())
signIn manager issuer path visit = do
    earlier <- read' path
    hostID <- maybe (("urn:uuid:" <>) . UUID.toText <$> UUID.V4.nextRandom) (pure . (.hostID)) earlier
    state <- secret
    nonce <- secret
    verifier <- secret
    let client = maybe [("client_id", "dynamic_agent_client"), ("agent_name_hint", "Relayer")] (\kept -> [("client_id", kept.clientID)]) earlier
        query =
            client
                <> [ ("ext_agent_host_id", hostID)
                   , ("response_type", "code")
                   , ("redirect_uri", callback)
                   , ("scope", "openid profile email offline_access resource.invoke " <> planScope)
                   , ("resource", resource)
                   , ("state", state)
                   , ("nonce", nonce)
                   , ("code_challenge_method", "S256")
                   , ("code_challenge", encoded (Hash.hash (Text.Encoding.encodeUtf8 verifier) :: Hash.Digest Hash.SHA256))
                   ]
    landed <- visit (issuer <> "/api/accounts/authorize" <> Text.Encoding.decodeUtf8 (HTTP.renderSimpleQuery True (Bifunctor.second Text.Encoding.encodeUtf8 <$> query)))
    let answer = HTTP.parseSimpleQuery (ByteString.Char8.dropWhile (/= '?') (Text.Encoding.encodeUtf8 (Text.strip landed)))
        field name = Text.Encoding.decodeUtf8Lenient <$> lookup name answer
        returned = do
            Monad.unless (field "state" == Just state) (Left "that isn't the address this sign-in ends on")
            mapM_ (Left . ("OpenAI said " <>)) (field "error")
            code <- maybe (Left "the address has no code") Right (field "code")
            clientID <- maybe (Left "OpenAI issued no client ID") Right (maybe (field "client_id") (Just . (.clientID)) earlier)
            pure (code, clientID)
    case returned of
        Left why -> pure (Left why)
        Right (code, clientID) ->
            tokens manager issuer clientID [("grant_type", "authorization_code"), ("code", code), ("code_verifier", verifier), ("redirect_uri", callback)] >>= \case
                Left (Session.Broken why) -> pure (Left why)
                Left Session.Rejected{message} -> pure (Left message)
                Right granted
                    | planScope `notElem` granted.scopes -> pure (Left "the use of the plan wasn't allowed")
                    | otherwise -> do
                        now <- Time.getCurrentTime
                        Right () <$ save path (renewed now granted Kept{issuer, clientID, hostID, accessToken = "", refreshToken = "", expires = now})
  where
    callback = "http://127.0.0.1:1455/auth/callback"
    planScope = "chatgpt.tokens.use.direct"
    secret = encoded <$> (Random.getRandomBytes 32 :: IO ByteString)
    encoded bytes = Text.Encoding.decodeUtf8 (Encoding.convertToBase Encoding.Base64URLUnpadded bytes)
