-- | The ChatGPT login that @codex login@ makes: the @auth.json@ of its @CODEX_HOME@, which 'access' keeps fresh. Each refresh replaces the refresh token, which works once, so no other program may use the same file.
--
-- Meant to be imported qualified, as @Login@.
module Relayer.ChatGPT.Login (
    openAI,
    Login,
    open,
    file,
    Access (..),
    access,
) where

import Control.Concurrent.MVar qualified as MVar
import Data.Aeson ((.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Time qualified as Time
import Data.Time.Clock.POSIX qualified as POSIX
import Network.HTTP.Client qualified as HTTP
import Relayer.OpenAI.API qualified as API
import Relayer.Session qualified as Session
import System.Directory qualified as Directory
import System.FilePath qualified as FilePath
import System.IO qualified as IO

-- | Who issues the logins.
openAI :: Text
openAI = "https://auth.openai.com"

-- | The login that a file holds, or will once someone has signed in.
data Login = Login {file :: FilePath, issuer :: Text, turn :: MVar.MVar ()}

-- | The login of the file, from the issuer.
open :: FilePath -> Text -> IO Login
open path issuer = Login path issuer <$> MVar.newMVar ()

-- | Where the login is kept.
file :: Login -> FilePath
file login = login.file

-- | What a request to the API shows.
data Access = Access {token :: Text, accountID :: Text}

data Tokens = Tokens {access :: Access, refreshToken :: Text, expires :: POSIX.POSIXTime}

-- | The access that the login gives, refreshed if it is about to expire.
access :: HTTP.Manager -> Login -> IO (Either Session.Failure Access)
access manager login = MVar.withMVar login.turn \() -> do
    there <- Directory.doesFileExist login.file
    kept <- if there then Aeson.decodeFileStrict login.file else pure Nothing
    now <- POSIX.getPOSIXTime
    case (,) <$> kept <*> (kept >>= tokensOf) of
        Nothing -> pure (Left (signedOut "the file has none"))
        Just (auth, tokens)
            | now + 300 < tokens.expires -> pure (Right tokens.access)
            | otherwise ->
                refresh manager login.issuer tokens.refreshToken >>= \case
                    Left Session.Rejected{status} | status `elem` [400, 401] -> pure (Left (signedOut "it has lapsed"))
                    Left why -> pure (Left why)
                    Right granted -> do
                        renewed <- (\time -> renewedWith granted time auth) <$> Time.getCurrentTime
                        save login.file renewed
                        pure (maybe (Left (Session.Broken "OpenAI's answer has no tokens")) (Right . (.access)) (tokensOf renewed))

signedOut :: Text -> Session.Failure
signedOut why = Session.Rejected{status = 401, kind = Session.kindOfStatus 401, message = "no ChatGPT login: " <> why <> "; run codex login"}

tokensOf :: Aeson.Object -> Maybe Tokens
tokensOf = Aeson.Types.parseMaybe \auth -> do
    tokens <- auth .: "tokens"
    token <- tokens .: "access_token"
    Tokens <$> (Access token <$> tokens .: "account_id") <*> tokens .: "refresh_token" <*> maybe (fail "not a JWT") pure (expiry token)

-- | When a JWT expires.
expiry :: Text -> Maybe POSIX.POSIXTime
expiry token = case Text.splitOn "." token of
    [_, claims, _] -> do
        json <- either (const Nothing) Just (Encoding.convertFromBase Encoding.Base64URLUnpadded (Text.Encoding.encodeUtf8 claims))
        Aeson.decodeStrict (json :: ByteString) >>= Aeson.Types.parseMaybe (.: "exp")
    _ -> Nothing

-- | Codex's file with the tokens that were granted in place of its own.
renewedWith :: Aeson.Object -> Time.UTCTime -> Aeson.Object -> Aeson.Object
renewedWith granted now auth = Aeson.KeyMap.fromList ["tokens" .= (Aeson.KeyMap.filterWithKey isToken granted <> earlier), "last_refresh" .= now] <> auth
  where
    earlier = case Aeson.KeyMap.lookup "tokens" auth of
        Just (Aeson.Object tokens) -> tokens
        _ -> mempty
    isToken name value = name `elem` ["id_token", "access_token", "refresh_token"] && value /= Aeson.Null

refresh :: HTTP.Manager -> Text -> Text -> IO (Either Session.Failure Aeson.Object)
refresh manager issuer refreshToken = do
    request <- HTTP.parseRequest (Text.unpack issuer <> "/oauth/token")
    API.send manager "OpenAI" (const (pure ())) request{HTTP.method = "POST", HTTP.requestHeaders = [("content-type", "application/json")], HTTP.requestBody = HTTP.RequestBodyLBS (Aeson.encode asked)} \response ->
        maybe (Left (Session.Broken "the answer has no tokens")) Right . Aeson.decodeStrict . ByteString.concat <$> HTTP.brConsume response.responseBody
  where
    -- the ID that Codex's login is issued to
    asked = Aeson.object ["client_id" .= ("app_EMoamEEZ73f0CkXaXp7hrann" :: Text), "grant_type" .= ("refresh_token" :: Text), "refresh_token" .= refreshToken]

save :: FilePath -> Aeson.Object -> IO ()
save path auth = do
    -- A temporary file is its owner's alone.
    (new, handle) <- IO.openBinaryTempFile (FilePath.takeDirectory path) (FilePath.takeFileName path)
    ByteString.Lazy.hPut handle (Aeson.encode auth)
    IO.hClose handle
    Directory.renameFile new path
