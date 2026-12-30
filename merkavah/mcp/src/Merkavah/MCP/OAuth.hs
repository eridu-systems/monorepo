-- | Logins by OAuth, whose link a person opens elsewhere and whose end they paste back: no browser comes back to this machine.
module Merkavah.MCP.OAuth (Login (..), Tokens (..), Pending (..), begin, finish, refresh, current) where

import Control.Exception (try)
import Control.Monad (guard, unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Crypto.Hash (Digest, SHA256, hash)
import Crypto.Random (getRandomBytes)
import Data.Aeson (FromJSON, Object, ToJSON, Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteArray (convert)
import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, decodeUtf8Lenient, encodeUtf8)
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import GHC.Generics (Generic)
import Merkavah.MCP.Wire (wholeOf)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as HTTP
import Network.URI (URI (..), URIAuth (..), parseURI)

-- | What is kept of a login: who the agent is at the authorization server that it was made with, and then a link that waits for a person, tokens, or both.
data Login = Login
    { issuer, clientID, tokenEndpoint, resource :: Text
    , secret :: Maybe Text
    , namesIssuer :: Bool
    -- ^ Whether the server promises to say who it is when a login ends.
    , pending :: Maybe Pending
    , tokens :: Maybe Tokens
    }
    deriving (Generic, ToJSON, FromJSON)

data Pending = Pending {link, state, verifier :: Text}
    deriving (Generic, ToJSON, FromJSON)

data Tokens = Tokens {access :: Text, renewal :: Maybe Text, expires :: Maybe UTCTime}
    deriving (Generic, ToJSON, FromJSON)

-- | The token to show, unless it ends within the minute.
current :: UTCTime -> Login -> Maybe Text
current now login = do
    tokens <- login.tokens
    guard (maybe True (> addUTCTime 60 now) tokens.expires)
    Just tokens.access

-- | Where the browser is sent at the end. Nothing listens there: what counts is the address.
redirect :: Text
redirect = "http://127.0.0.1:8976/callback"

-- | Prepares a login at the server of this address, given the challenge that it refused a request with.
begin :: HTTP.Manager -> Text -> Text -> IO (Either Text Login)
begin manager address challenge = runExceptT do
    let origin = originOf address
        path = Text.dropWhileEnd (== '/') (Text.drop (Text.length origin) (Text.takeWhile (`notElem` ("?#" :: String)) address))
    protected <- ExceptT (firstOf ([found | Just found <- [parameter "resource_metadata" challenge]] <> [origin <> "/.well-known/oauth-protected-resource" <> path, origin <> "/.well-known/oauth-protected-resource"]))
    let resource = fromMaybe address (string "resource" protected)
    ExceptT (pure (unless (originOf resource == origin) (Left "its metadata is of another site")))
    issuer <- ExceptT (pure (maybe (Left "it names no authorization server") Right (firstString "authorization_servers" protected)))
    let (site, tenant) = Text.splitAt (Text.length (originOf issuer)) (Text.dropWhileEnd (== '/') issuer)
    server <- ExceptT (firstOf ([site <> "/.well-known/oauth-authorization-server" <> tenant, site <> "/.well-known/openid-configuration" <> tenant] <> [issuer <> "/.well-known/openid-configuration" | tenant /= ""]))
    ExceptT (pure (unless (string "issuer" server == Just issuer) (Left "its authorization server says that it is another")))
    ExceptT (pure (unless ("S256" `elem` strings "code_challenge_methods_supported" server) (Left "its authorization server doesn't support PKCE")))
    let needed key = pure (maybe (Left ("its authorization server has no " <> Text.replace "_" " " (Text.pack (show key)))) Right (string key server >>= \url -> url <$ guard (isSafe url)))
    authorization <- ExceptT (needed "authorization_endpoint")
    tokenEndpoint <- ExceptT (needed "token_endpoint")
    registration <- ExceptT (needed "registration_endpoint")
    client <- ExceptT (send registration (HTTP.RequestBodyLBS (Aeson.encode (object ["client_name" .= ("Merkavah" :: Text), "redirect_uris" .= [redirect], "application_type" .= ("native" :: Text), "grant_types" .= ["authorization_code" :: Text, "refresh_token"], "response_types" .= ["code" :: Text], "token_endpoint_auth_method" .= ("none" :: Text)]))) "application/json" [])
    clientID <- ExceptT (pure (maybe (Left "its authorization server gave no client id") Right (string "client_id" client)))
    verifier <- lift randomText
    state <- lift randomText
    let scope = case parameter "scope" challenge of
            Just found -> found
            Nothing -> Text.unwords (strings "scopes_supported" protected)
        query =
            [("response_type", "code"), ("client_id", clientID), ("redirect_uri", redirect), ("state", state), ("code_challenge", encoded (digest verifier)), ("code_challenge_method", "S256"), ("resource", resource)]
                <> [("scope", scope) | scope /= ""]
        link = authorization <> (if "?" `Text.isInfixOf` authorization then "&" else "?") <> decodeUtf8Lenient (HTTP.renderSimpleQuery False [(name, encodeUtf8 value) | (name, value) <- query])
    ExceptT (pure (unless (Text.length link <= 8_000) (Left "its link is too long")))
    pure Login{issuer, clientID, tokenEndpoint, resource, secret = string "client_secret" client, namesIssuer = KeyMap.lookup "authorization_response_iss_parameter_supported" server == Just (Bool True), pending = Just Pending{link, state, verifier}, tokens = Nothing}
  where
    firstOf = \case
        [] -> pure (Left "it says nowhere how one logs in")
        url : others -> get url >>= either (const (firstOf others)) (pure . Right)
    get url
        | isSafe url = asked manager url id
        | otherwise = pure (Left "")
    send url body kind headers = asked manager url \request -> request{HTTP.method = "POST", HTTP.requestBody = body, HTTP.requestHeaders = ("Content-Type", kind) : headers}
    -- a server on this machine may have its authorization there too
    isSafe url = "https://" `Text.isPrefixOf` url || (isLocal address && isLocal url)
    isLocal url = maybe False ((`elem` ["127.0.0.1", "localhost"]) . (.uriRegName)) (parseURI (Text.unpack url) >>= (.uriAuthority))

-- | Ends a login, given the address that the browser was sent to.
finish :: HTTP.Manager -> Text -> Login -> IO (Either Text Login)
finish manager address login = runExceptT do
    pending <- ExceptT (pure (maybe (Left "no login is waiting") Right login.pending))
    let query = maybe [] (HTTP.parseSimpleQuery . encodeUtf8 . Text.pack . (.uriQuery)) (parseURI (Text.unpack (Text.strip address)))
        given name = decodeUtf8Lenient <$> lookup name query
    ExceptT (pure (unless (given "state" == Just pending.state) (Left "that isn't the address that this login ended at")))
    ExceptT (pure (unless (maybe (not login.namesIssuer) (== login.issuer) (given "iss")) (Left "another authorization server answered")))
    code <- ExceptT (pure (maybe (Left ("the login was refused" <> maybe "" (": " <>) (given "error"))) Right (given "code")))
    tokens <- ExceptT (exchange manager login [("grant_type", "authorization_code"), ("code", code), ("redirect_uri", redirect), ("code_verifier", pending.verifier)])
    pure login{tokens = Just tokens, pending = Nothing}

-- | New tokens for old ones.
refresh :: HTTP.Manager -> Login -> IO (Either Text Login)
refresh manager login = case login.tokens >>= (.renewal) of
    Nothing -> pure (Left "there is nothing to renew the login with")
    Just renewal -> fmap (\tokens -> login{tokens = Just tokens{renewal = maybe (Just renewal) Just tokens.renewal}}) <$> exchange manager login [("grant_type", "refresh_token"), ("refresh_token", renewal)]

exchange :: HTTP.Manager -> Login -> [(ByteString, Text)] -> IO (Either Text Tokens)
exchange manager login fields = do
    now <- getCurrentTime
    answer <- asked manager login.tokenEndpoint (HTTP.urlEncodedBody ([(name, encodeUtf8 value) | (name, value) <- fields <> [("client_id", login.clientID), ("resource", login.resource)] <> [("client_secret", found) | Just found <- [login.secret]]]))
    pure do
        found <- answer
        access <- maybe (Left "it gave no token") Right (string "access_token" found)
        Right Tokens{access, renewal = string "refresh_token" found, expires = (`addUTCTime` now) . realToFrac <$> number (KeyMap.lookup "expires_in" found)}
  where
    number = \case
        Just (Number seconds) -> Just (realToFrac (max 0 (min 1e9 seconds)) :: Double)
        _ -> Nothing

asked :: HTTP.Manager -> Text -> (HTTP.Request -> HTTP.Request) -> IO (Either Text Object)
asked manager url change = case HTTP.parseRequest (Text.unpack url) of
    Nothing -> pure (Left (url <> " is no URL"))
    Just request ->
        try (HTTP.withResponse (change request{HTTP.redirectCount = 0, HTTP.requestHeaders = [("Accept", "application/json")]}) manager \response -> (HTTP.statusCode (HTTP.responseStatus response),) <$> wholeOf 1_000_000 (HTTP.responseBody response)) <&&> \(code, body) -> case body >>= Aeson.decodeStrict of
            Just fields | code >= 200 && code < 300 -> Right fields
            found -> Left (Text.unwords ([originOf url, "answered HTTP", Text.show code] <> [why | Just fields <- [found], Just why <- [string "error_description" fields, string "error" fields]]))
  where
    outcome <&&> read' = outcome >>= either (\(_ :: HTTP.HttpException) -> pure (Left (originOf url <> " can't be reached"))) (pure . read')

originOf :: Text -> Text
originOf url = case parseURI (Text.unpack url) of
    Just URI{uriScheme, uriAuthority = Just authority} -> Text.toLower (Text.pack (uriScheme <> "//" <> authority.uriRegName <> authority.uriPort))
    _ -> ""

string :: Key -> Object -> Maybe Text
string key fields = case KeyMap.lookup key fields of
    Just (String text) -> Just text
    _ -> Nothing

strings :: Key -> Object -> [Text]
strings key fields = case KeyMap.lookup key fields of
    Just (Array values) -> [text | String text <- toList values]
    _ -> []

firstString :: Key -> Object -> Maybe Text
firstString key fields = case strings key fields of
    found : _ -> Just found
    [] -> Nothing

-- | A parameter of a challenge: @Bearer resource_metadata="https://…", scope="read"@.
parameter :: Text -> Text -> Maybe Text
parameter name challenge = case Text.breakOn (name <> "=") challenge of
    (_, "") -> Nothing
    (_, found) -> Just case Text.drop (Text.length name + 1) found of
        value | Just inside <- Text.stripPrefix "\"" value -> Text.takeWhile (/= '"') inside
        value -> Text.takeWhile (`notElem` (", " :: String)) value

randomText :: IO Text
randomText = encoded <$> getRandomBytes 32

encoded :: ByteString -> Text
encoded = decodeUtf8 . Encoding.convertToBase Encoding.Base64URLUnpadded

digest :: Text -> ByteString
digest text = convert (hash (encodeUtf8 text) :: Digest SHA256)
