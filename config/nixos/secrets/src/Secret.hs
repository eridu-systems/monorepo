-- | What a secret is, and where its real value may stand in a request.
module Secret (Secret (..), Place (..), placeText, readPlace, Refusal (..), explain, newSecret, Pair (..), pairFor, headerPlaces, bodyPlaces, inHeader, inBody) where

import Crypto.Number.Generate (generateMax)
import Crypto.Random (MonadRandom)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (Object, String), decodeStrict, encode, withText)
import Data.Aeson.Key (Key)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as Lazy
import Data.CaseInsensitive qualified as CI
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import GHC.Generics (Generic)
import Network.HTTP.Types (HeaderName, urlDecode, urlEncode)

import Disguise (Pair (..), replace)

-- | It has no Show, so that none is ever printed.
data Secret = Secret
    { value :: Text
    , sites :: [Text]
    , places :: [Place]
    , fakes :: Map Text Text
    -- ^ by user
    }
    deriving (Generic, FromJSON, ToJSON)

-- | A header, or a field of the body that is sent to the path. In JSON, dots lead to a field of a field.
data Place = Header HeaderName | Form ByteString ByteString | JSON ByteString [Key]
    deriving (Eq)

-- | As the operator writes it.
placeText :: Place -> Text
placeText = \case
    Header name -> "header " <> decodeUtf8Lenient (CI.original name)
    Form path field -> Text.unwords ["form", decodeUtf8Lenient path, decodeUtf8Lenient field]
    JSON path field -> Text.unwords ["json", decodeUtf8Lenient path, Text.intercalate "." (Key.toText <$> field)]

readPlace :: Text -> Maybe Place
readPlace text = case Text.words text of
    ["header", name] -> Just (Header (CI.mk (encodeUtf8 name)))
    ["form", path, field] | isPath path -> Just (Form (encodeUtf8 path) (encodeUtf8 field))
    ["json", path, field] | isPath path -> Just (JSON (encodeUtf8 path) (Key.fromText <$> Text.splitOn "." field))
    _ -> Nothing
  where
    isPath path = "/" `Text.isPrefixOf` path && not ("?" `Text.isInfixOf` path)

instance ToJSON Place where
    toJSON = toJSON . placeText

instance FromJSON Place where
    parseJSON = withText "place" (maybe (fail "a place") pure . readPlace)

-- | Why something isn't done.
data Refusal = Unreadable | Guessable | Unprintable | Nowhere | NotAHost | NotAVariable | NoUser | NoSecret

explain :: Refusal -> Text
explain = \case
    Unreadable -> "it can't be read"
    Guessable -> "a value has at least 12 characters, 8 of them letters and digits: a shorter one can be guessed through the proxy"
    Unprintable -> "a value is printable ASCII without spaces"
    Nowhere -> "a secret has a site, a place and a user"
    NotAHost -> "a site is an exact host name, in small letters"
    NotAVariable -> "a name is one of an environment variable"
    NoUser -> "there is no such user"
    NoSecret -> "there is no such secret"

-- | An answer changes when a guess in it is right, so what can be guessed can be found out.
newSecret :: (MonadRandom m) => Text -> [Text] -> [Place] -> [Text] -> m (Either Refusal Secret)
newSecret value sites places users
    | Text.length value < 12 || Text.length (Text.filter isAlphanumeric (snd (known value))) < 8 = pure (Left Guessable)
    | Text.any (\c -> c < '!' || c > '~') value = pure (Left Unprintable)
    | null sites || null places || null users = pure (Left Nowhere)
    | not (all isHost sites) = pure (Left NotAHost)
    | otherwise = Right . Secret value sites places . Map.fromList <$> traverse (\user -> (user,) <$> fakeOf value) users

isAlphanumeric :: Char -> Bool
isAlphanumeric c = isAsciiLower c || isAsciiUpper c || isDigit c

isHost :: Text -> Bool
isHost host = length labels > 1 && all isLabel labels && Text.any isAsciiLower (Text.take 1 (last labels))
  where
    labels = Text.splitOn "." host
    isLabel label =
        not (Text.null label)
            && Text.all (\c -> isAsciiLower c || isDigit c || c == '-') label
            && not ("-" `Text.isPrefixOf` label || "-" `Text.isSuffixOf` label)

-- | The prefix by which programs know the kind of a value, and the rest.
known :: Text -> (Text, Text)
known value = Text.splitAt (maybe 0 Text.length (find (`Text.isPrefixOf` value) prefixes)) value
  where
    prefixes = ["gho_", "ghp_", "ghs_", "ghu_", "ghr_", "github_pat_", "glpat-", "sk-ant-", "sk-", "xoxb-", "xoxp-", "npm_", "hf_"]

-- | Random, with each letter a letter and each digit a digit, so that it is as long as the value in every encoding of "Disguise".
fakeOf :: (MonadRandom m) => Text -> m Text
fakeOf value = do
    fake <- (prefix <>) . Text.pack <$> traverse like (Text.unpack rest)
    if fake == value then fakeOf value else pure fake
  where
    (prefix, rest) = known value
    like c
        | isAsciiLower c = among 'a' 26
        | isAsciiUpper c = among 'A' 26
        | isDigit c = among '0' 10
        | otherwise = pure c
    among first count = toEnum . (fromEnum first +) . fromInteger <$> generateMax count

pairFor :: Text -> Secret -> Maybe Pair
pairFor user secret = Pair (encodeUtf8 secret.value) . encodeUtf8 <$> Map.lookup user secret.fakes

headerPlaces :: Secret -> [HeaderName]
headerPlaces secret = [name | Header name <- secret.places]

-- | The places in a body of this content type that is sent to this path and query.
bodyPlaces :: ByteString -> ByteString -> Secret -> [Place]
bodyPlaces target contentType secret = filter here secret.places
  where
    here = \case
        Header _ -> False
        Form path _ -> path == target && essence == "application/x-www-form-urlencoded"
        JSON path _ -> path == target && essence == "application/json"
    essence = CI.mk (Char8.strip (Char8.takeWhile (/= ';') contentType))

-- | The header's value with the real one for the fake, also within Basic's base64.
inHeader :: Pair -> ByteString -> ByteString
inHeader Pair{real, fake} text = case Char8.break (== ' ') text of
    (scheme, credentials) | CI.mk scheme == "basic" -> case Base64.decode (Char8.strip credentials) of
        Right plain | fake `ByteString.isInfixOf` plain -> scheme <> " " <> Base64.encode (replace fake real plain)
        _ -> text
    _ -> replace fake real text

-- | The body with the real value where the place's field is the fake and nothing else.
inBody :: Place -> Pair -> ByteString -> ByteString
inBody place Pair{real, fake} body = case place of
    Header _ -> body
    Form _ field -> Char8.intercalate "&" (inPair <$> Char8.split '&' body)
      where
        inPair pair = case Char8.break (== '=') pair of
            (name, given) | urlDecode True name == field && urlDecode True (ByteString.drop 1 given) == fake -> name <> "=" <> urlEncode True real
            _ -> pair
    JSON _ field -> fromMaybe body (Lazy.toStrict . encode <$> (inValue field =<< decodeStrict body))
  where
    inValue [] (String text) | encodeUtf8 text == fake = Just (String (decodeUtf8Lenient real))
    inValue (name : inner) (Object fields) = do
        new <- inValue inner =<< KeyMap.lookup name fields
        Just (Object (KeyMap.insert name new fields))
    inValue _ _ = Nothing
