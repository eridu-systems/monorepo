-- | Identities, and the key files that hold them.
module Facetious.Internal.Identity (
    Identity,
    identityOf,
    identityToText,
    identityFromText,
    identity,
    userDirectory,
    loadKeyPair,
) where

import Codec.Serialise (Serialise (..))
import Control.Exception (bracket, tryJust)
import Control.Monad (guard, unless, when)
import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (FromJSON (..), ToJSON (..), withText)
import Data.Bits ((.&.))
import Data.ByteArray (ByteArrayAccess, ScrubbedBytes)
import Data.ByteArray qualified as ByteArray
import Data.ByteArray.Encoding (Base (Base32), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Facetious.Internal.XWing (KeyPair (..), PublicKey (..))
import Facetious.Internal.XWing qualified as XWing
import Foreign.C (CInt (..), CString, CUInt (..), throwErrnoPathIfMinus1_)
import System.Directory qualified as Directory
import System.FilePath (takeDirectory)
import System.IO (hClose, openBinaryTempFile)
import System.IO.Error (isAlreadyExistsError)
import System.Posix.Files qualified as Files
import System.Posix.IO qualified as Posix
import System.Posix.Internals (withFilePath)
import System.Posix.Unistd (fileSynchronise)

-- | Who one end of a connection is: the SHA-256 of its public key. Written as 52 characters of lowercase base32.
newtype Identity = Identity ByteString
    deriving newtype (Eq, Ord)

instance ToJSON Identity where
    toJSON = toJSON . identityToText

instance FromJSON Identity where
    parseJSON = withText "Identity" (either fail pure . parsed)

instance Serialise Identity where
    encode = encode . identityToText
    decode = decode >>= either fail pure . parsed

parsed :: Text -> Either String Identity
parsed text = maybe (Left (show text <> " is not an identity")) Right (identityFromText text)

instance Show Identity where
    show = Text.unpack . identityToText

instance IsString Identity where
    fromString = either error id . parsed . Text.pack

identityOf :: PublicKey -> Identity
identityOf public = Identity (ByteArray.convert (hash public.encoded :: Digest SHA256))

identity :: KeyPair -> Identity
identity keys = identityOf keys.public

identityToText :: Identity -> Text
identityToText (Identity digest) = toBase32 digest

identityFromText :: Text -> Maybe Identity
identityFromText text = Identity . ByteArray.convert <$> fromBase32 text

toBase32 :: (ByteArrayAccess bytes) => bytes -> Text
toBase32 = Text.toLower . Text.dropWhileEnd (== '=') . Text.decodeLatin1 . convertToBase Base32

-- | The 32 bytes that 'toBase32' writes as this text, and no other spelling of them.
fromBase32 :: Text -> Maybe ScrubbedBytes
fromBase32 text = do
    bytes <- either (const Nothing) Just (convertFromBase Base32 (Text.encodeUtf8 (Text.toUpper text <> "====")))
    guard (ByteArray.length bytes == 32 && toBase32 bytes == text)
    pure bytes

-- | Where a user's @identity@, @known@ and @petnames@ are: @$XDG_DATA_HOME/facetious@.
userDirectory :: IO FilePath
userDirectory = Directory.getXdgDirectory Directory.XdgData "facetious"

-- | The key pair in the file, which is made if it isn't there. Throws an 'IOError' if others can read the file, or it holds no key.
loadKeyPair :: FilePath -> IO KeyPair
loadKeyPair path = do
    exists <- Directory.doesPathExist path
    unless exists (makeKeyFile path)
    status <- Files.getFileStatus path
    when (Files.fileMode status .&. 0o077 /= 0) (unusable "others can read it; chmod 600 it, or delete it for a new identity")
    contents <- ByteString.readFile path
    maybe (unusable "it holds no key") (pure . XWing.fromSeed) (either (const Nothing) Just (Text.decodeUtf8' contents) >>= Text.stripPrefix secretPrefix . Text.strip >>= fromBase32)
  where
    unusable :: String -> IO result
    unusable reason = ioError (userError (path <> ": " <> reason))

-- | Renamed into place whole, so that of several processes that find no key all use the one that came first.
makeKeyFile :: FilePath -> IO ()
makeKeyFile path = do
    Directory.createDirectoryIfMissing True directory
    keys <- XWing.newKeys
    bracket (openBinaryTempFile directory "identity.new") (Directory.removePathForcibly . fst) \(temporary, handle) -> do
        ByteString.hPut handle (Text.encodeUtf8 (secretPrefix <> toBase32 keys.seed <> "\n"))
        hClose handle
        bracket (Posix.openFd temporary Posix.ReadOnly Posix.defaultFileFlags) Posix.closeFd fileSynchronise
        either id id <$> tryJust (guard . isAlreadyExistsError) (renameNew temporary path)
  where
    directory = takeDirectory path

-- | Fails if there is a file of that name. Android's apps may make no links.
renameNew :: FilePath -> FilePath -> IO ()
renameNew from to = withFilePath from \old -> withFilePath to \new -> throwErrnoPathIfMinus1_ "renameNew" to (renameat2 atWorkingDirectory old atWorkingDirectory new noReplace)
  where
    -- AT_FDCWD and RENAME_NOREPLACE
    atWorkingDirectory = -100
    noReplace = 1

foreign import ccall "renameat2" renameat2 :: CInt -> CString -> CInt -> CString -> CUInt -> IO CInt

-- | Tells a key from an identity, which is as long.
secretPrefix :: Text
secretPrefix = "facetious-secret-"
