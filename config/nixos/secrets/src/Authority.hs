-- | The authority that the agents' programs trust, and the certificates that it makes for sites.
module Authority (Authority, openAuthority, certificatePEM, credentialFor) where

import Crypto.Hash (Digest, SHA1, hash)
import Crypto.Hash.Algorithms (SHA256 (..))
import Crypto.Number.Generate (generateMax)
import Crypto.PubKey.RSA qualified as RSA
import Crypto.PubKey.RSA.PKCS15 qualified as PKCS15
import Data.ASN1.BinaryEncoding (DER (..))
import Data.ASN1.Encoding (encodeASN1')
import Data.ASN1.Types (getObjectID, toASN1)
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import Data.Hourglass (Duration (..), timeAdd)
import Data.Maybe (maybeToList)
import Data.PEM (PEM (..), pemWriteBS)
import Data.String (fromString)
import Data.X509
import Data.X509.File (readKeyFile, readSignedObject)
import Network.TLS (Credential)
import System.Directory (doesFileExist)
import System.Exit (die)
import Time.System (dateCurrent)

import PrivateFile (replaceFile)

data Authority = Authority
    { certificate :: SignedCertificate
    , key :: RSA.PrivateKey
    , siteKeys :: (RSA.PublicKey, RSA.PrivateKey)
    -- ^ for all sites, and made at each start
    }

-- | From the file that has its key and its certificate, which is made if there is none.
openAuthority :: FilePath -> IO Authority
openAuthority path = do
    exists <- doesFileExist path
    if exists then pure () else make
    keys <- readKeyFile path
    certificates <- readSignedObject path
    case (certificates, keys) of
        (certificate : _, PrivKeyRSA key : _) -> Authority certificate key <$> newKeys
        _ -> die "the file of the authority can't be read"
  where
    make = do
        (public, key) <- newKeys
        certificate <-
            signed
                key
                name
                name
                public
                (365 * 10)
                [ extensionEncode True (ExtBasicConstraints True Nothing)
                , extensionEncode True (ExtKeyUsage [KeyUsage_keyCertSign, KeyUsage_cRLSign])
                , extensionEncode False (ExtSubjectKeyId (convert (hash (encodeASN1' DER (toASN1 (PubKeyRSA public) [])) :: Digest SHA1)))
                ]
        replaceFile path (pemWriteBS (PEM "RSA PRIVATE KEY" [] (encodeASN1' DER (toASN1 (PrivKeyRSA key) []))) <> pem certificate)
    name = named "the secrets' proxy"

newKeys :: IO (RSA.PublicKey, RSA.PrivateKey)
newKeys = RSA.generate 256 65537

named :: String -> DistinguishedName
named name = DistinguishedName [(getObjectID DnCommonName, fromString name)]

pem :: SignedCertificate -> ByteString
pem = pemWriteBS . PEM "CERTIFICATE" [] . encodeSignedObject

certificatePEM :: Authority -> ByteString
certificatePEM authority = pem authority.certificate

-- | What the proxy shows as this site.
credentialFor :: Authority -> String -> IO Credential
credentialFor authority host = do
    certificate <-
        signed authority.key (certSubjectDN issuer) (named (take 64 host)) public 30 $
            [ extensionEncode True (ExtBasicConstraints False Nothing)
            , extensionEncode True (ExtKeyUsage [KeyUsage_digitalSignature, KeyUsage_keyEncipherment])
            , extensionEncode False (ExtExtendedKeyUsage [KeyUsagePurpose_ServerAuth])
            , extensionEncode False (ExtSubjectAltName [AltNameDNS host])
            ]
                <> [extensionEncode False (ExtAuthorityKeyId identifier) | ExtSubjectKeyId identifier <- maybeToList (extensionGet (certExtensions issuer))]
    pure (CertificateChain [certificate], PrivKeyRSA private)
  where
    issuer = getCertificate authority.certificate
    (public, private) = authority.siteKeys

-- | A certificate for so many days, and from a day ago, as clocks differ.
signed :: RSA.PrivateKey -> DistinguishedName -> DistinguishedName -> RSA.PublicKey -> Int -> [ExtensionRaw] -> IO SignedCertificate
signed key issuer subject public days extensions = do
    now <- dateCurrent
    serial <- (+ 1) <$> generateMax (2 ^ (127 :: Int))
    objectToSignedExactF
        (\bytes -> PKCS15.signSafer (Just SHA256) key bytes >>= either (fail . show) (\signature -> pure (signature, algorithm)))
        Certificate
            { certVersion = 2
            , certSerial = serial
            , certSignatureAlg = algorithm
            , certIssuerDN = issuer
            , certValidity = (now `timeAdd` mempty{durationHours = -24}, now `timeAdd` mempty{durationHours = fromIntegral (24 * days)})
            , certSubjectDN = subject
            , certPubKey = PubKeyRSA public
            , certExtensions = Extensions (Just extensions)
            }
  where
    algorithm = SignatureALG HashSHA256 PubKeyALG_RSA
