-- | X-Wing (draft-connolly-cfrg-xwing-kem): X25519 and ML-KEM-768 as one KEM, which holds while either of them does.
module Facetious.Internal.XWing (
    KeyPair (..),
    PublicKey (..),
    newKeys,
    fromSeed,
    decodePublicKey,
    encapsulate,
    encapsulateWith,
    decapsulate,
    publicKeySize,
    ciphertextSize,
) where

import Codec.Serialise (Serialise (..))
import Crypto.Error (maybeCryptoError)
import Crypto.Hash (Digest, SHA3_256, SHAKE256, hash)
import Crypto.PubKey.Curve25519 qualified as X25519
import Crypto.PubKey.ML_KEM (ML_KEM_768)
import Crypto.PubKey.ML_KEM qualified as ML_KEM
import Crypto.Random (getRandomBytes)
import Data.ByteArray (ByteArrayAccess, ScrubbedBytes)
import Data.ByteArray qualified as ByteArray
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))

data KeyPair = KeyPair
    { seed :: ScrubbedBytes
    , mlkem :: ML_KEM.DecapsulationKey ML_KEM_768
    , x25519 :: X25519.SecretKey
    , public :: PublicKey
    }

-- | As its seed, which is the secret.
instance Serialise KeyPair where
    encode keys = encode (ByteArray.convert keys.seed :: ByteString)
    decode = decode >>= \seed -> if ByteString.length seed == 32 then pure (fromSeed (ByteArray.convert seed)) else fail "a key's seed has 32 bytes"

data PublicKey = PublicKey
    { mlkem :: ML_KEM.EncapsulationKey ML_KEM_768
    , x25519 :: X25519.PublicKey
    , encoded :: ByteString
    }

publicKeySize, ciphertextSize :: Int
publicKeySize = mlkemPublicKeySize + 32
ciphertextSize = mlkemCiphertextSize + 32

mlkemPublicKeySize, mlkemCiphertextSize :: Int
mlkemPublicKeySize = 1184
mlkemCiphertextSize = 1088

-- | The key pair of a seed of 32 bytes.
fromSeed :: ScrubbedBytes -> KeyPair
fromSeed seed = KeyPair{seed, mlkem, x25519, public = PublicKey{mlkem = mlkemPublic, x25519 = x25519Public, encoded = ML_KEM.encode mlkemPublic <> ByteArray.convert x25519Public}}
  where
    expanded = ByteArray.convert (hash seed :: Digest (SHAKE256 768)) :: ScrubbedBytes
    (mlkemPublic, mlkem) = sized (ML_KEM.generateWith (Proxy @ML_KEM_768) (ByteArray.takeView expanded 32) (ByteArray.view expanded 32 32))
    x25519 = sized (maybeCryptoError (X25519.secretKey (ByteArray.dropView expanded 64)))
    x25519Public = X25519.toPublic x25519

newKeys :: IO KeyPair
newKeys = fromSeed <$> getRandomBytes 32

decodePublicKey :: ByteString -> Maybe PublicKey
decodePublicKey encoded = do
    let (mlkemPart, x25519Part) = ByteString.splitAt mlkemPublicKeySize encoded
    mlkem <- ML_KEM.decode (Proxy @ML_KEM_768) mlkemPart
    x25519 <- maybeCryptoError (X25519.publicKey x25519Part)
    pure PublicKey{mlkem, x25519, encoded}

-- | A fresh shared secret, and the ciphertext that tells it to the holder of the key.
encapsulate :: PublicKey -> IO (ByteString, ScrubbedBytes)
encapsulate public = encapsulateWith public <$> getRandomBytes 64

-- | 'encapsulate' with its 64 bytes of randomness given.
encapsulateWith :: PublicKey -> ScrubbedBytes -> (ByteString, ScrubbedBytes)
encapsulateWith public randomness = (ByteArray.convert mlkemCiphertext <> x25519Ciphertext, combine mlkemShared (X25519.dh public.x25519 ephemeral) x25519Ciphertext public)
  where
    (mlkemShared, mlkemCiphertext) = sized (ML_KEM.encapsulateWith public.mlkem (ByteArray.takeView randomness 32))
    ephemeral = sized (maybeCryptoError (X25519.secretKey (ByteArray.dropView randomness 32)))
    x25519Ciphertext = ByteArray.convert (X25519.toPublic ephemeral)

-- | The shared secret of a ciphertext of 'ciphertextSize' bytes. One made for another key gives an unrelated secret, not a failure.
decapsulate :: KeyPair -> ByteString -> Maybe ScrubbedBytes
decapsulate keys ciphertext = do
    let (mlkemPart, x25519Part) = ByteString.splitAt mlkemCiphertextSize ciphertext
    mlkemCiphertext <- ML_KEM.decode (Proxy @ML_KEM_768) mlkemPart
    x25519Public <- maybeCryptoError (X25519.publicKey x25519Part)
    pure (combine (ML_KEM.decapsulate keys.mlkem mlkemCiphertext) (X25519.dh x25519Public keys.x25519) x25519Part keys.public)

combine :: ML_KEM.SharedSecret ML_KEM_768 -> X25519.DhSecret -> ByteString -> PublicKey -> ScrubbedBytes
combine mlkemShared x25519Shared x25519Ciphertext public =
    ByteArray.convert (hash (ByteArray.concat [secret mlkemShared, secret x25519Shared, secret x25519Ciphertext, secret public.x25519, secret label] :: ScrubbedBytes) :: Digest SHA3_256)
  where
    secret :: (ByteArrayAccess bytes) => bytes -> ScrubbedBytes
    secret = ByteArray.convert
    label = "\\.//^\\" :: ByteString

sized :: Maybe result -> result
sized = fromMaybe (error "X-Wing: a seed or randomness of the wrong size")
