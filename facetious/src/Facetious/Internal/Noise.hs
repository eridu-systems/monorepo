-- | The CipherState and SymmetricState of the Noise Protocol Framework (revision 34, section 5), with ChaCha20-Poly1305 and SHA-256.
module Facetious.Internal.Noise (
    Cipher,
    encrypt,
    decrypt,
    tagSize,
    Symmetric,
    initial,
    mixHash,
    mixKey,
    mixKeyAndHash,
    seal,
    open,
    overhead,
    split,
) where

import Crypto.Cipher.ChaChaPoly1305 (ChaCha20Poly1305, aeadChacha20poly1305Init)
import Crypto.Cipher.Types (AEAD, AuthTag (..), aeadSimpleDecrypt, aeadSimpleEncrypt)
import Crypto.Error (throwCryptoError)
import Crypto.Hash (Digest, SHA256, hash)
import Crypto.KDF.HKDF qualified as HKDF
import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray qualified as ByteArray
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Word (Word64)

-- | A key and the number of messages it has encrypted. Encrypting two messages with the same 'Cipher' gives both away: go on with the one that 'encrypt' returns.
data Cipher = Cipher {key :: !ScrubbedBytes, count :: !Word64}

tagSize :: Int
tagSize = 16

encrypt :: Cipher -> ByteString -> ByteString -> (ByteString, Cipher)
encrypt cipher associated plaintext = (ciphertext <> ByteArray.convert tag, next cipher)
  where
    (AuthTag tag, ciphertext) = aeadSimpleEncrypt (aead cipher) associated plaintext tagSize

decrypt :: Cipher -> ByteString -> ByteString -> Maybe (ByteString, Cipher)
decrypt cipher associated sealed = (,next cipher) <$> aeadSimpleDecrypt (aead cipher) associated ciphertext (AuthTag (ByteArray.convert tag))
  where
    (ciphertext, tag) = ByteString.splitAt (ByteString.length sealed - tagSize) sealed

aead :: Cipher -> AEAD ChaCha20Poly1305
aead cipher = throwCryptoError (aeadChacha20poly1305Init cipher.key nonce)
  where
    nonce = LazyByteString.toStrict (Builder.toLazyByteString (Builder.word32LE 0 <> Builder.word64LE cipher.count))

next :: Cipher -> Cipher
next cipher = cipher{count = cipher.count + 1}

data Symmetric = Symmetric {chainingKey :: !ScrubbedBytes, transcript :: !ByteString, cipher :: !(Maybe Cipher)}

-- | The state that a protocol of this name starts with.
initial :: ByteString -> Symmetric
initial name = Symmetric{chainingKey = ByteArray.convert start, transcript = start, cipher = Nothing}
  where
    start
        | ByteString.length name <= 32 = name <> ByteString.replicate (32 - ByteString.length name) 0
        | otherwise = sha256 name

mixHash :: ByteString -> Symmetric -> Symmetric
mixHash bytes symmetric = symmetric{transcript = sha256 (symmetric.transcript <> bytes)}

mixKey :: ScrubbedBytes -> Symmetric -> Symmetric
mixKey secret symmetric = symmetric{chainingKey, cipher = Just Cipher{key, count = 0}}
  where
    (chainingKey, key) = ByteArray.splitAt 32 (derive symmetric secret 64)

mixKeyAndHash :: ScrubbedBytes -> Symmetric -> Symmetric
mixKeyAndHash secret symmetric = (mixHash (ByteArray.convert hashed) symmetric){chainingKey, cipher = Just Cipher{key, count = 0}}
  where
    (chainingKey, rest) = ByteArray.splitAt 32 (derive symmetric secret 96)
    (hashed, key) = ByteArray.splitAt 32 rest

-- | Noise's EncryptAndHash: before the first key, the bytes stay as they are.
seal :: ByteString -> Symmetric -> (ByteString, Symmetric)
seal plaintext symmetric = case symmetric.cipher of
    Nothing -> (plaintext, mixHash plaintext symmetric)
    Just cipher ->
        let (sealed, after) = encrypt cipher symmetric.transcript plaintext
         in (sealed, mixHash sealed symmetric{cipher = Just after})

-- | Noise's DecryptAndHash.
open :: ByteString -> Symmetric -> Maybe (ByteString, Symmetric)
open sealed symmetric = case symmetric.cipher of
    Nothing -> Just (sealed, mixHash sealed symmetric)
    Just cipher -> do
        (plaintext, after) <- decrypt cipher symmetric.transcript sealed
        pure (plaintext, mixHash sealed symmetric{cipher = Just after})

-- | How much longer 'seal' makes what it seals.
overhead :: Symmetric -> Int
overhead symmetric = maybe 0 (const tagSize) symmetric.cipher

-- | The ciphers for what the initiator sends and for what the responder does.
split :: Symmetric -> (Cipher, Cipher)
split symmetric = (Cipher{key = initiator, count = 0}, Cipher{key = responder, count = 0})
  where
    (initiator, responder) = ByteArray.splitAt 32 (derive symmetric ByteArray.empty 64)

derive :: Symmetric -> ScrubbedBytes -> Int -> ScrubbedBytes
derive symmetric secret = HKDF.expand (HKDF.extract symmetric.chainingKey secret :: HKDF.PRK SHA256) ByteString.empty

sha256 :: ByteString -> ByteString
sha256 bytes = ByteArray.convert (hash bytes :: Digest SHA256)
