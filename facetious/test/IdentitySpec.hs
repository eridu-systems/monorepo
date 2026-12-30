-- | Identities as text, and the files that hold their keys.
module IdentitySpec (tests) where

import Control.Concurrent.Async (replicateConcurrently)
import Control.Exception (IOException, try)
import Data.Bits ((.&.))
import Data.Set qualified as Set
import Data.Text qualified as Text
import Facetious
import System.Directory (listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files qualified as Files
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "identity"
        [ testCase "its text reads back, and no other spelling of it does" do
            own <- identity <$> newKeys
            let text = identityToText own
            Text.length text @?= 52
            identityFromText text @?= Just own
            map identityFromText [Text.toUpper text, Text.init text, text <> "a", Text.init text <> "b", ""] @?= [Nothing, Nothing, Nothing, Nothing, Nothing]
        , testCase "the first load makes the key, for its owner only, and later ones keep it" $ inDirectory \directory -> do
            let path = directory </> "data" </> "facetious" </> "identity"
            made <- identity <$> loadKeyPair path
            again <- identity <$> loadKeyPair path
            again @?= made
            mode <- Files.fileMode <$> Files.getFileStatus path
            mode .&. 0o777 @?= 0o600
            listDirectory (directory </> "data" </> "facetious") >>= (@?= ["identity"])
        , testCase "processes that find no key at once agree on one" $ inDirectory \directory -> do
            identities <- replicateConcurrently 16 (identity <$> loadKeyPair (directory </> "identity"))
            Set.size (Set.fromList identities) @?= 1
        , testCase "a key that others can read is refused" $ inDirectory \directory -> do
            _ <- loadKeyPair (directory </> "identity")
            Files.setFileMode (directory </> "identity") 0o640
            refused (directory </> "identity")
        , testCase "a file that holds an identity and no key is refused" $ inDirectory \directory -> do
            own <- identity <$> newKeys
            writeFile (directory </> "identity") (show own)
            Files.setFileMode (directory </> "identity") 0o600
            refused (directory </> "identity")
        ]
  where
    inDirectory = withSystemTempDirectory "facetious"
    refused path =
        try (loadKeyPair path) >>= \case
            Left (_ :: IOException) -> pure ()
            Right _ -> assertFailure "it loaded"
