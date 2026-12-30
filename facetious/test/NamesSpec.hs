-- | Files of names.
module NamesSpec (tests) where

import Control.Exception (IOException, displayException, try)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Facetious
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "names"
        [ testCase "a name has each identity that a line gives it" $ withFile \path -> do
            (laptop, phone, other) <- (,,) <$> new <*> new <*> new
            writeFile path (unlines ["# devices", "alice " <> show laptop, "", "  alice\t" <> show phone, "/run/user/1000/a b.sock " <> show other])
            Just names <- readNames path
            names @?= Map.fromList [("alice", Set.fromList [laptop, phone]), ("/run/user/1000/a b.sock", Set.singleton other)]
            nameOf names phone @?= Just "alice"
            stranger <- new
            nameOf names stranger @?= Nothing
        , testCase "no file is not an empty one" $ withFile \path -> do
            readNames path >>= (@?= Nothing)
            writeFile path ""
            readNames path >>= (@?= Just Map.empty)
        , testCase "a line may say where the server listens" $ withFile \path -> do
            own <- new
            let addresses = [UnixSocket "/run/user/1000/a b.sock", TCP "host.example" "7000", TCP "fd00::1" "7000"]
            writeFile path (unlines ["two words " <> show own <> " " <> Text.unpack (addressToText address) | address <- addresses])
            readPeers path >>= (@?= Just [Peer{name = "two words", identity = own, address = Just address} | address <- addresses])
            mapM_ (\address -> writeFile path ("alice " <> show own <> " " <> address) >> failed (readNames path)) ["host", "host:", ":7000", "fd00::1:7000", "run/socket"]
        , testCase "a malformed line is an error that says where it is" $ withFile \path -> do
            own <- new
            writeFile path (unlines ["alice " <> show own, "bob abc"])
            failed (readNames path) >>= assertBool "no line number" . ((path <> ":2:") `isInfixOf`)
        , testCase "a line without a name is malformed" $ withFile \path -> do
            own <- new
            writeFile path (show own)
            () <$ failed (readNames path)
        , testCase "an added name goes on a line of its own, though the last one wasn't ended" $ withFile \path -> do
            (first, second) <- (,) <$> new <*> new
            writeFile path ("alice " <> show first)
            addName path "bob" second
            addName path "carol" first
            readNames path >>= (@?= Just (Map.fromList [("alice", Set.singleton first), ("bob", Set.singleton second), ("carol", Set.singleton first)]))
        , testCase "a name that wouldn't read back isn't added" $ withFile \path -> do
            own <- new
            mapM_ (\name -> failed (addName path name own)) ["", "#alice", " alice", "alice " <> identityToText own <> "\nbob"]
            readNames path >>= (@?= Nothing)
        ]
  where
    new = identity <$> newKeys
    withFile use = withSystemTempDirectory "facetious" (use . (</> "names"))
    failed action =
        try action >>= \case
            Left problem -> pure (displayException (problem :: IOException))
            Right _ -> assertFailure "it didn't fail"
