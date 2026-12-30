-- | What of the proxy can be checked without a network. The rest is in config/tests/secrets.nix.
module Main (main) where

import Codec.Compression.GZip qualified as GZip
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as Lazy
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (mapAccumL)
import Data.Maybe (fromJust)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8)
import Network.HTTP.Types (urlEncode)
import Test.Tasty
import Test.Tasty.HUnit

import Decoding
import Disguise
import Secret

value :: ByteString
value = "ghp_Ab3dE/gH+jKlM&nOpQ'rSt<Uv9"

place :: Text -> Place
place = fromJust . readPlace

made :: Text -> [Text] -> IO (Either Refusal Secret)
made text sites = newSecret text sites [place "header Authorization"] ["enki"]

main :: IO ()
main = do
    secret <- either (const (fail "refused")) pure =<< made (decodeUtf8 value) ["site.test"]
    let pair = fromJust (pairFor "enki" secret)
    defaultMain (testGroup "secrets" [covers pair, substitutes pair, refuses pair, decodes])

-- | The pieces that are sent on for these.
sent :: Disguise -> [ByteString] -> [ByteString]
sent cover chunks = snd (mapAccumL (\held chunk -> let (now, later) = feed cover held chunk in (later, now)) "" (chunks <> [""]))

covers :: Pair -> TestTree
covers pair =
    testGroup
        "disguise"
        [ testCase "a value is found wherever an answer is cut" do
            let text = "x " <> value <> " y" <> urlEncode True value <> "\n\"" <> value <> "\" \195\169"
                covered = whole cover text
            assertBool "the value" (not (value `ByteString.isInfixOf` covered))
            ByteString.length covered @?= ByteString.length text
            for_ [1 .. ByteString.length text - 1] \first -> for_ [first + 1 .. ByteString.length text - 1] \second -> do
                let (start, rest) = ByteString.splitAt first text
                    (middle, end) = ByteString.splitAt (second - first) rest
                ByteString.concat (sent cover [start, middle, end]) @?= covered
        , testCase "what waits for the next chunk doesn't tell how the value begins" do
            for_ [1 .. ByteString.length value - 1] \size -> do
                let right = ByteString.take size value
                map ByteString.length (sent cover [right]) @?= map ByteString.length (sent cover [ByteString.init right <> "~"])
        , testCase "it is found in base64, wherever it begins there" do
            for_ [0 .. 5] \before -> do
                let around text = Base64.encode (Char8.replicate before 'x' <> text <> "yy")
                    middle = ByteString.take 30 . ByteString.drop 8
                assertBool "the value" (not (middle (around value) `ByteString.isInfixOf` whole cover (around value)))
        ]
  where
    cover = disguise [pair]

substitutes :: Pair -> TestTree
substitutes pair@Pair{fake} =
    testGroup
        "places"
        [ testCase "a header" do
            inHeader pair ("Bearer " <> fake) @?= "Bearer " <> value
            inHeader pair ("Basic " <> Base64.encode ("ada:" <> fake)) @?= "Basic " <> Base64.encode ("ada:" <> value)
        , testCase "a form's field, if it is the fake and nothing else" do
            let field = inBody (place "form /session password") pair
                form name text = name <> "=" <> urlEncode True text
            field (form "note" fake <> "&" <> form "password" fake) @?= form "note" fake <> "&" <> form "password" value
            field (form "password" (" " <> fake)) @?= form "password" (" " <> fake)
        , testCase "a field of a field of JSON" do
            let field = inBody (place "json /session user.password") pair
            field ("{\"user\":{\"password\":\"" <> fake <> "\"}}") @?= "{\"user\":{\"password\":\"" <> value <> "\"}}"
            for_ ["{\"password\":\"" <> fake <> "\"}", "[1", ""] \body -> field body @?= body
        , testCase "each is written as it is read" do
            for_ ["header Authorization", "form /session password", "json /api/session user.password"] \text -> placeText (place text) @?= text
        ]

refuses :: Pair -> TestTree
refuses Pair{fake} = testCase "a value that can be guessed or a site that is several is refused, and a fake is like its value" do
    for_ [("short", "site.test"), ("----------------", "site.test"), ("has a space 12345", "site.test"), (decodeUtf8 value, "*.test"), (decodeUtf8 value, "test")] \(text, site) ->
        assertBool "refused" . isLeft =<< made text [site]
    assertBool "a fake" (fake /= value && ByteString.length fake == ByteString.length value && "ghp_" `ByteString.isPrefixOf` fake)

decodes :: TestTree
decodes = testCase "gzip in several streams, cut anywhere, comes piece by piece" do
    let streams = Lazy.toStrict (GZip.compress "nine sacks " <> GZip.compress "of barley")
    for_ [1 .. ByteString.length streams - 1] \cut -> do
        got <- newIORef []
        sink <- fromJust (decoding "gzip") \piece -> modifyIORef' got (piece :)
        let (start, end) = ByteString.splitAt cut streams
        mapM_ sink [start, end, ""]
        pieces <- readIORef got
        ByteString.concat (reverse pieces) @?= "nine sacks of barley"
        length (filter ByteString.null pieces) @?= 1
