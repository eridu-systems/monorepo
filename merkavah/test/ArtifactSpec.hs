-- | Web pages that an agent sends, against a stand-in for their server.
module ArtifactSpec (tests) where

import Data.Aeson (Value, decode, withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Lazy qualified as Lazy
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Haskcord (Upload (..), blob)
import Kushim (Ledger, Ref (..))
import Kushim qualified
import Merkavah.Artifact (Site (..))
import Merkavah.Attachment (attached)
import Merkavah.Me (Me (..), meOn)
import Merkavah.Talk (takeBack)
import Network.HTTP.Types (status200, status201)
import Network.Wai (consumeRequestBodyStrict, rawPathInfo, requestMethod, responseLBS)
import Network.Wai.Handler.Warp (testWithApplication)
import Site (withSocket)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "web pages"
        [ testCase "one that is sent is its link and a picture, and the same link for the next of its name" $
            sharing \me ledger write files -> do
                write "goat.html" "one goat"
                (text, uploads) <- attached me ledger "Look: ![](goat.html)"
                map (\upload -> (upload.filename, upload.bytes)) uploads @?= [("goat.html.png", "a picture")]
                let link = Text.dropAround (`elem` ("<>" :: String)) (Text.drop 6 text)
                    page = Text.takeWhileEnd (/= '/') link
                assertBool (show text) ("<https://pages.example/" `Text.isPrefixOf` Text.drop 6 text && Text.index page 14 == '4')
                write "goat.html" "two goats"
                again <- fst <$> attached me ledger "Look: ![](goat.html)"
                again @?= text
                now' <- files
                [Map.lookup (page <> "/" <> ref <> ".html") now' | ref <- versions page now'] @?= [Just "two goats", Just "one goat"]
                write "goose.html" "a goose"
                goose <- fst <$> attached me ledger "Look: ![](goose.html)"
                assertBool (show goose) (goose /= text)
        , testCase "one that is sent by its ref without a name is no version of another" $
            sharing \me ledger _ _ -> do
                let linkOf bytes = do
                        Ref hash <- Kushim.transact ledger (Kushim.append Nothing (blob "text/html" bytes))
                        fst <$> attached me ledger ("![](ref:" <> Text.take 8 hash <> ")")
                goat <- linkOf "a goat"
                goose <- linkOf "a goose"
                assertBool (show goat) (goat /= goose)
        , testCase "one that is taken back is gone, and the next of its name has another link" $
            sharing \me ledger write files -> do
                write "goat.html" "one goat"
                before <- fst <$> attached me ledger "![](goat.html)"
                takeBack me (Text.dropAround (`elem` ("<>" :: String)) before)
                files >>= (@?= Map.empty)
                after <- fst <$> attached me ledger "![](goat.html)"
                assertBool (show after) (after /= before)
        , testCase "without a server, or with one that can't be reached, it is a file" $
            sharing \me ledger write _ -> do
                write "goat.html" "one goat"
                let asFile site = attached me{site = pure site} ledger "Look: ![](goat.html)" >>= \(text, uploads) -> (text, map (.filename) uploads) @?= ("Look:", ["goat.html"])
                asFile Nothing
                asFile (Just Site{address = "https://pages.example", uploads = "http://127.0.0.1:1", browser = Nothing})
        ]

-- | The refs of the page's versions, as its server has them.
versions :: Text -> Map Text Lazy.ByteString -> [Text]
versions page files = maybe [] id do
    value <- Map.lookup (page <> "/versions.json") files >>= decode :: Maybe Value
    parseMaybe (withObject "page" \object' -> object' .: "versions" >>= traverse (.: "ref")) value

-- | An agent with a server of pages and a browser, its ledger, what writes a file of its, and the server's files.
sharing :: (Me -> Ledger -> (FilePath -> Lazy.ByteString -> IO ()) -> IO (Map Text Lazy.ByteString) -> IO a) -> IO a
sharing action = withSystemTempDirectory "pages" \directory -> Kushim.withLedger (directory </> "ledger.db") \ledger -> do
    files <- newIORef Map.empty
    let server request respond = do
            body <- consumeRequestBodyStrict request
            let path = Text.drop 1 (decodeUtf8Lenient (rawPathInfo request))
            modifyIORef files if requestMethod request == "DELETE" then Map.filterWithKey (\name _ -> not (path `Text.isPrefixOf` name)) else Map.insert path body
            respond (responseLBS status201 [] "")
        drawing _ respond = respond (responseLBS status200 [] "a picture")
    withSocket drawing \browser -> testWithApplication (pure server) \port -> do
        let site = Site{address = "https://pages.example", uploads = "http://127.0.0.1:" <> Text.show port, browser = Just browser}
        action (meOn ledger "nammu"){fileAt = pure . (directory </>), site = pure (Just site)} ledger (Lazy.writeFile . (directory </>)) (readIORef files)
