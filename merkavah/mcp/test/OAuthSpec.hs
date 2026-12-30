-- | Logging in to a server, against a fake one.
module OAuthSpec (tests) where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Char8 qualified as ByteString
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Merkavah.MCP.OAuth
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "mcp logins"
        [ testCase "a login begins with a link, and ends with the address that is pasted back" $ withSite id \site forms -> do
            manager <- newManager defaultManagerSettings
            login <- begin manager (site <> "/mcp") "Bearer scope=\"goats read\"" >>= either (assertFailure . Text.unpack) pure
            pending <- maybe (assertFailure "nothing is pending") pure login.pending
            assertBool "the link lacks something" (all (`Text.isInfixOf` pending.link) ["code_challenge_method=S256", "scope=goats%20read", "client_id=c1", "resource="])
            either id (const "it took it") <$> finish manager "http://127.0.0.1:8976/callback?code=k&state=wrong" login >>= (@?= "that isn't the address that this login ended at")
            either id (const "it took it") <$> finish manager ("http://127.0.0.1:8976/callback?code=k&iss=https://evil&state=" <> pending.state) login >>= (@?= "another authorization server answered")
            done <- finish manager ("http://127.0.0.1:8976/callback?code=k&state=" <> pending.state) login >>= either (assertFailure . Text.unpack) pure
            fmap (.access) done.tokens @?= Just "t1"
            renewed <- refresh manager done >>= either (assertFailure . Text.unpack) pure
            fmap (.renewal) renewed.tokens @?= Just (Just "r1")
            sent <- forms
            assertBool "it didn't prove that it began it" (any (("code_verifier=" <> encodeUtf8 pending.verifier) `ByteString.isInfixOf`) sent)
        , testCase "metadata of another issuer isn't used" $ withSite (const "https://honest.example") \site _ -> do
            manager <- newManager defaultManagerSettings
            either id (const "it used it") <$> begin manager (site <> "/mcp") "" >>= (@?= "its authorization server says that it is another")
        ]

-- | A server and its authorization server, given what that says its name is, with the forms that it got.
withSite :: (Text -> Text) -> (Text -> IO [ByteString.ByteString] -> IO a) -> IO a
withSite issuerFrom action = do
    forms <- newIORef []
    Warp.testWithApplication (pure (served forms)) \port -> action ("http://127.0.0.1:" <> Text.show port) (readIORef forms)
  where
    served forms request respond = do
        body <- Wai.strictRequestBody request
        let site = "http://" <> maybe "" (Text.pack . ByteString.unpack) (Wai.requestHeaderHost request)
            json = respond . Wai.responseLBS HTTP.status200 [] . Aeson.encode . object
        case Wai.rawPathInfo request of
            "/.well-known/oauth-protected-resource/mcp" -> json ["resource" .= (site <> "/mcp"), "authorization_servers" .= [site]]
            "/.well-known/oauth-authorization-server" -> json ["issuer" .= issuerFrom site, "authorization_endpoint" .= (site <> "/authorize"), "token_endpoint" .= (site <> "/token"), "registration_endpoint" .= (site <> "/register"), "code_challenge_methods_supported" .= ["S256" :: Text]]
            "/register" -> json ["client_id" .= ("c1" :: Text)]
            "/token" -> modifyIORef' forms (ByteString.toStrict body :) >> json (["access_token" .= ("t1" :: Text), "expires_in" .= (3600 :: Int)] <> ["refresh_token" .= ("r1" :: Text) | "authorization_code" `ByteString.isInfixOf` ByteString.toStrict body])
            _ -> respond (Wai.responseLBS HTTP.status404 [] "")
