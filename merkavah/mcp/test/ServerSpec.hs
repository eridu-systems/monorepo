{-# LANGUAGE ExtendedDefaultRules #-}
{-# LANGUAGE OverloadedLabels #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}

-- | An agent with servers, which are fake: calls, pushes, floods and lost connections.
module ServerSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception (try)
import Control.Monad (guard, void)
import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Char8 qualified as ByteString
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.Maybe (isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import FakeMCP
import Kushim (Entry (..), Ledger, ofKind)
import Kushim qualified
import Merkavah.Agent (Agent (..), awaitOn, onBranch)
import Merkavah.Event (known, newEvent)
import Merkavah.MCP (from, tagged)
import Merkavah.MCP.Allowance
import Merkavah.MCP.Call (Asked (Login), Failed (..), Result (..), Server (..), ask, call)
import Merkavah.MCP.Server hiding (Login)
import Merkavah.MCP.Server qualified as Server
import Merkavah.MCP.Wire
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Nisaba.Value (Failure (..))
import System.Directory (listDirectory)
import System.Environment (getExecutablePath, setEnv)
import System.FilePath (takeExtension, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

default (Text, Integer, Double)

tests :: TestTree
tests =
    testGroup
        "mcp servers"
        [ testCase "a program's tools can be called, with or without a handshake" $ mapM_ (\kind -> program kind >>= \transport -> running transport calls) ["modern", "legacy"]
        , testCase "a server over HTTP can be called, and gets the headers that it wants" do
            seen <- newIORef []
            let noting request _ = Nothing <$ modifyIORef' seen (lookup "mcp-param-text" (Wai.requestHeaders request) :)
            withHTTP True noting \url -> running (Address url Anyone) calls
            readIORef seen >>= \headers -> assertBool "the header is missing" (Just "=?base64?R8O8?=" `elem` headers)
        , testCase "a session that a server over HTTP forgot is begun again" do
            forgets <- newIORef False
            let forgetting _ message
                    | KeyMap.lookup "method" message == Just (String "tools/call") = atomicModifyIORef' forgets (\now -> (False, now)) >>= \now -> pure (Wai.responseLBS HTTP.status404 [] "" <$ guard now)
                    | otherwise = pure Nothing
            withHTTP False forgetting \url -> running (Address url Anyone) \ledger own -> calls ledger own >> writeIORef forgets True >> calls ledger own
        , testCase "over a WebSocket a server with the right token pushes" $ withWebSocket \url ->
            running (Address url (Token (pure "barley\n"))) \ledger own -> do
                calls ledger own
                entry <- event ledger "pushed" (const True)
                (entry.event.text, from "barn" entry, tagged "chat:mention" entry, tagged "chat" entry) @?= ("Goat 7", True, True, False)
        , testCase "a server that doesn't take the token is told of once" $ withWebSocket \url ->
            running (Address url (Token (pure "rye"))) \ledger _ -> do
                entry <- event ledger "server" (const True)
                assertBool (Text.unpack entry.event.text) ("doesn't take the one that it got" `Text.isInfixOf` entry.event.text)
                threadDelay 2_000_000
                length <$> every ledger "server" >>= (@?= 1)
        , testCase "what isn't granted is refused, and what is pushed is there once" $
            program "asking" >>= \transport -> running transport \ledger _ -> do
                told <- event ledger "pushed" (("inference/request isn't granted" `Text.isInfixOf`) . (.event.text))
                assertBool (Text.unpack told.event.text) ("the channel isn't registered" `Text.isInfixOf` told.event.text)
                pushed <- every ledger "pushed"
                sort [(known "in" entry, known "by" entry, entry.event.text) | entry <- pushed, entry.ref /= told.ref] @?= [(Nothing, Nothing, "Goat 1"), (Just "barn", Just "Dumuzi", "From barn")]
        , testCase "a program that ends is told of with what it said, and begun again" do
            broken <- program "broken"
            running broken \ledger _ -> event ledger "server" (const True) >>= \entry -> assertBool (Text.unpack entry.event.text) ("no barley" `Text.isInfixOf` entry.event.text)
            legacy <- program "legacy"
            running legacy \ledger own -> do
                calls ledger own
                failing (call own "end" []) >>= \why -> assertBool (Text.unpack why) ("may have done its work" `Text.isInfixOf` why)
                threadDelay 2_500_000
                calls ledger own
        , testCase "a call that is stopped ends, and others go on meanwhile" $
            program "legacy" >>= \transport -> running transport \ledger own -> do
                void (event ledger "tools" (const True))
                timeout 1_000_000 (call own "slow" []) >>= \found -> assertBool "it answered" (isNothing found)
                withAsync (call own "slow" []) \_ -> calls ledger own
        , testCase "ten thousand pushes cost the ledger no more than the allowance" $
            program "flood" >>= \transport -> running transport \ledger own -> do
                said <- event ledger "server" (("were refused" `Text.isInfixOf`) . (.event.text))
                pushed <- every ledger "pushed"
                let refused = 10_000 - length pushed
                assertBool (Text.unpack said.event.text) (Text.show refused `Text.isInfixOf` said.event.text)
                assertBool (show (length pushed)) (length pushed > 10 && length pushed < 250)
                calls ledger own
        , testCase "an answer of 50 MB is left out, and the connection goes on" $
            mapM_ hugeOver =<< sequence [($) <$> (running <$> program "legacy"), pure (\action -> withHTTP True (\_ _ -> pure Nothing) \url -> running (Address url Anyone) action), pure (\action -> withHTTP False (\_ _ -> pure Nothing) \url -> running (Address url Anyone) action)]
        , testCase "a login is asked for once, and a wrong end of it is refused" do
            let wanting site request _
                    | Wai.rawPathInfo request == "/mcp" = pure (Just (Wai.responseLBS HTTP.status401 [] ""))
                    | otherwise = pure (Just (site request))
                metadata request = Wai.responseLBS HTTP.status200 [] let here = "http://" <> maybe "" ByteString.fromStrict (Wai.requestHeaderHost request) in "{\"resource\":\"" <> here <> "/mcp\",\"authorization_servers\":[\"" <> here <> "\"],\"issuer\":\"" <> here <> "\",\"authorization_endpoint\":\"" <> here <> "/a\",\"token_endpoint\":\"" <> here <> "/t\",\"registration_endpoint\":\"" <> here <> "/r\",\"code_challenge_methods_supported\":[\"S256\"],\"client_id\":\"c\"}"
            withHTTP True (wanting metadata) \url -> running (Address url Server.OAuth) \ledger _ -> do
                asked <- event ledger ".asked" (const True)
                assertBool (Text.unpack asked.event.text) ("/a?response_type=code" `Text.isInfixOf` asked.event.text)
                void (event ledger "server" (const True))
                own : _ <- onBranch ledger "nammu" (waitingOn "barn")
                failing (ask own (Login "http://127.0.0.1:8976/callback?code=x&state=y")) >>= (@?= "that isn't the address that this login ended at")
                length <$> every ledger ".asked" >>= (@?= 1)
        , testCase "a name that is there twice throws before anything is sent" $
            try (call Server{socket = "/nonexistent/socket", name = "barn"} "list" [#filter [#priority 2, #priority 3]]) >>= \case
                Left (Failure why) -> why @?= "\"priority\" is there twice"
                Right _ -> assertFailure "it was sent"
        , testCase "arguments that the schema doesn't have aren't sent" $
            program "legacy" >>= \transport -> running transport \ledger own -> do
                void (event ledger "tools" (const True))
                failing (call own "echo" [#txet "Hello"]) >>= (@?= "Nothing was sent to barn:\n#text is missing.\nThere is no #txet. The nearest is \"text\". There is #text.")
        , testCase "a line that is too long is left out as it is read" do
            chunks <- newIORef (["ab", "c\nlong", "er\r\n", "x\r", "\n", "end"] :: [ByteString.ByteString])
            next <- linesOf 5 (atomicModifyIORef' chunks \case [] -> ([], ""); first : rest -> (rest, first))
            found <- mapM (const next) [1 .. 5 :: Int]
            found @?= [Just (Line "abc"), Just (Overlong "longer\r" "longer\r"), Just (Line "x"), Just (Line "end"), Nothing]
        , testCase "an allowance fills again, up to its capacity" do
            allowance <- newAllowance Rate{capacity = 10, perMinute = 600}
            mapM (spend allowance) [8, 8] >>= (@?= [True, False])
            threadDelay 1_100_000
            mapM (spend allowance) [10, 5] >>= (@?= [True, False])
        ]

hugeOver :: ((Ledger -> Server -> IO ()) -> IO ()) -> IO ()
hugeOver over = over \ledger own -> do
    void (event ledger "tools" (const True))
    failing (call own "huge" []) >>= \why -> assertBool (Text.unpack (Text.take 300 why)) ("more than 8 MB" `Text.isInfixOf` why)
    calls ledger own

-- | Calls a tool that answers and one that fails.
calls :: Ledger -> Server -> IO ()
calls ledger own = do
    tools <- event ledger "tools" (const True)
    assertBool (Text.unpack tools.event.text) ("\nuseServer \"barn\"\n+ echo: text\n" `Text.isInfixOf` tools.event.text)
    result <- call own "echo" [#text "Gü"]
    result.text @?= "Gü"
    failing (call own "fail" []) >>= (@?= "barn: no goats")

failing :: IO a -> IO Text
failing action = try action >>= either (\(Failed why) -> pure why) (const (assertFailure "it didn't fail"))

program :: String -> IO Transport
program kind = (\path -> Command path ["--fake-mcp", Text.pack kind]) <$> getExecutablePath

-- | An agent that has the server, with little patience, and how to reach that.
running :: Transport -> (Ledger -> Server -> IO ()) -> IO ()
running transport action = withSystemTempDirectory "mcp" \directory -> do
    setEnv "XDG_DATA_HOME" directory
    setEnv "MERKAVAH_LEDGER" (directory </> "ledger.db")
    Kushim.withLedger (directory </> "ledger.db") \ledger -> do
        void (Kushim.transact ledger (Kushim.extend "nammu" (newEvent "told" [] "Good morning.")))
        let given = Settings{cache = directory </> "cache", kept = directory </> "kept", settling = 1, pause = 1, polling = 60, rate = Rate{capacity = 60_000, perMinute = 10_000}}
            Agent start = serverWith given "barn" transport "nammu"
        withAsync (start ledger) \_ -> do
            place <- waitFor (listToMaybe . filter ((== ".socket") . takeExtension) <$> listDirectory (directory </> "cache"))
            action ledger Server{socket = directory </> "cache" </> place, name = "barn"}
  where
    waitFor looking = threadDelay 200_000 >> looking >>= maybe (waitFor looking) pure

every :: Ledger -> Text -> IO [Entry]
every ledger kind = onBranch ledger "nammu" (Kushim.query (ofKind kind))

event :: Ledger -> Text -> (Entry -> Bool) -> IO Entry
event ledger kind test = timeout 60_000_000 (awaitOn ledger "nammu" (listToMaybe . filter test <$> Kushim.query (ofKind kind))) >>= maybe (assertFailure ("no " <> Text.unpack kind)) (pure . snd)
