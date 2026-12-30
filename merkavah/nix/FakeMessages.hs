-- | A fake Messages API for the checks of an agent's program (./agent-test.nix, ./agents-test.nix, ./become-test.nix, ./mcp-test.nix), and the program.
module FakeMessages (Asked (..), Answer (..), serve, (!), encoded, resultsOf, withProgram, killSession, expect) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async (withAsync)
import Control.Exception (SomeException, bracket_, displayException, try)
import Control.Monad (unless)
import Data.Aeson (Key, Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Foldable (toList)
import Data.IORef
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Network.HTTP.Types (status200)
import Network.Wai (responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp qualified as Warp
import System.Exit (die)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process

-- | A request, as it came and decoded.
data Asked = Asked {text :: Text, body :: Value}

-- | What the model does: runs a statement, or says something, which is the end of the check if it is the last.
data Answer = Call Text | Say | Last

-- | Answers until the last answer, or until one fails, with which the check does.
serve :: Warp.Port -> (Asked -> IO Answer) -> IO ()
serve port answer = do
    end <- newEmptyMVar
    let application request respond = do
            bytes <- strictRequestBody request
            let asked = Asked (decodeUtf8Lenient (ByteString.Lazy.toStrict bytes)) (fromMaybe Null (Aeson.decode bytes))
            answered <- try (answer asked)
            sent <- respond (responseLBS status200 [] (Builder.toLazyByteString (either (const mempty) (foldMap event . eventsOf (length (items (asked.body ! "messages")))) answered)))
            case answered of
                Left problem -> putMVar end (Just (displayException (problem :: SomeException)))
                Right Last -> putMVar end Nothing
                _ -> pure ()
            pure sent
    withAsync (Warp.runSettings (Warp.setHost "127.0.0.1" (Warp.setPort port Warp.defaultSettings)) application) \_ -> takeMVar end >>= mapM_ die
  where
    event value = "data: " <> Aeson.fromEncoding (Aeson.toEncoding value) <> "\n\n"

eventsOf :: Int -> Answer -> [Value]
eventsOf number answer =
    [ object ["type" .= t "message_start", "message" .= object ["model" .= t "claude", "usage" .= object ["input_tokens" .= (1 :: Int)]]]
    , object ["type" .= t "content_block_start", "index" .= (0 :: Int), "content_block" .= block]
    , object ["type" .= t "content_block_delta", "index" .= (0 :: Int), "delta" .= delta]
    , object ["type" .= t "content_block_stop", "index" .= (0 :: Int)]
    , object ["type" .= t "message_delta", "delta" .= object ["stop_reason" .= t "end_turn"], "usage" .= object ["output_tokens" .= (1 :: Int)]]
    ]
  where
    (block, delta) = case answer of
        Call code ->
            ( object ["type" .= t "tool_use", "id" .= ("call-" <> Text.show number), "name" .= t "haskell"]
            , object ["type" .= t "input_json_delta", "partial_json" .= encoded (object ["code" .= code])]
            )
        _ -> (object ["type" .= t "text", "text" .= t ""], object ["type" .= t "text_delta", "text" .= t "Done."])
    t = id @Text

(!) :: Value -> Key -> Value
Object fields ! key = fromMaybe Null (KeyMap.lookup key fields)
_ ! _ = Null

items :: Value -> [Value]
items = \case
    Array values -> toList values
    _ -> []

encoded :: Value -> Text
encoded = decodeUtf8Lenient . ByteString.Lazy.toStrict . Aeson.encode

-- | What the statements before gave, without when that was.
resultsOf :: Asked -> [Text]
resultsOf asked = [withoutDate (contentOf (block ! "content")) | message <- items (asked.body ! "messages"), block <- items (message ! "content"), block ! "type" == "tool_result"]
  where
    contentOf = \case
        String text -> text
        other -> encoded other
    withoutDate text
        | any (`Text.isPrefixOf` text) ["date=", "at="] = Text.drop 1 (Text.dropWhile (/= '\n') text)
        | otherwise = text

-- | Runs the program meanwhile. The action is given what kills it, does something, and starts it again.
withProgram :: CreateProcess -> ((IO () -> IO ()) -> IO a) -> IO a
withProgram program action = do
    running <- newIORef Nothing
    let start = createProcess program >>= \(_, _, _, process) -> writeIORef running (Just process)
        kill =
            readIORef running >>= mapM_ \process -> do
                getPid process >>= mapM_ (signalProcess sigKILL)
                waitForProcess process
    bracket_ start kill (action \between -> kill >> between >> start)

-- | Kills the process that has the agent's session.
killSession :: IO ()
killSession = callProcess "pkill" ["-9", "-f", "replumb .*socket"]

expect :: Bool -> Text -> IO ()
expect right shown = unless right (fail (Text.unpack ("this isn't right: " <> Text.take 3000 shown)))
