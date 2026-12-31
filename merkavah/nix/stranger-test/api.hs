-- | An API that speaks OpenAI's protocol, with a model that repeats all that it was told since it last spoke, and runs what it is told to look at: "look: STATEMENT". When it is told something slowly, it takes three seconds.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (when)
import Data.Aeson (Value, object, (.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString.Builder (Builder, toLazyByteString)
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Network.HTTP.Types (status200, status401)
import Network.Wai
import Network.Wai.Handler.Warp

data Message = Message {role :: Text, content :: Text}

instance Aeson.FromJSON Message where
    parseJSON = Aeson.withObject "message" \fields -> do
        role <- fields .: "role"
        -- one that calls a tool may have none
        content <- maybe (pure "") textOf =<< fields Aeson..:? "content"
        pure Message{..}
      where
        textOf :: Value -> Parser Text
        textOf = \case
            Aeson.String text -> pure text
            other -> Text.concat <$> (traverse (.: "text") =<< Aeson.parseJSON other)

data Answer = Say Text | Look Text

main :: IO ()
main = runSettings (setHost "127.0.0.1" (setPort 8518 defaultSettings)) \request respond -> do
    body <- strictRequestBody request
    if lookup "authorization" (requestHeaders request) /= Just "Bearer the-key"
        then respond (responseLBS status401 [] "{\"error\": {\"message\": \"No such key.\"}}")
        else do
            messages <- either fail pure (parseEither (Aeson.withObject "request" (.: "messages")) =<< Aeson.eitherDecode body)
            let answers = map answerTo (unanswered messages)
            when (any isSlow answers) (threadDelay 3_000_000)
            respond (responseLBS status200 [] (toLazyByteString (foldMap event (choices (length messages) answers) <> "data: [DONE]\n\n")))

unanswered :: [Message] -> [Message]
unanswered = filter ((`elem` ["user", "tool"]) . (.role)) . reverse . takeWhile ((/= "assistant") . (.role)) . reverse

answerTo :: Message -> Answer
answerTo message
    | message.role == "tool" = Say ("I saw this: " <> message.content)
    | (_, code) <- Text.breakOn "look: " message.content, not (Text.null code) = Look (Text.drop 6 code)
    | otherwise = Say ("I heard this: " <> message.content)

isSlow :: Answer -> Bool
isSlow = \case
    Say text -> "slowly" `Text.isInfixOf` Text.toLower text
    Look _ -> False

choices :: Int -> [Answer] -> [Value]
choices number answers =
    [object ["delta" .= object ["content" .= Text.intercalate "\n\n" said]] | not (null said)]
        <> [ object ["delta" .= object ["tool_calls" .= [object ["index" .= index, "id" .= ("call-" <> Text.show number <> "-" <> Text.show index), "type" .= ("function" :: Text), "function" .= object ["name" .= ("haskell" :: Text), "arguments" .= json (object ["code" .= code])]]]]]
           | (index, code) <- zip [0 :: Int ..] looks
           ]
        <> [object ["delta" .= object [], "finish_reason" .= (if null looks then "stop" else "tool_calls" :: Text)]]
  where
    said = [text | Say text <- answers]
    looks = [code | Look code <- answers]
    json = decodeUtf8Lenient . ByteString.Lazy.toStrict . Aeson.encode

event :: Value -> Builder
event choice = "data: " <> Aeson.fromEncoding (Aeson.toEncoding (object ["choices" .= [choice]])) <> "\n\n"
