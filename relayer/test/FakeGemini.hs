-- | A stand-in for the two services that the real @agy@ asks for a model's answers: the Gemini API, with a made-up key (@GEMINI_API_KEY@, @GOOGLE_GEMINI_BASE_URL@), and Google's Code Assist, with a made-up login ('login', @CLOUD_CODE_URL@), whose requests and answers are the API's in an envelope. So nobody needs an account and the requests the CLI makes of the model can be read. It keeps every one.
--
-- What the model says is what the last user message says, which the CLI gives the model as it is, and follows with notices of its own on a resumed conversation: @echo TEXT@, @think TEXT@ (a thought, then the text), @tool NAME JSON | NAME JSON …@ (all the calls in one answer, of the request's tools) and @rawtool NAME JSON@ (a call of a tool of the CLI's, by its own name), @signed@ before any of these (each part of the answer has a thought signature of its own), @streamed TEXT@ (a thought and the text in pieces, then an empty part with a thought signature, each an event of its own), and for a request whose last message is the results of calls, their text. A request that offers no tools is the CLI's own, for the title of the conversation, and is answered with a title.
--
-- Some words make the API fail or stop the model in other ways: @finish REASON TEXT@ (the answer ends with that finish reason), @blocked@ (no answer, the prompt is blocked for safety) and @status N@ (the HTTP status N, with an error as the API writes it). @usage N@ before any of the others makes the answer report N prompt tokens.
module FakeGemini (
    Gemini (..),
    withGemini,
    login,
    requests,
    requestBodies,
    toolNames,
    declaration,
    toolResponses,
    systemText,
    messageTexts,
    thoughtSignature,
) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.ByteString.Lazy.Char8 qualified as ByteString.Lazy.Char8
import Data.Foldable qualified as Foldable
import Data.IORef qualified as IORef
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Network.HTTP.Types qualified as HTTP
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp

-- | A running stand-in: its port and the requests it has been sent.
data Gemini = Gemini {port :: Int, sent :: IORef.IORef [Aeson.Value], sentBodies :: IORef.IORef [ByteString.ByteString]}

-- | Runs the action with a stand-in on a port of its own.
withGemini :: (Gemini -> IO a) -> IO a
withGemini action = do
    sent <- IORef.newIORef []
    sentBodies <- IORef.newIORef []
    Warp.testWithApplication (pure (application sent sentBodies)) \port -> action Gemini{port, sent, sentBodies}

-- | The file of a Google login, as the CLI keeps it in @.gemini/antigravity-cli/antigravity-oauth-token@.
login :: Aeson.Value
login = Aeson.object ["auth_method" .= ("consumer" :: Text), "token" .= Aeson.object ["access_token" .= ("not-a-token" :: Text), "refresh_token" .= ("not-a-token" :: Text), "token_type" .= ("Bearer" :: Text), "expiry" .= ("2100-01-01T00:00:00Z" :: Text)]]

-- | What Code Assist answers about the account: its project, its models by thinking level (a request's levels end at HIGH there; what Google lists for xhigh isn't recorded), and the experiments that have the CLI read the MCP servers, skills and the like it is configured with. The CLI does without the rest.
account :: Text -> Maybe Aeson.Value
account = \case
    "loadCodeAssist" -> Just $ Aeson.object ["currentTier" .= Aeson.object ["id" .= ("free-tier" :: Text)], "cloudaicompanionProject" .= ("project" :: Text)]
    "fetchAvailableModels" -> Just $ Aeson.object ["models" .= Aeson.object [Aeson.Key.fromText model .= facts model place level | (place, (model, level)) <- zip [0 ..] models], "defaultAgentModelId" .= ("gemini-3.8-flash-medium" :: Text), "agentModelSorts" .= [Aeson.object ["displayName" .= ("Recommended" :: Text), "groups" .= [Aeson.object ["modelIds" .= map fst models]]]]]
    "listExperiments" -> Just $ Aeson.object ["flags" .= [Aeson.object ["name" .= ("enable-customization-kind-" <> kind :: Text), "boolValue" .= True] | kind <- ["agent", "hooks", "mcp", "plugin", "rule", "skill", "workflow"]]]
    _ -> Nothing
  where
    models = [(base <> "-" <> name, level) | base <- ["gemini-3.8-flash", "gemini-4-neon"], (name, level) <- [("low", 1), ("medium", 2), ("high", 3), ("xhigh", 3)]] <> [("gemini-helium-low", 1)] :: [(Text, Int)]
    facts model place level =
        Aeson.object
            [ "displayName" .= model
            , "model" .= ("MODEL_PLACEHOLDER_M" <> Text.pack (show (400 + place :: Int)))
            , "thinkingLevel" .= level
            , "apiProvider" .= ("API_PROVIDER_GOOGLE_GEMINI" :: Text)
            , "modelProvider" .= ("MODEL_PROVIDER_GOOGLE" :: Text)
            , "maxTokens" .= (1048576 :: Int)
            , "maxOutputTokens" .= (65536 :: Int)
            , "supportsImages" .= True
            , "supportsThinking" .= True
            , "quotaInfo" .= Aeson.object ["remainingFraction" .= (1 :: Int), "resetTime" .= ("2100-01-01T00:00:00Z" :: Text)]
            ]

-- | The requests for a model's answer that the stand-in has been sent, oldest first, as the JSON the CLI wrote, out of its envelope, whose @model@ it keeps, and with the URL path as @path@.
requests :: Gemini -> IO [Aeson.Value]
requests gemini = IORef.readIORef gemini.sent

-- | The bodies of the requests the stand-in has been sent, oldest first, as the CLI wrote them.
requestBodies :: Gemini -> IO [ByteString.ByteString]
requestBodies gemini = IORef.readIORef gemini.sentBodies

-- | What the thought signatures of an answer to a @signed@ or @streamed@ prompt start with.
thoughtSignature :: Text
thoughtSignature = "c2lnbmF0dXJl"

-- | The names of the tools that a request offers the model.
toolNames :: Aeson.Value -> [Text]
toolNames request = Maybe.fromMaybe [] (Aeson.Types.parseMaybe (Aeson.withObject "request" \object -> object Aeson..:? "tools" Aeson..!= [] >>= fmap concat . traverse (Aeson.withObject "group" \group -> group Aeson..:? "functionDeclarations" Aeson..!= [] >>= traverse (Aeson.withObject "declaration" (Aeson..: "name")))) request)

-- | The declaration of the tool of that name in a request, as the CLI wrote it.
declaration :: Text -> Aeson.Value -> Maybe Aeson.Value
declaration name request = case request of
    Aeson.Object object | Just (Aeson.Array groups) <- Aeson.KeyMap.lookup "tools" object -> Maybe.listToMaybe [found | Aeson.Object group <- Foldable.toList groups, Just (Aeson.Array declarations) <- [Aeson.KeyMap.lookup "functionDeclarations" group], found@(Aeson.Object fields) <- Foldable.toList declarations, Aeson.KeyMap.lookup "name" fields == Just (Aeson.String name)]
    _ -> Nothing

-- | What each result of a call in a request says, as the CLI wrote it, oldest first.
toolResponses :: Aeson.Value -> [Aeson.Value]
toolResponses request = case request of
    Aeson.Object object | Just (Aeson.Array contents) <- Aeson.KeyMap.lookup "contents" object -> [response | Aeson.Object content <- Foldable.toList contents, Just (Aeson.Array parts) <- [Aeson.KeyMap.lookup "parts" content], Aeson.Object part <- Foldable.toList parts, Just (Aeson.Object function) <- [Aeson.KeyMap.lookup "functionResponse" part], Just response <- [Aeson.KeyMap.lookup "response" function]]
    _ -> []

-- | The text of the system instruction of a request.
systemText :: Aeson.Value -> Text
systemText request = Maybe.fromMaybe "" (Aeson.Types.parseMaybe (Aeson.withObject "request" \object -> object Aeson..: "systemInstruction" >>= Aeson.withObject "instruction" (Aeson..: "parts") >>= fmap Text.concat . traverse (Aeson.withObject "part" (\part -> part Aeson..:? "text" Aeson..!= ""))) request)

-- | Each message of a request as its role and what its parts hold: their text, and the name of a call or of the call a result answers.
messageTexts :: Aeson.Value -> [(Text, [Text])]
messageTexts request = case request of
    Aeson.Object object | Just (Aeson.Array contents) <- Aeson.KeyMap.lookup "contents" object -> [(role content, partsOf content) | content <- Foldable.toList contents]
    _ -> []
  where
    role content = Maybe.fromMaybe "" (Aeson.Types.parseMaybe (Aeson.withObject "content" (Aeson..: "role")) content)
    partsOf content = Maybe.fromMaybe [] (Aeson.Types.parseMaybe (Aeson.withObject "content" \object -> object Aeson..: "parts" >>= traverse part) content)
    part = Aeson.withObject "part" \object ->
        case (Aeson.KeyMap.lookup "text" object, Aeson.KeyMap.lookup "functionCall" object, Aeson.KeyMap.lookup "functionResponse" object) of
            (Just (Aeson.String text), _, _) -> pure text
            (_, Just call, _) -> ("call " <>) <$> Aeson.withObject "call" (Aeson..: "name") call
            (_, _, Just response) -> ("result " <>) . Text.Encoding.decodeUtf8 . ByteString.Lazy.toStrict . Aeson.encode <$> pure response
            _ | Just (Aeson.Object inline) <- Aeson.KeyMap.lookup "inlineData" object -> ("image " <>) <$> inline Aeson..: "mimeType"
            _ -> pure ""

application :: IORef.IORef [Aeson.Value] -> IORef.IORef [ByteString.ByteString] -> Wai.Application
application sent sentBodies request respond = do
    body <- Wai.strictRequestBody request
    case Text.stripPrefix "/v1internal:" path of
        Just method | method /= "streamGenerateContent" -> respond (maybe (Wai.responseLBS HTTP.status404 [] "") (Wai.responseLBS HTTP.status200 [(HTTP.hContentType, "application/json")] . Aeson.encode) (account method))
        enveloped -> do
            let parsed = case (enveloped, Aeson.decode body) of
                    (Just _, Just (Aeson.Object envelope)) | Just (Aeson.Object object) <- Aeson.KeyMap.lookup "request" envelope -> withPath (maybe id (Aeson.KeyMap.insert "model") (Aeson.KeyMap.lookup "model" envelope) object)
                    (Nothing, Just (Aeson.Object object)) -> withPath object
                    _ -> Aeson.Null
            IORef.atomicModifyIORef' sent \earlier -> (earlier <> [parsed], ())
            IORef.atomicModifyIORef' sentBodies \earlier -> (earlier <> [ByteString.Lazy.toStrict body], ())
            respond (reply (maybe id (\_ response -> Aeson.object ["response" .= response]) enveloped) (answer parsed))
  where
    path = Text.Encoding.decodeUtf8 (Wai.rawPathInfo request)
    withPath = Aeson.Object . Aeson.KeyMap.insert "path" (Aeson.String path)
    reply envelope Reply{status, tokens, finish, parts, blockReason, streamed}
        | status /= 200 = Wai.responseLBS (HTTP.mkStatus status "") [(HTTP.hContentType, "application/json")] (Aeson.encode (Aeson.object ["error" .= Aeson.object ["code" .= status, "message" .= ("stand-in failure" :: Text), "status" .= ("UNAVAILABLE" :: Text)]]))
        | otherwise = Wai.responseLBS HTTP.status200 [(HTTP.hContentType, "text/event-stream")] (foldMap chunk outcomes)
      where
        chunk outcome = ByteString.Lazy.Char8.pack "data: " <> Aeson.encode (envelope (Aeson.object (outcome <> ["usageMetadata" .= usage]))) <> ByteString.Lazy.Char8.pack "\r\n\r\n"
        outcomes = case blockReason of
            Just why -> [["promptFeedback" .= Aeson.object ["blockReason" .= why]]]
            Nothing
                | streamed -> [candidate [part] [] | part <- init parts] <> [candidate [last parts] ["finishReason" .= finish]]
                | otherwise -> [candidate parts ["finishReason" .= finish]]
        candidate said ending = ["candidates" .= [Aeson.object (["content" .= Aeson.object ["role" .= ("model" :: Text), "parts" .= said], "index" .= (0 :: Int)] <> ending)]]
        usage = Aeson.object ["promptTokenCount" .= tokens, "cachedContentTokenCount" .= (40 :: Int), "candidatesTokenCount" .= (5 :: Int), "totalTokenCount" .= (tokens + 5)]

data Reply = Reply {status :: Int, tokens :: Int, finish :: Text, parts :: [Aeson.Value], blockReason :: Maybe Text, streamed :: Bool}

says :: [Aeson.Value] -> Reply
says parts = Reply{status = 200, tokens = 100, finish = "STOP", parts, blockReason = Nothing, streamed = False}

answer :: Aeson.Value -> Reply
answer request
    | null (toolNames request) = says [text "title"]
    | otherwise = case dropWhile (all ("The following is a <SYSTEM_MESSAGE>" `Text.isPrefixOf`) . snd) (reverse (messageTexts request)) of
        (_, texts) : _
            | any ("result " `Text.isPrefixOf`) texts -> says [text ("got: " <> Text.intercalate "," [result | result <- texts, "result " `Text.isPrefixOf` result])]
            | otherwise -> command (Text.intercalate "\n" texts)
        [] -> says [text "nothing"]
  where
    text words' = Aeson.object ["text" .= (words' :: Text)]
    command user = case Text.words user of
        "echo" : _ -> says [text (Text.drop 5 user)]
        "think" : _ -> says [Aeson.object ["text" .= ("hm" :: Text), "thought" .= True], text (Text.drop 6 user)]
        "tool" : _ -> says [call ("mcp_relayer_" <> name) arguments | (name, arguments) <- calls (Text.drop 5 user)]
        "signed" : _ -> let reply = command (Text.strip (Text.drop 6 user)) in reply{parts = zipWith signed [0 ..] reply.parts}
        "streamed" : _ -> let said = Text.splitOn " " (Text.drop 9 user) in (says ([Aeson.object ["text" .= word, "thought" .= True] | word <- ["h", "m" :: Text]] <> [text (word <> " ") | word <- said] <> [signed 0 (text "")])){streamed = True}
        "rawtool" : _ -> says [call name arguments | (name, arguments) <- calls (Text.drop 8 user)]
        "usage" : count : _ -> (command (Text.strip (Text.drop (Text.length count + 6) user))){tokens = read (Text.unpack count)}
        "finish" : reason : _ -> (says [text words' | let words' = Text.strip (Text.drop (Text.length reason + 7) user), not (Text.null words')]){finish = reason}
        "blocked" : _ -> (says []){blockReason = Just "SAFETY"}
        "status" : code : _ -> (says []){status = read (Text.unpack code)}
        _ -> says [text ("heard: " <> user)]
    signed place = \case
        Aeson.Object part -> Aeson.Object (Aeson.KeyMap.insert "thoughtSignature" (Aeson.String (thoughtSignature <> signatureOf place)) part)
        other -> other
    signatureOf :: Int -> Text
    signatureOf place = Text.justifyRight 4 'A' (Text.pack (show (100 * length (messageTexts request) + place)))
    call name arguments = Aeson.object ["functionCall" .= Aeson.object ["name" .= name, "args" .= arguments]]
    calls listed = [(name, Maybe.fromMaybe (Aeson.object []) (Aeson.decodeStrict (Text.Encoding.encodeUtf8 (Text.strip rawInput)))) | piece <- Text.splitOn "|" listed, let (name, rawInput) = Text.breakOn " " (Text.strip piece), not (Text.null name)]
