-- | What the endpoint of an API says of a model itself: the requests that ask each server that tells, and how each reads its answer. An answer that has none of the facts, or that isn't the server's, is no answer, so the requests are tried until one gives some.
--
-- What each server has (the tests' fixtures are from its documentation):
--
-- - Anthropic, @GET /v1/models/{id}@: @max_input_tokens@, @max_tokens@ (the most of a reply), @capabilities.effort@ (a @supported@ for each of @low@ to @max@).
-- - Gemini, @GET /v1beta/models/{id}@: @inputTokenLimit@, @outputTokenLimit@; @thinking@ is a boolean, no levels.
-- - llama-server, @GET /props@: @default_generation_settings.n_ctx@ (the window of one slot, as @--ctx-size@ is shared by the @--parallel@ slots; @n_ctx_train@ of @GET /v1/models@ is the trained one, not the served one), @chat_template_caps.reasoning_effort_levels@.
-- - vLLM and SGLang, @GET /v1/models@: @max_model_len@ of each model. SGLang also has @GET /v1/models/{id}@.
-- - Text Generation Inference, @GET /info@: @max_input_tokens@ and @max_total_tokens@ (the prompt, and the prompt with the reply). The prompt's is the window used.
-- - LM Studio documents only @max_context_length@, the trained length, which a model is not loaded with unless asked, so it is not asked.
-- - Ollama, @POST /api/show@: the @num_ctx@ line of @parameters@ when the Modelfile sets one, which is what it serves; @model_info@'s @<architecture>.context_length@ is the trained length, and the default @num_ctx@ is not reported.
-- - OpenAI, and the servers that copy its list, say nothing but the ID.
--
-- Meant to be imported qualified, as @Endpoint@.
module Merkavah.Inference.Metadata.Endpoint (
    Probe (..),
    probes,
) where

import Data.Aeson ((.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString (ByteString)
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import Merkavah.Inference.Metadata (Metadata (..))
import Merkavah.Inference.Metadata qualified as Metadata
import Merkavah.Inference.Request qualified as Request
import Network.HTTP.Types qualified as HTTP.Types
import Text.Read qualified as Read
import Text.Regex.TDFA ((=~))

-- | A request that a server may answer with facts of the model, and how to read its answer.
data Probe = Probe
    { method :: HTTP.Types.Method
    , url :: Text.Text
    , headers :: HTTP.Types.RequestHeaders
    , body :: Maybe Aeson.Value
    , understand :: Aeson.Value -> Maybe Metadata
    }

-- | The requests to make of the API's endpoint for the model, in order, with the API's key sent in each way the servers read it.
probes :: Request.Endpoint -> ByteString -> Text.Text -> [Probe]
probes endpoint key model = case endpoint.kind of
    Request.Messages -> [get (base <> "/models/" <> model) anthropic]
    Request.ChatCompletions ->
        [ get (root base <> "/props") llamaServer
        , get (root base <> "/info") textGenerationInference
        , (get (root base <> "/api/show") ollama){method = HTTP.Types.methodPost, body = Just (Aeson.object ["model" .= model])}
        , get (base <> "/models") (listed model)
        ]
            <> [get (native <> "/models/" <> model) gemini | Just native <- [Text.stripSuffix "/openai" (Text.dropWhileEnd (== '/') base)]]
  where
    base = endpoint.url
    root address = Maybe.fromMaybe address (Text.stripSuffix "/v1" (Text.dropWhileEnd (== '/') address))
    get url understand =
        Probe
            { method = HTTP.Types.methodGet
            , url
            , headers = [("x-api-key", key), ("anthropic-version", "2023-06-01"), ("authorization", "Bearer " <> key), ("x-goog-api-key", key), ("content-type", "application/json")]
            , body = Nothing
            , understand
            }

reading :: (Aeson.Object -> Aeson.Types.Parser Metadata) -> Aeson.Value -> Maybe Metadata
reading parse value = case Aeson.Types.parseMaybe (Aeson.withObject "model" parse) value of
    Just facts | facts /= mempty -> Just facts
    _ -> Nothing

inside :: (Aeson.FromJSON value) => Maybe Aeson.Object -> Aeson.Key -> Aeson.Types.Parser (Maybe value)
inside = maybe (const (pure Nothing)) (.:?)

anthropic :: Aeson.Value -> Maybe Metadata
anthropic = reading \model -> do
    window <- model .:? "max_input_tokens"
    maxOutput <- model .:? "max_tokens"
    capabilities <- model .:? "capabilities"
    effort <- capabilities `inside` "effort"
    let supported = [Aeson.Key.toText level | Just levels <- [effort], (level, Aeson.Object detail) <- KeyMap.toList levels, KeyMap.lookup "supported" detail == Just (Aeson.Bool True)]
    pure mempty{window, maxOutput, efforts = Metadata.effortsNamed supported}

gemini :: Aeson.Value -> Maybe Metadata
gemini = reading \model -> do
    window <- model .:? "inputTokenLimit"
    maxOutput <- model .:? "outputTokenLimit"
    pure mempty{window, maxOutput}

llamaServer :: Aeson.Value -> Maybe Metadata
llamaServer = reading \props -> do
    settings <- props .:? "default_generation_settings"
    window <- settings `inside` "n_ctx"
    capabilities <- props .:? "chat_template_caps"
    levels <- capabilities `inside` "reasoning_effort_levels"
    pure mempty{window, efforts = levels >>= Metadata.effortsNamed}

textGenerationInference :: Aeson.Value -> Maybe Metadata
textGenerationInference = reading \info -> do
    window <- info .:? "max_input_tokens"
    pure mempty{window}

ollama :: Aeson.Value -> Maybe Metadata
ollama = reading \shown -> do
    parameters <- shown .:? "parameters"
    pure mempty{window = parameters >>= contextLine . Text.unpack}
  where
    contextLine :: String -> Maybe Int
    contextLine parameters = case parameters =~ ("(^|\n)num_ctx[ \t]+([0-9]+)" :: String) :: (String, String, String, [String]) of
        (_, _ : _, _, [_, digits]) -> Read.readMaybe digits
        _ -> Nothing

listed :: Text.Text -> Aeson.Value -> Maybe Metadata
listed model = reading \list -> do
    models <- list .: "data"
    case [entry | entry <- models, KeyMap.lookup "id" entry == Just (Aeson.String model)] of
        entry : _ -> do
            window <- entry .:? "max_model_len"
            pure mempty{window}
        [] -> pure mempty
