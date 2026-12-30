-- | What Claude Code is run with besides its arguments: its environment and its settings. They are as merkavah runs it for an agent (@Merkavah.Model.Backend.ClaudeCode.Options@), so that a session behaves the same behind relayer.
--
-- Meant to be imported qualified, as @Options@.
module Relayer.ClaudeCode.Options (
    environment,
    settings,
    configurationDirectory,
    workingDirectory,
) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy.Char8 qualified as ByteString.Lazy.Char8
import Data.Map.Strict qualified as Map
import Relayer.Messages qualified as Messages
import System.FilePath ((</>))

-- | Where Claude Code keeps its state, its login and the transcripts of its sessions.
configurationDirectory :: FilePath -> FilePath
configurationDirectory stateDirectory = stateDirectory </> "claude"

-- | The directory every session runs in, which names the project its transcripts are filed under.
workingDirectory :: FilePath -> FilePath
workingDirectory stateDirectory = stateDirectory </> "work"

-- | The CLI's whole environment, given relayer's own, the token to log in with, if there is one, and whether the process is to go on with the turn that its transcript ends in (@CLAUDE_CODE_RESUME_INTERRUPTED_TURN@: it answers the transcript's last user message without being sent one, however old the transcript is): what it inherits, the credential, a prompt cache that lives an hour, no compaction, not even when the API says the prompt is too long (the client decides what the conversation holds), no tool search or token reminders (they would change what the model sees), no telemetry or remote switches (no feature flags, no GrowthBook), no refusal fallback or retry, which would move a flagged session to another model, or ask the model again, where the client asked for one, no retry of a cut stream as a request without streaming, one retry of a failed request instead of minutes of them, no remapping of a retired model to its successor, and no @ultrathink@ keyword. The MCP tool timeout is off because a tool's result comes from a client that may take as long as it takes, and a tool's description is never cut (the default cuts it at 4096 characters). A request's thinking budget is @MAX_THINKING_TOKENS@ and its @max_tokens@ is @CLAUDE_CODE_MAX_OUTPUT_TOKENS@. Titles of thoughts are a beta, which @ANTHROPIC_BETAS@ asks for. The API's wait tool is @RELAYER_WAIT_TOOL@, which our patch reads.
environment :: [(String, String)] -> Maybe String -> FilePath -> Messages.Thinking -> Messages.Display -> Maybe Int -> Maybe Aeson.Value -> Bool -> Map.Map String String
environment inherited token stateDirectory thinking display maxTokens wait continuing =
    Map.unions
        [ Map.fromList [(name, value) | (name, value) <- inherited, name `elem` inheritedVariables]
        , Map.fromList [(name, value) | (name, value) <- inherited, name `elem` credentialVariables]
        , Map.fromList [(name, value) | continuing, (name, value) <- [("CLAUDE_CODE_RESUME_INTERRUPTED_TURN", "1"), ("CLAUDE_CODE_RESUME_INTERRUPTED_TURN_MAX_AGE_MS", "0")]]
        , Map.fromList [("CLAUDE_CODE_MAX_OUTPUT_TOKENS", show limit) | Just limit <- [maxTokens]]
        , Map.fromList [("RELAYER_WAIT_TOOL", ByteString.Lazy.Char8.unpack (Aeson.encode tool)) | Just tool <- [wait]]
        , Map.fromList [("ANTHROPIC_BETAS", "thinking-display-titles-2026-12-01") | display == Messages.Titles]
        , Map.fromList [("CLAUDE_CODE_OAUTH_TOKEN", value) | Just value <- [token]]
        , Map.fromList case thinking of
            Messages.ThinkingDefault -> []
            Messages.ThinkingDisabled -> [("MAX_THINKING_TOKENS", "0")]
            Messages.ThinkingBudget budget -> [("MAX_THINKING_TOKENS", show budget)]
        , Map.fromList
            [ ("HOME", stateDirectory)
            , ("CLAUDE_CONFIG_DIR", configurationDirectory stateDirectory)
            , ("CLAUDE_CODE_ENTRYPOINT", "relayer")
            , ("CLAUDE_CODE_PROMPT_CACHE_TTL", "1h")
            , ("CLAUDE_CODE_SUBAGENT_PROMPT_CACHE_TTL", "1h")
            , ("DISABLE_COMPACT", "1")
            , -- It takes a model it doesn't know to hold 200,000 tokens and refuses a longer prompt itself, which is for the API to do. It heeds this only with DISABLE_COMPACT.
              ("CLAUDE_CODE_MAX_CONTEXT_TOKENS", "1000000000")
            , ("DISABLE_AUTO_COMPACT", "1")
            , ("ENABLE_TOOL_SEARCH", "false")
            , ("CLAUDE_CODE_TOTAL_TOKENS_REMINDER", "off")
            , ("CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC", "1")
            , ("CLAUDE_CODE_ENABLE_FINE_GRAINED_TOOL_STREAMING", "1")
            , ("CLAUDE_CODE_DISABLE_REFUSAL_FALLBACK", "1")
            , ("CLAUDE_CODE_DISABLE_REFUSAL_RETRY", "1")
            , ("CLAUDE_CODE_DISABLE_NONSTREAMING_FALLBACK", "1")
            , -- CLAUDE_CODE_DISABLE_NONSTREAMING_FALLBACK, CLAUDE_CODE_DISABLE_FEATURE_FLAGS, DISABLE_GROWTHBOOK and
              -- CLAUDE_CODE_DISABLE_ULTRATHINK have no test: the stand-in's requests don't differ without them.
              -- CLAUDE_CODE_DISABLE_EXPERIMENTAL_BETAS would strip the betas the subscription needs, so after a 400 that names a
              -- beta the CLI still sends the request once more without it.
              ("CLAUDE_CODE_MAX_RETRIES", "1")
            , ("CLAUDE_CODE_DISABLE_LEGACY_MODEL_REMAP", "1")
            , ("CLAUDE_CODE_DISABLE_FEATURE_FLAGS", "1")
            , ("DISABLE_GROWTHBOOK", "1")
            , ("CLAUDE_CODE_DISABLE_ULTRATHINK", "1")
            , ("CLAUDE_CODE_MCP_TOOL_IDLE_TIMEOUT", "0")
            , ("CLAUDE_CODE_MAX_MCP_DESCRIPTION_LENGTH", "1000000000")
            ]
        ]
  where
    inheritedVariables = ["PATH", "LANG", "LC_ALL", "TZDIR", "LOCALE_ARCHIVE", "NIX_REMOTE", "NIX_SSL_CERT_FILE", "SSL_CERT_FILE", "TZ"]
    credentialVariables = ["CLAUDE_CODE_OAUTH_TOKEN", "CLAUDE_CODE_SUBSCRIPTION_TYPE", "ANTHROPIC_API_KEY"]

-- | The CLI's settings, as the JSON of its @--settings@: no attribution, no memory of its own, and transcripts kept for good, since it deletes those older than the setting.
settings :: Aeson.Value
settings =
    Aeson.object
        [ "idleCompaction" .= False
        , "attribution" .= False
        , "autoMemoryEnabled" .= False
        , "autoDreamEnabled" .= False
        , "cleanupPeriodDays" .= (100000000 :: Int)
        ]
