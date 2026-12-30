-- | What the Antigravity CLI is run with besides its arguments, as merkavah runs it for an agent (@Merkavah.Model.Backend.Antigravity.Configuration@). It is the conversation file that gives the model its system prompt, the MCP server that gives it the request's tools, and the environment. What the CLI makes of each, as its requests to a stand-in for the Gemini API show:
--
-- - The CLI is run without @--agent@. A conversation that it resumes (@session/load@, "Relayer.Antigravity.Conversation") has the model's request carry the system prompt of the conversation's record alone and none of the CLI's built-in tools but @manage_task@, @list_resources@ and @read_resource@; a new session (@session/new@) has the CLI's own prompt of 16 KB and fifteen built-in tools, with or without an @agent.md@.
-- - An MCP server's tools are lazy, called through @call_mcp_tool@, unless eager: an eager tool is the model's @mcp_SERVER_TOOL@. A tool is eager if its @tools@ entry in @mcp_config.json@ says so. Tools that a server of @session/load@ lists are lazy, but the server must be passed there too: the CLI answers it only once it has connected to it.
-- - The model's output limit is the model's own (65536 tokens with an API key, what the service lists with a Google login) whatever the request says, unless the CLI is the patched one of @nix/agy.nix@, which takes a smaller one from the file 'outputLimitFile' of its working directory.
-- - A call to a tool is given 180 seconds, whatever the server's configuration says, unless the CLI is the patched one of @nix/agy.nix@, which gives it ten years.
-- - @AGY_CLI_DISABLE_SAFETY_FILTERING@ makes the CLI send a safety setting for the harm category of dangerous content; the patched CLI of @nix/agy.nix@ sends one for each of the five categories, all at BLOCK_NONE.
--
-- Meant to be imported qualified, as @Options@.
module Relayer.Antigravity.Options (
    homeDirectory,
    sessionsDirectory,
    answersFile,
    modelSlug,
    outputLimitFile,
    mcpConfiguration,
    environment,
    userConfiguration,
) where

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Aeson.Key
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Relayer.Antigravity.Acp qualified as Acp
import Relayer.Messages qualified as Messages
import System.FilePath ((</>))

-- | The CLI's @HOME@, where it keeps its login and its conversations (@.gemini@).
homeDirectory :: FilePath -> FilePath
homeDirectory stateDirectory = stateDirectory </> "agy"

-- | The directory of each session's working directory, which holds its MCP configuration.
sessionsDirectory :: FilePath -> FilePath
sessionsDirectory stateDirectory = homeDirectory stateDirectory </> "sessions"

-- | The file of the model's answers that conversations are seeded with ("Relayer.Antigravity.Answers").
answersFile :: FilePath -> FilePath
answersFile stateDirectory = homeDirectory stateDirectory </> "answers.db"

-- | The model the CLI is asked for, @BASE-LEVEL@: its models are listed by thinking level (@agy models@), and a slug that carries one conflicts with another @--effort@. The request's effort is the level (@max@ is @xhigh@). Without one, thinking that the request disables is the lowest level and a budget is the level it fits (up to 2048 tokens low, up to 16384 medium, more high: the CLI has levels and no budgets), and otherwise it is medium. A model or a level the CLI doesn't list is refused when it is set.
modelSlug :: Text -> Messages.Thinking -> Maybe Messages.Effort -> Text
modelSlug base thinking effort =
    base <> "-" <> case (effort, thinking) of
        (Just Messages.Max, _) -> "xhigh"
        (Just other, _) -> Messages.effortName other
        (Nothing, Messages.ThinkingDisabled) -> "low"
        (Nothing, Messages.ThinkingBudget budget)
            | budget <= 2048 -> "low"
            | budget <= 16384 -> "medium"
            | otherwise -> "high"
        (Nothing, Messages.ThinkingDefault) -> "medium"

-- | The file of the CLI's working directory that holds the limit of the model's output in tokens, which the patched CLI of @nix/agy.nix@ reads each time it makes a request of the model: a smaller number than the model's own limit replaces it, and no file leaves it.
outputLimitFile :: FilePath
outputLimitFile = "max-output-tokens"

-- | The MCP servers of the session: the shim, which the CLI waits for as long as it takes to start (@timeoutSeconds@ of -1), and whose tools are all eager.
mcpConfiguration :: Acp.Shim -> [Messages.Tool] -> Aeson.Value
mcpConfiguration shim tools =
    Aeson.object
        [ "mcpServers"
            .= Aeson.object
                [ Aeson.Key.fromText Acp.serverName
                    .= Aeson.object
                        [ "command" .= shim.command
                        , "args" .= shim.arguments
                        , "tools" .= Aeson.object [Aeson.Key.fromText tool.name .= Aeson.object ["eager" .= True] | tool <- tools]
                        , "timeoutSeconds" .= (-1 :: Int)
                        ]
                ]
        ]

-- | What the CLI reads of its home besides its login, which adds to what the session's own files say: global MCP servers, plugins, rules and skills, which add tools to the model's request or reach its prompt, and settings, hooks and commands, which run programs of the user's. Each is removed before a session, as the CLI starts with what it finds.
userConfiguration :: [FilePath]
userConfiguration =
    [ ".gemini" </> "config"
    , ".gemini" </> "AGENTS.md"
    , ".gemini" </> "GEMINI.md"
    , ".gemini" </> "settings.json"
    , ".gemini" </> "commands"
    , ".gemini" </> "skills"
    , ".gemini" </> "extensions"
    , ".gemini" </> "antigravity-cli" </> "settings.json"
    , ".gemini" </> "antigravity-cli" </> "hooks.json"
    , ".gemini" </> "antigravity-cli" </> "mcp_config.json"
    , ".gemini" </> "antigravity-cli" </> "skills"
    ]

-- | The CLI's whole environment, given relayer's own and the CLI's home: what it inherits, its credentials (the Gemini API key, for a CLI that has no login), no updating of itself, and one retry of a failed request to the model (by default it still retries a 429 after 90 seconds).
environment :: [(String, String)] -> FilePath -> Map.Map String String
environment inherited home =
    Map.unions
        [ Map.fromList [(name, value) | (name, value) <- inherited, name `elem` inheritedVariables || name `elem` credentialVariables]
        , Map.fromList [("HOME", home), ("AGY_CLI_DISABLE_AUTO_UPDATE", "1"), ("AGY_CLI_MODEL_API_MAX_RETRIES", "1"), ("AGY_CLI_DISABLE_SAFETY_FILTERING", "1")]
        ]
  where
    inheritedVariables = ["PATH", "LANG", "LC_ALL", "TZDIR", "LOCALE_ARCHIVE", "NIX_REMOTE", "NIX_SSL_CERT_FILE", "SSL_CERT_FILE", "TZ"]
    credentialVariables = ["GEMINI_API_KEY", "GOOGLE_GEMINI_BASE_URL", "AGY_ADC_AUTH", "GOOGLE_APPLICATION_CREDENTIALS"]
