-- | What a person is asked before their first conversation.
module Merkavah.Setup.Questions (questions, Plan (..)) where

import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text qualified as Text
import Merkavah.Inference (Kind (..))
import Merkavah.Setup.Asking
import Merkavah.Setup.Computer (Computer (..))
import Merkavah.Setup.Config (Chosen (..))
import Merkavah.Setup.Provider (Accepted (..), Key (..), Local (..), Provider (..), companies, endpoint, tried)
import System.Environment (lookupEnv)

-- | The agent to make, unless there is one already.
newtype Plan = Plan {new :: Maybe Chosen}

questions :: Computer -> Asking Computer Plan
questions computer
    | computer.hasAgents = pure (Plan Nothing)
    | otherwise = do
        wanted <- tick Question{asks = "Where do you want to get models from?", about = "Merkavah is an agent that works with you on this computer. The model that it thinks with is somebody else's, whom you pay for what you use, or runs here.", link = Nothing} [(option, isHere) | (option, isHere, _) <- offers]
        logins <- sequence [asking | (option, _, asking) <- offers, option.called `elem` wanted]
        pure (Plan ((\(provider, accepted) -> Chosen{name = "Merkavah", person = computer.person, endpoint = endpoint provider accepted.key, model = accepted.model}) <$> listToMaybe logins))
  where
    -- what is there comes first, and the first that is wanted has the model that the agent begins with
    offers =
        [(Option provider.called ("by the key in $" <> key.variable), True, (provider,) <$> login computer provider key) | (provider, key) <- withKey]
            <> [(Option local.called ("on this computer, with " <> model), True, pure (there local model, Accepted{url = local.url, model, key = Nothing})) | local@Local{models = model : _} <- computer.locals]
            <> [(Option provider.called "by a key that you make there", False, (provider,) <$> login computer provider key) | (provider, key) <- withoutKey]
            <> [(Option "Another" "by an API that speaks OpenAI's protocol", False, another computer)]
    (withKey, withoutKey) = partition ((`elem` computer.keys) . (.variable) . snd) [(provider, key) | provider@Provider{key = Just key} <- companies computer.anthropic]
    there local model = Provider{called = local.called, url = local.url, model, kind = ChatCompletions, key = Nothing}

another :: Computer -> Asking Computer (Provider, Accepted)
another computer = do
    url <- Text.dropWhileEnd (== '/') <$> write Question{asks = "Where is it?", about = "The address of its API, which often ends in /v1.", link = Nothing} ""
    model <- write Question{asks = "Which model of theirs?", about = "Its name as the API has it.", link = Nothing} ""
    let key = Key{variable = "", page = Nothing, file = "api-key"}
        provider = Provider{called = model, url, model, kind = ChatCompletions, key = Just key}
    (provider,) <$> login computer provider key

-- | Goes on once the provider has answered.
login :: Computer -> Provider -> Key -> Asking Computer Accepted
login computer provider key
    | Just known <- Map.lookup provider.called computer.accepted, known.url == provider.url = pure known
    | key.variable `elem` computer.keys, Nothing <- refusal = Do doing (maybe "" Text.pack <$> lookupEnv (Text.unpack key.variable) >>= fmap (either refuse accept) . try')
    | otherwise = Hide question Hidden{usual = if key.page == Nothing then Just "no key" else Nothing, doing, try = fmap (fmap accept) . try' . Text.strip}
  where
    refusal = Map.lookup provider.called computer.refused
    try' = tried computer.here provider key.file
    accept accepted known = known{accepted = Map.insert provider.called accepted known.accepted}
    refuse why known = known{refused = Map.insert provider.called (case why of Wrong text -> text; Unanswered text -> text) known.refused}
    doing = "Asking " <> provider.called <> " …"
    question =
        Question
            { asks = "Your key for " <> provider.called
            , about = maybe "" (\why -> "The one in $" <> key.variable <> " doesn't do. " <> why <> "\n\n") refusal <> maybe "Its own website has it. Copy it there and paste it here." (const "A long text by which they know who pays. You make one on this page, copy it there and paste it here.") key.page
            , link = key.page
            }
