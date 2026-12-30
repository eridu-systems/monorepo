-- | A model as an agent uses it.
module Merkavah.Model (Model (..), LateResults (..), EffortChange (..), model) where

import Data.Text (Text)
import Data.Time (NominalDiffTime)
import Merkavah.Inference (Effort (Medium), Endpoint, Thoughts (Summaries))

-- | Where a model is asked, and what an agent has to know to spend its context and its prompt cache well.
data Model = Model
    { endpoint :: Endpoint
    , name :: Text
    , effort :: Effort
    , thoughts :: Thoughts
    , limit :: Int
    -- ^ The tokens that a request may have before the agent rewrites it, from its folds and its recent past, at two fifths of these.
    , cached :: NominalDiffTime
    -- ^ How long the API's prompt cache keeps a request.
    , lateResults :: LateResults
    , effortChange :: EffortChange
    , before :: (Text -> IO ()) -> IO ()
    -- ^ Runs before each request that a conversation or a fold makes, and holds that back until it is done. What it waits for it says with what it is given, and a conversation's branch has that until the request.
    }

-- | What becomes of a call that still runs when the agent is woken, by what the model at this endpoint can take. A change between the last two takes effect when a request is rewritten.
data LateResults
    = -- | The turn waits for it.
      Unsupported
    | -- | The turn goes on, and the model is told the result as a message.
      Emulated
    | -- | The turn goes on, and the result is the call's own, by the Messages API's async tools: Claude from Opus 4.8 and the 5s on, and through relayer GPT-6 too.
      Native
    deriving (Eq, Show)

-- | What another effort does to the prompt cache. One that loses anything waits until a request is rewritten.
data EffortChange = Keeps | Loses
    deriving (Eq, Show)

-- | The model at a medium effort, with a limit of 400,000 tokens, summaries of its thoughts, a cache of an hour and emulated late results.
model :: Endpoint -> Text -> Model
model endpoint name = Model{endpoint, name, effort = Medium, thoughts = Summaries, limit = 400_000, cached = 3600, lateResults = Emulated, effortChange = Loses, before = \_ -> pure ()}
