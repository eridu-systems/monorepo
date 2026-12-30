-- | The APIs that programs and accounts speak.
--
-- Meant to be imported qualified, as @Dialect@.
module Relayer.Dialect (
    Dialect (..),
) where

-- | Anthropic's Messages API, or one of OpenAI's two.
data Dialect = Messages | ChatCompletions | Responses
    deriving (Eq, Show)
