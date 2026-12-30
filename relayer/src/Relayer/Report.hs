-- | What relayer adds to a response, as headers beside the ones the upstream API has. relayer is one pool of accounts from outside, so they are the pool's, for the model of the request and the conversation in it, over the accounts that its context fits. @x-relayer-room-tokens@ is the tokens of the model that they can still take, @x-relayer-refill-tokens-per-hour@ the tokens an hour that they take back, @x-relayer-context-window@ the longest context among them. A number that no account knows is left out. No account is named, and an upstream's @anthropic-ratelimit-*@ headers are not passed on.
--
-- Meant to be imported qualified, as @Report@.
module Relayer.Report (
    headers,
) where

import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.Maybe qualified as Maybe
import Network.HTTP.Types qualified as HTTP
import Relayer.Account (Snapshot (..))
import Relayer.Facts (Facts (..))

-- | The headers for the accounts that could take the conversation.
headers :: [Snapshot] -> [HTTP.Header]
headers pool =
    [("x-relayer-room-tokens", integer (sum rooms)) | not (null rooms)]
        <> [("x-relayer-refill-tokens-per-hour", integer (sum [Maybe.fromMaybe 0 refill | Snapshot{room = Just _, refill} <- pool])) | not (null rooms)]
        <> [("x-relayer-context-window", ByteString.Char8.pack (show (maximum windows))) | not (null windows)]
  where
    rooms = Maybe.catMaybes [room | Snapshot{room} <- pool]
    windows = Maybe.mapMaybe (.facts.contextWindow) pool

integer :: Double -> ByteString.Char8.ByteString
integer = ByteString.Char8.pack . show . (round :: Double -> Integer)
