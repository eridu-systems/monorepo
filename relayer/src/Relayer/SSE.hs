-- | Server-sent events whose data is JSON.
--
-- Meant to be imported qualified, as @SSE@.
module Relayer.SSE (
    heard,
    event,
) where

import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy

-- | The data of the bytes' whole lines, and the unfinished line after them.
heard :: ByteString -> ([Aeson.Value], ByteString)
heard bytes = ([value | line <- ByteString.Char8.lines whole, Just json <- [ByteString.stripPrefix "data:" line], Just value <- [Aeson.decodeStrict json]], unfinished)
  where
    (whole, unfinished) = ByteString.Char8.spanEnd (/= '\n') bytes

-- | An event without a name.
event :: Aeson.Value -> ByteString
event value = "data: " <> ByteString.Lazy.toStrict (Aeson.encode value) <> "\n\n"
