-- | How this library names itself to the APIs it calls, which some of them ask of a client instead of an HTTP library's name.
--
-- Meant to be imported qualified, as @UserAgent@.
module Merkavah.Inference.UserAgent (userAgent) where

import Data.ByteString (ByteString)

-- | @merkavah/<version>@.
userAgent :: ByteString
userAgent = "merkavah/0.1.0"
