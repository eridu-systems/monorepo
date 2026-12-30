-- | How this library names itself to the APIs it calls, which some of them ask of a client instead of an HTTP library's name.
--
-- Meant to be imported qualified, as @UserAgent@.
module Merkavah.Inference.UserAgent (userAgent) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.Version qualified as Version
import Paths_merkavah qualified

-- | @merkavah/<version>@.
userAgent :: ByteString
userAgent = "merkavah/" <> ByteString.Char8.pack (Version.showVersion Paths_merkavah.version)
