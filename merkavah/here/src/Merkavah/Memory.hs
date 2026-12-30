-- | "Merkavah.Memory.Search" as it was before its functions took the agent. It goes with "Merkavah.Here".
--
-- Meant to be imported qualified, as @Memory@.
module Merkavah.Memory (search, latest, around, Hit (..), Around (..)) where

import Data.Text (Text)
import Merkavah.Memory.Search (Around (..), Hit (..))
import Merkavah.Memory.Search qualified as Search
import Merkavah.Session (current)

-- | The ten that fit best. All the words have to be there; @"a phrase"@, @tari*@ and @OR@ work, and all else is text: @rye-tariff@ is a word. What an event's first line says counts too, such as its name, its day and who said it: @Memory.search "by=enki tariff 2026-12"@.
search :: Text -> IO [Hit]
search query = current >>= (`Search.search` query)
{-# DEPRECATED search "search me, of Merkavah.Memory.Search" #-}

-- | The ten newest that fit, newest first.
latest :: Text -> IO [Hit]
latest query = current >>= (`Search.latest` query)
{-# DEPRECATED latest "latest me, of Merkavah.Memory.Search" #-}

-- | The event of this name, whole, with the five before and after it in short. Where several have the name it is the newest, and the others are listed after it with their longer names.
around :: Text -> IO Around
around name = current >>= (`Search.around` name)
{-# DEPRECATED around "around me, of Merkavah.Memory.Search" #-}
