{-# OPTIONS_GHC -Wno-orphans #-}

-- | Looks things up in the agent's own past: what was said, read and done on its branch, and its memories.
--
-- Meant to be imported qualified, as @Memory@.
module Merkavah.Memory (search, latest, around, Hit (..), Around (..)) where

import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Here (here)
import Merkavah.Memory.Search (Around (..), Hit (..))
import Merkavah.Memory.Search qualified as Search
import Replumb.Display (Display (..), ToDisplay (..))

-- | The ten that fit best. All the words have to be there; @"a phrase"@, @tari*@ and @OR@ work, and all else is text: @rye-tariff@ is a word. What an event's first line says counts too, such as its name, its day and who said it: @Memory.search "by=enki tariff 2026-12"@.
search :: Text -> IO [Hit]
search query = here \ledger own -> Search.search ledger own query

-- | The ten newest that fit, newest first.
latest :: Text -> IO [Hit]
latest query = here \ledger own -> Search.latest ledger own query

-- | The event of this name, whole, with the five before and after it in short. Where several have the name it is the newest, and the others are listed after it with their longer names.
around :: Text -> IO Around
around name = here \ledger own -> Search.around ledger own name >>= maybe (ioError (userError ("nothing here has the name " <> Text.unpack name))) pure

instance ToDisplay Hit where
    toDisplay hit = pure (Plain (hit.header <> "\n  " <> hit.excerpt))

instance ToDisplay Around where
    toDisplay found = do
        before <- toDisplay found.before
        after <- toDisplay found.after
        pure (Stack ([before, Plain (Text.intercalate "\n  " (found.event.header : Text.lines found.event.text)), after] <> [Plain (Text.intercalate "\n  " ("others of that name:" : map (.header) found.namesakes)) | not (null found.namesakes)]))
