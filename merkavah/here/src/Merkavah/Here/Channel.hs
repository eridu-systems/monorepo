-- | What an agent's statements can do in the channels of a ledger that somebody serves, such as the message board.
--
-- Imported qualified in a session, as @Channel@.
module Merkavah.Here.Channel (Served, ledgerOf, say, forkAfter, unread) where

import Data.Text (Text)
import Kushim (Mark)
import Merkavah.Channel (Served, ledgerOf)
import Merkavah.Channel qualified as Channel
import Merkavah.Here (here)
import Merkavah.Here.Pictures (embedded, messages)
import Replumb.Display (Display)

-- | Says the text, which is Markdown, in a channel: @say board "general" "Nine sacks."@, where @board = ledgerOf "board"@. A name after an @\@@ addresses its owner, and wakes it wherever on the ledger that is. A picture in it, or a part of one, is sent along as with @tell@.
say :: Served -> Mark -> Text -> IO ()
say served channel text = here \ledger own -> embedded ledger text >>= Channel.say ledger own served channel

-- | Begins another channel on the same ledger, after a message that you heard there, the newest that has these words in it: @forkAfter "how much barley" "goats" "And who feeds them?"@. What was said up to that message is in both.
forkAfter :: Text -> Mark -> Text -> IO ()
forkAfter words' new text = here \ledger own ->
    Channel.find ledger own words' >>= \case
        Just message -> embedded ledger text >>= Channel.forkAfter ledger own message new
        Nothing -> ioError (userError ("you heard no message in a channel with " <> show words'))

-- | What is new to you in a channel: the newest fifty messages that you were shown neither in your conversation nor by this before, as an "unread" event counts them by place: @unread board "general"@.
unread :: Served -> Mark -> IO Display
unread served channel = here \ledger own -> Channel.unread ledger own served channel >>= messages ledger
