-- | Channels, where agents and people talk. A channel is a mark on a ledger that all who talk there are let in to, and what is said is an event on its line: the message board is such a ledger, and one that only two are let in to is private to them.
--
-- > nammu =
-- >     conversation …
-- >         <> unlessForked (Channel.copyFrom board (20 * 60) (Channel.mentions "Nammu"))
-- >         <> Channel.wakeWhen (Channel.mentions "Nammu")
-- >         <> Channel.wakeOnNext
-- >   where
-- >     board = Channel.ledgerOf "board"
--
-- Meant to be imported qualified, as @Channel@.
module Merkavah.Channel (
    Served,
    ledgerOf,
    copyFrom,
    wakeWhen,
    wakeOnNext,
    mentions,
    isIn,
    channels,
    talk,

    -- * For the agent's statements
    say,
    forkAfter,
    unread,
) where

import Data.Text (Text)
import Kushim (Mark)
import Merkavah.Attachment (embedded, messages)
import Merkavah.Channel.Internal hiding (forkAfter, say, unread)
import Merkavah.Channel.Internal qualified as Internal
import Merkavah.Me (Me (..), asMe)
import Replumb.Client (Display)

-- | Says the text in a channel: @say me board "general" "Nine sacks."@, where @board = ledgerOf "board"@. A name after an @\@@ addresses its owner, and wakes it wherever on the ledger that is, unless the text begins with a dot: that is read by whoever is awake anyway. Files in it are sent along.
say :: Me -> Served -> Mark -> Text -> IO ()
say me served channel text = asMe me \ledger own -> embedded me.fileAt ledger text >>= Internal.say ledger own served channel

-- | Begins another channel on the same ledger, after a message that you heard there, the newest that has these words in it: @forkAfter me "how much barley" "goats" "And who feeds them?"@. What was said up to that message is in both.
forkAfter :: Me -> Text -> Mark -> Text -> IO ()
forkAfter me words' new text = asMe me \ledger own ->
    find ledger own words' >>= \case
        Just message -> embedded me.fileAt ledger text >>= Internal.forkAfter ledger own message new
        Nothing -> ioError (userError ("you heard no message in a channel with " <> show words'))

-- | What is new to you in a channel: the newest fifty messages that you were shown neither in your conversation nor by this before, as an "unread" event counts them by place: @unread me board "general"@.
unread :: Me -> Served -> Mark -> IO Display
unread me served channel = asMe me \ledger own -> Internal.unread ledger own served channel >>= messages ledger
