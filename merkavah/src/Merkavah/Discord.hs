-- | Discord, for an agent with a bot of its own.
--
-- > nammu =
-- >     conversation …
-- >         <> unlessForked (Discord.copyFrom (Discord.account "discord-token") (20 * 60) Discord.mentions)
-- >         <> Discord.wakeWhen Discord.mentions
-- >         <> Discord.wakeAfterSpeaking (10 * 60)
--
-- `mentions` is being addressed, and `names`, which can stand beside it, is being talked about.
--
-- Meant to be imported qualified, as @Discord@.
module Merkavah.Discord (
    Account (..),
    account,
    Event (..),
    copyFrom,
    wakeWhen,
    wakeAfterSpeaking,
    mentions,
    names,
    passing,
    passedOn,
    workingFor,
    channels,
    talk,

    -- * For the agent's statements, which give a message by some words of it: it is the newest with them
    say,
    sayWith,
    reply,
    replyWith,
    react,
    edit,
    delete,
    startThread,
    files,
    unread,
) where

import Control.Monad (void)
import Data.Text (Text)
import Haskcord qualified
import Kushim (Ledger, Mark)
import Merkavah.Attachment (attached, messages, upload)
import Merkavah.Discord.Internal hiding (files, react, reply, say, unread)
import Merkavah.Discord.Internal qualified as Internal
import Merkavah.Me (Me (..), asMe)
import Replumb.Client (Display)

-- | Says the text, of any length, in a channel or to a person: @say me "#general" "…"@, @say me "\@alice" "…"@. A name after an @\@@ pings its owner, a text that begins with a dot wakes no agent, and @:name:@ is an emoji of the server. Files in it are attached.
say :: Me -> Text -> Text -> IO ()
say me place text = sayWith me place text []

-- | 'say' with files.
sayWith :: Me -> Text -> Text -> [FilePath] -> IO ()
sayWith me place text paths = asMe me \ledger own -> do
    (rest, uploads) <- attached me ledger text
    more <- traverse (upload me.fileAt) paths
    void (Internal.say ledger own place rest (uploads <> more))

-- | Answers a message: @reply me "how much barley" "Nine sacks."@.
reply :: Me -> Text -> Text -> IO ()
reply me words' text = replyWith me words' text []

-- | 'reply' with files.
replyWith :: Me -> Text -> Text -> [FilePath] -> IO ()
replyWith me words' text paths = message False me words' \ledger own event -> do
    (rest, uploads) <- attached me ledger text
    more <- traverse (upload me.fileAt) paths
    void (Internal.reply ledger own event rest (uploads <> more))

-- | Reacts to a message with an emoji, or one of the server's, @":blob:"@.
react :: Me -> Text -> Text -> IO ()
react me words' emoji = message False me words' \ledger own event -> Internal.react ledger own event emoji

-- | Replaces the text of one of your messages.
edit :: Me -> Text -> Text -> IO ()
edit me words' text = message True me words' \ledger own event -> asBot ledger own event \bot there -> Haskcord.edit bot there text

-- | Deletes one of your messages.
delete :: Me -> Text -> IO ()
delete me words' = message True me words' \ledger own event -> asBot ledger own event Haskcord.delete

-- | Starts a thread on a message, with this title. You say something there as in a channel: @say me "#the title" "…"@.
startThread :: Me -> Text -> Text -> IO ()
startThread me words' title = message False me words' \ledger own event -> void (asBot ledger own event \bot there -> Haskcord.startThread bot there title)

-- | Fetches the files of a message, and gives where they are.
files :: Me -> Text -> IO [FilePath]
files me words' = message False me words' Internal.files

-- | What is new to you in a channel or a thread: the newest fifty messages that you were shown neither in your conversation nor by this before, as an "unread" event counts them by place: @unread me "#general"@.
unread :: Me -> Text -> IO Display
unread me place = asMe me \ledger own -> Internal.unread ledger own place >>= messages ledger

message :: Bool -> Me -> Text -> (Ledger -> Mark -> Event -> IO a) -> IO a
message isOwn me words' action = asMe me \ledger own ->
    find isOwn ledger own words' >>= \case
        Just event -> action ledger own event
        Nothing -> ioError (userError ("you know no message on Discord with " <> show words'))
