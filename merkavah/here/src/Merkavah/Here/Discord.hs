-- | What an agent's statements can do on Discord, with its bot. A message is given by some words of it: it is the newest with them.
--
-- Imported qualified in a session, as @Discord@.
module Merkavah.Here.Discord (say, sayWith, replyWith, edit, delete, startThread, files, unread) where

import Control.Monad (void)
import Data.Text (Text)
import Haskcord (Event)
import Haskcord qualified
import Kushim (Ledger, Mark)
import Merkavah.Discord qualified as Discord
import Merkavah.Here (here)
import Merkavah.Here.Pictures (attached, messages, upload)
import Replumb.Display (Display)

-- | Says the text, which is Markdown of any length, in a channel or to a person: @say "#general" "…"@, @say "\@alice" "…"@. A name after an @\@@ pings its owner, and @:name:@ is an emoji of the server. @![the goat](goat.png)@ attaches a file, and @![](ref:3f9a2c17)@ a picture that you were shown under that name.
say :: Text -> Text -> IO ()
say place text = sayWith place text []

-- | 'say' with files.
sayWith :: Text -> Text -> [FilePath] -> IO ()
sayWith place text paths = here \ledger own -> do
    (rest, uploads) <- attached ledger text
    files' <- traverse upload paths
    void (Discord.say ledger own place rest (uploads <> files'))

-- | Answers a message with a text and files. Without files it is @reply@.
replyWith :: Text -> Text -> [FilePath] -> IO ()
replyWith name text paths = message name \ledger own event -> do
    (rest, uploads) <- attached ledger text
    files' <- traverse upload paths
    void (Discord.reply ledger own event rest (uploads <> files'))

-- | Replaces the text of one of your messages.
edit :: Text -> Text -> IO ()
edit name text = ownMessage name \ledger own event -> Discord.asBot ledger own event \bot there -> Haskcord.edit bot there text

delete :: Text -> IO ()
delete name = ownMessage name \ledger own event -> Discord.asBot ledger own event Haskcord.delete

-- | Starts a thread on a message, with this title. You say something there as in a channel: @say "#the title" "…"@.
startThread :: Text -> Text -> IO ()
startThread name title = message name \ledger own event -> void (Discord.asBot ledger own event \bot there -> Haskcord.startThread bot there title)

-- | Fetches the files of a message, and gives where they are.
files :: Text -> IO [FilePath]
files name = message name Discord.files

-- | What is new to you in a channel or a thread: the newest fifty messages that you were shown neither in your conversation nor by this before, as an "unread" event counts them by place: @unread "#general"@.
unread :: Text -> IO Display
unread place = here \ledger own -> Discord.unread ledger own place >>= messages ledger

message, ownMessage :: Text -> (Ledger -> Mark -> Event -> IO a) -> IO a
message = messageBy False
ownMessage = messageBy True

messageBy :: Bool -> Text -> (Ledger -> Mark -> Event -> IO a) -> IO a
messageBy isOwn words' action = here \ledger own ->
    Discord.find isOwn ledger own words' >>= \case
        Just event -> action ledger own event
        Nothing -> ioError (userError ("you know no message on Discord with " <> show words'))
