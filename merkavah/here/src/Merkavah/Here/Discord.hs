-- | "Merkavah.Discord" as it was before its functions took the agent. It goes with "Merkavah.Here".
--
-- Imported qualified in a session, as @Discord@.
module Merkavah.Here.Discord (say, sayWith, replyWith, edit, delete, startThread, files, unread) where

import Data.Text (Text)
import Merkavah.Discord qualified as Discord
import Merkavah.Session (current)
import Replumb.Display (Display)

-- | Says the text, which is Markdown of any length, in a channel or to a person: @say "#general" "…"@, @say "\@alice" "…"@. A name after an @\@@ pings its owner, and @:name:@ is an emoji of the server. @![the goat](goat.png)@ attaches a file, and @![](ref:3f9a2c17)@ a picture that you were shown under that name.
say :: Text -> Text -> IO ()
say place text = current >>= \me -> Discord.say me place text
{-# DEPRECATED say "say me, of Merkavah.Discord" #-}

-- | 'say' with files.
sayWith :: Text -> Text -> [FilePath] -> IO ()
sayWith place text paths = current >>= \me -> Discord.sayWith me place text paths
{-# DEPRECATED sayWith "sayWith me, of Merkavah.Discord" #-}

-- | Answers a message with a text and files. Without files it is @reply@.
replyWith :: Text -> Text -> [FilePath] -> IO ()
replyWith name text paths = current >>= \me -> Discord.replyWith me name text paths
{-# DEPRECATED replyWith "replyWith me, of Merkavah.Discord" #-}

-- | Replaces the text of one of your messages.
edit :: Text -> Text -> IO ()
edit name text = current >>= \me -> Discord.edit me name text
{-# DEPRECATED edit "edit me, of Merkavah.Discord" #-}

delete :: Text -> IO ()
delete name = current >>= \me -> Discord.delete me name
{-# DEPRECATED delete "delete me, of Merkavah.Discord" #-}

-- | Starts a thread on a message, with this title. You say something there as in a channel: @say "#the title" "…"@.
startThread :: Text -> Text -> IO ()
startThread name title = current >>= \me -> Discord.startThread me name title
{-# DEPRECATED startThread "startThread me, of Merkavah.Discord" #-}

-- | Fetches the files of a message, and gives where they are.
files :: Text -> IO [FilePath]
files name = current >>= \me -> Discord.files me name
{-# DEPRECATED files "files me, of Merkavah.Discord" #-}

-- | What is new to you in a channel or a thread: the newest fifty messages that you were shown neither in your conversation nor by this before, as an "unread" event counts them by place: @unread "#general"@.
unread :: Text -> IO Display
unread place = current >>= \me -> Discord.unread me place
{-# DEPRECATED unread "unread me, of Merkavah.Discord" #-}
