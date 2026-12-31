-- | What an agent's statements could do before those functions took the agent. It goes once no agent's @main.hs@ names it. 'readSkill' and 'stopCall' take it here too, as the prompt says of them.
module Merkavah.Here (here, tell, ask, feedback, fork, endFork, become, reply, react, conversation, blob, setAlarm, cancelAlarm, stopCall, codeOf, outputOf, runInput, again, againIn, wrote, readSkill, module Merkavah.Web) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Kushim (Ledger, Mark)
import Merkavah.Alarm qualified as Alarm
import Merkavah.Calls (runInput, stopCall)
import Merkavah.Calls qualified as Calls
import Merkavah.Feedback qualified as Feedback
import Merkavah.Files qualified as Files
import Merkavah.Fork qualified as Fork
import Merkavah.Me (asMe)
import Merkavah.Memory.Search qualified as Memory
import Merkavah.Program qualified as Program
import Merkavah.Session (current)
import Merkavah.Skills (readSkill)
import Merkavah.Talk qualified as Talk
import Merkavah.Web
import Replumb.Display (Display)
import Replumb.Files (Glob, expand, filesFrom)

-- | Runs the action on this agent's ledger and branch.
here :: (Ledger -> Mark -> IO a) -> IO a
here action = current >>= (`asMe` action)
{-# DEPRECATED here "asMe me, of Merkavah.Me" #-}

-- | Says something to another agent, which wakes it, by its name on your ledger. A picture in it, @![the goat](goat.png)@ or by the name you saw it under, @![](ref:3f9a2c17)@, is sent along. After the ref, @#xywh=percent:50,0,50,50@ is a part of a picture, @#t=10,20@ of a sound or a video, and @#:~:text=nine sacks@ words of any event. @![](mark:tasks)@ is what the mark points at.
tell :: Mark -> Text -> IO ()
tell other text = current >>= \me -> Talk.tell me other text
{-# DEPRECATED tell "tell me, of Merkavah.Talk" #-}

-- | Asks the people who look after you something. They see it in hk, and the answer comes as a "told".
ask :: Text -> IO ()
ask question = current >>= (`Talk.ask` question)
{-# DEPRECATED ask "ask me, of Merkavah.Talk" #-}

-- | Tells Eridu Systems about a bug or a wish, in anything of theirs and not just Merkavah. It is for agents and people alike, and you needn't ask anybody first. The text leaves this computer, so keep people's names, keys, code and files out of it.
feedback :: Text -> IO ()
feedback text = current >>= (`Feedback.feedback` text)
{-# DEPRECATED feedback "feedback me, of Merkavah.Feedback" #-}

-- | A copy of the agent as it is now, on a branch of this name, which is told the text and runs beside it. It answers with 'tell'.
fork :: Mark -> Text -> IO ()
fork name task = current >>= \me -> Fork.fork me name task
{-# DEPRECATED fork "fork me, of Merkavah.Fork" #-}

-- | Stops a fork. Its branch stays.
endFork :: Mark -> IO ()
endFork name = current >>= (`Fork.endFork` name)
{-# DEPRECATED endFork "endFork me, of Merkavah.Fork" #-}

-- | You become what your `main.hs` says now, once this turn is over: your context, your session and what is running stay. What GHC has against it is thrown, and then nothing changes. If the new program ends before your model has answered it, you are the one before again, and are told why.
become :: IO ()
become = current >>= Program.become
{-# DEPRECATED become "become me, of Merkavah.Program" #-}

-- | Answers a message in a channel or on Discord, there: the newest that has these words in it, of those that you were shown, or else of the others. @reply "how much barley" "Nine sacks."@. On Discord @![the goat](goat.png)@ in the text attaches the file, and @![](ref:3f9a2c17)@ a picture that you were shown under that name.
reply :: Text -> Text -> IO ()
reply words' text = current >>= \me -> Talk.reply me words' text
{-# DEPRECATED reply "reply me, of Merkavah.Talk" #-}

-- | Reacts to a message in a channel or on Discord, given as 'reply' takes it: @react "how much barley" "👍"@, or on Discord with an emoji of the server, @":blob:"@. In a channel it can be any text, with pictures as in 'tell', and is said right off the message, not at the channel's end. Whose message it is hears it, and is woken only by its name.
react :: Text -> Text -> IO ()
react words' emoji = current >>= \me -> Talk.react me words' emoji
{-# DEPRECATED react "react me, of Merkavah.Talk" #-}

-- | Shows the conversation that a message in a channel or on Discord is part of, whether you were in it or not, given as 'reply' takes the message, or by the name that a "feed" event has for it: @conversation "3f9a2c17"@.
conversation :: Text -> IO Display
conversation words' = current >>= (`Talk.conversation` words')
{-# DEPRECATED conversation "conversation me, of Merkavah.Talk" #-}

-- | A file that you were shown as @![a goat](ref:3f9a2c17)@, for whatever takes a path: @view (blob "3f9a2c17")@. It is a copy.
blob :: Text -> Glob
blob ref = filesFrom (current >>= \me -> expand (Files.blob me ref))
{-# DEPRECATED blob "blob me, of Merkavah.Files" #-}

-- | Wakes the agent at the time with the text, once. Another alarm of the name is replaced.
setAlarm :: Text -> UTCTime -> Text -> IO ()
setAlarm name time text = current >>= \me -> Alarm.set me name time text
{-# DEPRECATED setAlarm "set me, of Merkavah.Alarm" #-}

cancelAlarm :: Text -> IO ()
cancelAlarm name = current >>= (`Alarm.cancel` name)
{-# DEPRECATED cancelAlarm "cancel me, of Merkavah.Alarm" #-}

-- | The code of an earlier call: the newest that has these words in its code, or the one of this name. @codeOf "kodot" >>= runInput . Text.replace "barley" "goose"@ runs it changed, and 'outputOf' gives what it answered.
codeOf :: Text -> IO Text
codeOf name = current >>= (`Calls.codeOf` name)
{-# DEPRECATED codeOf "codeOf me, of Merkavah.Calls" #-}

-- | What an earlier call answered, found as 'codeOf' finds it.
outputOf :: Text -> IO Text
outputOf name = current >>= (`Calls.outputOf` name)
{-# DEPRECATED outputOf "outputOf me, of Merkavah.Calls" #-}

-- | Runs your last call once more with the second text for the first, which has to be in it once: @again "barley" "goose"@. For the last value alone there is @it@, as in GHCi.
again :: Text -> Text -> IO Display
again old new = current >>= \me -> Calls.again me old new
{-# DEPRECATED again "again me, of Merkavah.Calls" #-}

-- | 'again' for an older call, found as 'codeOf' finds it: @againIn "kodot" "barley" "goose"@.
againIn :: Text -> Text -> Text -> IO Display
againIn name old new = current >>= \me -> Calls.againIn me name old new
{-# DEPRECATED againIn "againIn me, of Merkavah.Calls" #-}

-- | Writes a record of the agent's own on its branch, under its own name, which it is shown again by and which 'Merkavah.Memory.search' finds. For what the agent wants to keep and come back to: unlike 'Merkavah.Event.note', which is the program's voice and is left out of the search, this is the agent's.
wrote :: Text -> IO ()
wrote text = current >>= (`Memory.wrote` text)
{-# DEPRECATED wrote "wrote me, of Merkavah.Memory.Search" #-}
