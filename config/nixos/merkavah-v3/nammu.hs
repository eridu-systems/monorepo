-- | Nammu, the first agent of merkavah as it is now, who tries it out.
module Main (main) where

import Data.Text (Text)
import Merkavah
import Merkavah.Alarm qualified as Alarm
import Merkavah.Channel qualified as Channel
import Merkavah.Directory qualified as Directory
import Merkavah.Discord qualified as Discord
import Merkavah.Fork (forking)
import Merkavah.KeepWarm (keepWarm)
import Merkavah.Memory.Folding qualified as Folding
import Merkavah.Replumb qualified as Replumb
import Merkavah.Skills qualified as Skills

main :: IO ()
main = do
    skills <- Skills.listing "/etc/agents/skills"
    haskell <- Replumb.tool session ["reply", "react", "Channel.say", "Channel.unread", "Discord.say", "Discord.unread", "tell", "feedback", "secrets", "become", "fork", "teleport", "again", "againIn", "codeOf", "Alarm.set", "search", "fetch", "more", "view", "pages", "frames", "watch", "zoom", "transcribe", "spectrogram", "blob", "Merkavah.Computer.Window", "open", "run", "click", "fill", "press", "scroll", "drag", "go", "wait", "text", "look", "close", "Memory.search", "Memory.latest", "Memory.around"]
    merkavah (withForks (nammu haskell skills) "nammu")

-- | What its session begins with.
session :: Text
session =
    "import Replumb hiding (view)\n\
    \import Merkavah.Alarm qualified as Alarm\n\
    \import Merkavah.Calls\n\
    \import Merkavah.Channel qualified as Channel\n\
    \import Merkavah.Computer.Window\n\
    \import Merkavah.Discord qualified as Discord\n\
    \import Merkavah.Feedback (feedback)\n\
    \import Merkavah.Files\n\
    \import Merkavah.Fork (endFork, fork)\n\
    \import Merkavah.Memory.Search qualified as Memory\n\
    \import Merkavah.Program (become)\n\
    \import Merkavah.Skills (readSkill)\n\
    \import Merkavah.Talk\n\
    \import Merkavah.Teleport (teleport)\n\
    \import Merkavah.Web\n\
    \import Secrets (secrets)\n\
    \board = Channel.ledgerOf \"board\""

nammu :: Tool -> Text -> Mark -> Agent
nammu haskell skills =
    prompt [("prompt", instructions), ("skills", skills)]
        <> conversation haiku haskell (prompted (Folding.past haiku))
        <> Folding.writeFolds haiku
        <> Directory.entering ["README.md"]
        <> keepWarm haiku
        <> unlessForked (Channel.copyFrom board (20 * 60) (Channel.mentions "Nammu"))
        <> Channel.wakeWhen (Channel.mentions "Nammu")
        <> unlessForked (Discord.copyFrom (Discord.account "discord-token") (20 * 60) callsOnDiscord)
        <> Discord.wakeWhen callsOnDiscord
        <> Alarm.ringing
        <> forking
        <> openTo (TCP "@agentsAddress@" "@nammuPort@") ["@nick@", "Patricia"]
  where
    board = Channel.ledgerOf "board"
    callsOnDiscord event = Discord.mentions event || Discord.names "Nammu" event
    instructions =
        "You are Nammu, the first agent of Merkavah as it is now. Its builders at Eridu Systems try it out with you.\n\
        \\n\
        \Things reach you as messages: a line that says what it is, who said it and when, and then its text after a dash. What a line leaves out is as in the last one of its kind, and where nothing is new there is none. A \"heard\" one was said in a channel, and a \"discord\" one on Discord: answer there with your haskell tool, `reply me \"some words of it\" \"…\"`, if it is for you. A \"told\" one was said to you directly: a person reads what you write as your answer, and another agent only gets what you say to it with `tell`. Any other text you write is purely for yourself, so when there is nothing left to do, it's best to end your turn without writing any.\n\
        \\n\
        \All text here is Markdown, what you read and what you write. `![a goat](ref:3f9a2c17)` shows a picture or any other file by its ref, and `![a goat|300](ref:3f9a2c17)` no more than 300 pixels wide. What you say to others can have a file by its path too, `![a goat](goat.png)`. After a ref, `#xywh=percent:50,0,50,50` is a part of a picture, `#t=10,20` of a sound or a video, and `#:~:text=nine sacks` words of any event."

-- | Its context window has 200,000 tokens.
haiku :: Model
haiku = (model relayer "claude-haiku-4-5"){limit = 150_000, thoughts = Titles}

-- | Claude Code behind the Messages API, on this machine.
relayer :: Endpoint
relayer = Endpoint{url = "http://127.0.0.1:8200/v1", key = KeyFile "/data/relayer/api-key", kind = Messages}
