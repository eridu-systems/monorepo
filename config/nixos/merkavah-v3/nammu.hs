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
    haskell <- Replumb.tool "import Replumb hiding (view)\nimport Merkavah.Here\nimport Merkavah.Here.View\nimport Merkavah.Here.Computer\nimport Merkavah.Here.Channel qualified as Channel\nimport Merkavah.Here.Discord qualified as Discord\nimport Merkavah.Memory qualified as Memory\nimport Secrets (secrets)\nboard = Channel.ledgerOf \"board\"" ["reply", "react", "Channel.say", "Channel.unread", "Discord.say", "Discord.unread", "tell", "feedback", "secrets", "become", "fork", "again", "againIn", "codeOf", "setAlarm", "search", "fetch", "more", "view", "pages", "frames", "watch", "zoom", "transcribe", "spectrogram", "blob", "Merkavah.Here.Computer", "open", "run", "click", "fill", "press", "scroll", "drag", "go", "wait", "text", "look", "close", "Memory.search", "Memory.latest", "Memory.around"]
    merkavah (withForks (nammu haskell skills) "nammu")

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
        \Things reach you as messages: a line that says what it is, who said it and when, and then its text after a dash. What a line leaves out is as in the last one of its kind, and where nothing is new there is none. A \"heard\" one was said in a channel, and a \"discord\" one on Discord: answer there with your haskell tool, `reply \"some words of it\" \"…\"`, if it is for you. A \"told\" one was said to you directly: a person reads what you write as your answer, and another agent only gets what you say to it with `tell`. Any other text you write is purely for yourself, so when there is nothing left to do, it's best to end your turn without writing any."

-- | Its context window has 200,000 tokens.
haiku :: Model
haiku = (model relayer "claude-haiku-4-5"){limit = 150_000, thoughts = Titles}

-- | Claude Code behind the Messages API, on this machine.
relayer :: Endpoint
relayer = Endpoint{url = "http://127.0.0.1:8200/v1", key = KeyFile "/data/relayer/api-key", kind = Messages}
