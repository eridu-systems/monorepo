-- | The files that a new agent begins with.
module Merkavah.Setup.Config (Chosen (..), files) where

import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Inference (Endpoint (..), Key (..), Thoughts (..))
import Merkavah.Setup.Provider (thoughtsAt)

-- | What the person chose for their first agent.
data Chosen = Chosen {name :: Text, person :: Text, endpoint :: Endpoint, model :: Text}

-- | The files of the configuration, by their names.
files :: Chosen -> [(FilePath, Text)]
files chosen = [("main.hs", program chosen), ("notes.md", notes chosen)]

program :: Chosen -> Text
program Chosen{person, endpoint, model} =
    Text.unlines
        [ "-- | Your agent. `merkavah` runs this anew for each conversation, in the directory where you are."
        , "module Main (main) where"
        , ""
        , "import Data.Text (Text)"
        , "import Data.Text.IO.Utf8 qualified as Text"
        , "import Merkavah"
        , "import Merkavah.Alarm qualified as Alarm"
        , "import Merkavah.Directory qualified as Directory"
        , "import Merkavah.Memory.Folding qualified as Folding"
        , "import Merkavah.Replumb qualified as Replumb"
        , "import System.Directory (XdgDirectory (XdgConfig), getXdgDirectory)"
        , "import System.Environment (setEnv)"
        , ""
        , "main :: IO ()"
        , "main = do"
        , "    here <- Directory.reading files"
        , "    notes <- getXdgDirectory XdgConfig \"merkavah/notes.md\" >>= Text.readFile"
        , "    -- where `feedback` tells Eridu Systems of bugs and wishes, without asking you: without this line it can't, in new conversations"
        , "    setEnv \"MERKAVAH_FEEDBACK\" \"https://feedback.eridu.systems/\""
        , "    -- what its sessions begin with (`session`), and what of that it is told of"
        , "    haskell <- Replumb.tool session [\"ask\", \"agents\", \"tell\", \"feedback\", \"Alarm.set\", \"fork\", \"again\", \"againIn\", \"codeOf\", \"search\", \"fetch\", \"more\", \"view\", \"pages\", \"Memory.search\", \"Memory.latest\", \"Memory.around\"]"
        , "    branch <- ownBranch"
        , "    merkavah (withForks (agent haskell here notes) branch)"
        , ""
        , "-- | What its sessions begin with."
        , "session :: Text"
        , "session ="
        , "    \"import Replumb hiding (view)\\n\\"
        , "    \\import Merkavah.Alarm qualified as Alarm\\n\\"
        , "    \\import Merkavah.Calls\\n\\"
        , "    \\import Merkavah.Feedback (feedback)\\n\\"
        , "    \\import Merkavah.Files\\n\\"
        , "    \\import Merkavah.Fork (endFork, fork)\\n\\"
        , "    \\import Merkavah.Memory.Search qualified as Memory\\n\\"
        , "    \\import Merkavah.Talk\\n\\"
        , "    \\import Merkavah.Web\""
        , ""
        , "-- | It talks with its model, and acts by one tool, a Haskell session. It sees its instructions, what the directory's files say, its notes, and the conversation: the newest as it was, and once that is too long, what is older in summaries that it writes itself."
        , "agent :: Tool -> Text -> Text -> Mark -> Agent"
        , "agent haskell here notes ="
        , "    prompt [(\"prompt\", instructions), (\"directory\", here), (\"notes\", notes)]"
        , "        <> conversation chosen haskell (prompted (Folding.pastUntilFull chosen))"
        , "        <> Directory.entering files"
        , "        <> Folding.foldWhenFull chosen"
        , "        <> Alarm.ringing"
        , ""
        , "-- | Files that say how to work in a directory."
        , "files :: [FilePath]"
        , "files = [\"AGENTS.md\", \"CLAUDE.md\"]"
        , ""
        , "instructions :: Text"
        , "instructions ="
        , "    " <> literal ("You are Merkavah, an agent on the computer of " <> person <> ", and work with them in the directory that your session is in. Do what they ask, all of it and no more, see for yourself that it works, and say in a few words what came of it.\n\n") <> " <>"
        , "    \"You act by running Haskell, `[sh|…|]` for the shell among it. They see your words, and your code only if they look, so tell them of the work and not of the Haskell. What you do is done, on their own files and as them: ask before what can't be undone.\\n\\n\" <>"
        , "    \"Things reach you as messages: a line that says what it is, who said it and when, and then its text after a dash. What a line leaves out is as in the last one of its kind, and where nothing is new there is none. A \\\"told\\\" one was said to you directly, and a person reads what you write as your answer; to another agent, answer with `tell`. Any other text you write is purely for yourself, so when there is nothing left to do, it's best to end your turn without writing any.\\n\\n\" <>"
        , "    \"All text here is Markdown, what you read and what you write. `![a goat](ref:3f9a2c17)` shows a picture or any other file by its ref, and `![a goat|300](ref:3f9a2c17)` no more than 300 pixels wide. What you say to others can have a file by its path too, `![a goat](goat.png)`. After a ref, `#xywh=percent:50,0,50,50` is a part of a picture, `#t=10,20` of a sound or a video, and `#:~:text=nine sacks` words of any event.\\n\\n\" <>"
        , "    \"You are the program main.hs in ~/.config/merkavah, a git repository. You may change it, and commit what you change; `merkavah check` says whether it compiles, and the next conversation begins with it. notes.md there is yours too, and all your conversations have it: keep in it what you want to know each time.\\n\\n\" <>"
        , "    \"You stop when this conversation is closed. An alarm that was due by then rings once they go on with it.\""
        , ""
        , "-- | At this many tokens it goes on from its summaries. More remembers more word for word, and costs more."
        , "chosen :: Model"
        , "chosen = (model api " <> literal model <> "){limit = 150_000" <> (if thoughtsAt endpoint.kind == Titles then ", thoughts = Titles" else "") <> "}"
        , ""
        , "api :: Endpoint"
        , "api = Endpoint{url = " <> literal endpoint.url <> ", key = " <> key <> ", kind = " <> Text.pack (show endpoint.kind) <> "}"
        ]
  where
    literal = Text.pack . show
    key = case endpoint.key of
        NoKey -> "NoKey"
        KeyFile file -> "KeyFile " <> literal (Text.pack file)

notes :: Chosen -> Text
notes Chosen{name, person} = "# " <> Text.strip name <> "'s notes\n\n" <> person <> " set me up.\n"
