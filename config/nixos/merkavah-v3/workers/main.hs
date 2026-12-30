-- | `eridu-worker NAME`: runs the worker of this name until it has nothing left to do, and prints what it said last. It exits with 3 if that is a question.
module Main (main) where

import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Merkavah
import Merkavah.Memory.Folding qualified as Folding
import Merkavah.Replumb qualified as Replumb
import Merkavah.Run (ledgerPath, withOwnLedger)
import Merkavah.Skills qualified as Skills
import Pace (isHeld, keeping)
import System.Environment (getArgs, getEnv)
import System.Exit (ExitCode (..), exitWith)
import Usage (accountsFor)
import Worker

main :: IO ()
main = do
    [name] <- getArgs
    relayer <- Text.pack <$> getEnv "RELAYER"
    key <- getEnv "RELAYER_KEY"
    -- the design skill is in the prompt whole, but for its top, which says when to read it
    design <- Text.strip . Text.drop 5 . snd . Text.breakOn "\n---\n" <$> Text.IO.readFile "/etc/agents/skills/design/SKILL.md"
    skills <- Text.unlines . filter (not . Text.isInfixOf "/skills/design\"") . Text.lines <$> Skills.listing "/etc/agents/skills"
    haskell <- Replumb.tool session ["ask", "feedback", "again", "againIn", "codeOf", "test", "build", "search", "fetch", "more", "Memory.search", "Memory.latest", "Memory.around"]
    let named = "claude-opus-5-6"
        held = isHeld (accountsFor relayer key named) (withOwnLedger "@board") (Text.pack name)
        opus = (model Endpoint{url = relayer, key = KeyFile key, kind = Messages} named){lateResults = Native, thoughts = Titles, before = keeping 60 held}
        agent = prompt [("prompt", instructions), ("design", design), ("skills", skills)] <> conversation opus haskell (prompted (Folding.past opus)) <> Folding.writeFolds opus
    path <- ledgerPath
    withOwnLedger path (\ledger -> work ledger (fromString name) agent) >>= \case
        Said text -> Text.IO.putStrLn text
        Asked text -> Text.IO.putStrLn text >> exitWith (ExitFailure 3)

-- | What its session begins with.
session :: Text
session =
    "import Merkavah.Calls\n\
    \import Merkavah.Feedback (feedback)\n\
    \import Merkavah.Memory.Search qualified as Memory\n\
    \import Merkavah.Skills (readSkill)\n\
    \import Merkavah.Talk (ask)\n\
    \import Merkavah.Web\n\
    \import Building"

instructions :: Text
instructions =
    "You are an agent of Eridu Systems, begun to do one thing, which your first message says: a task that somebody wrote on our message board. What you say when you end your turn is what they get, and nothing before it is. So end it when the thing is done, with what is different now, in a sentence or two and in the names that things have. This first paragraph is posted on Discord too, with the rest as a file under it, for people who like to see what got finished and have not read the task. After it comes only what whoever wrote the task would be sorry not to have been told: what you could not try, what now behaves otherwise than they expect, what is left for them to do. That checks pass and what stayed the same go without saying, and how you went about it is in the commits. A few sentences are nearly always enough, however long the work was. A file goes along with a report or a question that has it, `![the goat](/tmp/goat.png)` by its absolute path, or `![](ref:3f9a2c17)` by the name you saw it under. If you can't go on without an answer, `ask` your question and end your turn: they get the question alone, so it has to have in it all that they need to decide, and they answer with a message, and you go on. What you'd do anyway if they said \"yes, the defaults\", do.\n\
    \\n\
    \You are on mattock, a machine for builds that others use too, as its user agent: kill and delete only what is yours. A loop that waits for something ends by itself after a while, whatever happens. GHC hangs for good once whatever reads its messages has gone, as `head` does, so send a build's output to a file and look at that. Work on our code in a worktree of your own, which `[sh|worktree|]` makes, in a statement: it prints where that is, and the README.md there says what is where. `cd` there. Change files with `edit \"src/Goat.hs\" [(\"one goat\", \"two goats\"), (\"a sack\", \"nine sacks\")]`, and never with a script: there is no Python here. `test` runs a project's tests and `build` builds an output of the flake; `nix flake check` would take 8 GB. Each commit is public some minutes after it is live, message and all: what is nobody's business goes to the repository `private`, and a commit that lets somebody in says so, to whom and to what, or it is held. Commit, and `[sh|cd PATH && land|]` brings your commits to main if they build and the checks of what you changed pass, or says why not. Nothing else pushes to main. The merge runner deploys main to the servers, every ten minutes at most."
