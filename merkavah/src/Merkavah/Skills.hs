-- | Skills: instructions for a kind of task, each a file @NAME/SKILL.md@ that says in YAML at its top what it is for. One that every task needs is a part of the prompt, with the file's text; the agent reads the others when it needs them, with 'readSkill', which shows it one as a system message.
--
-- > design <- Text.readFile "/etc/agents/skills/design/SKILL.md"
-- > others <- Skills.listing "/etc/agents/skills"
-- > conversation … [("design", design), ("skills", others), …] …
--
-- Meant to be imported qualified, as @Skills@.
module Merkavah.Skills (listing, readSkill) where

import Control.Monad (filterM, void)
import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Kushim qualified
import Merkavah.Event (note)
import Merkavah.Me (Me, asMe)
import Nisaba.YAML qualified as YAML
import System.Directory (doesFileExist, listDirectory)
import System.FilePath ((</>))

-- | What a prompt says of the skills in the directory: when to read one, and a line for each, how to read it and what it is for.
listing :: FilePath -> IO Text
listing directory = do
    there <- filterM (doesFileExist . (</> "SKILL.md")) . map (directory </>) . sort =<< listDirectory directory
    skills <- traverse (\one -> line one <$> Text.IO.readFile (one </> "SKILL.md")) there
    pure (Text.intercalate "\n" ("Skills are instructions for a kind of task. Before you start one that a description fits, read it, in a statement.\n" : skills))
  where
    line one text = "- `readSkill me " <> Text.show one <> "`" <> foldMap (": " <>) (description text)

-- | Shows you the skill in this directory, as a system message.
readSkill :: Me -> FilePath -> IO ()
readSkill me directory = asMe me \ledger own -> do
    text <- Text.IO.readFile (directory </> "SKILL.md")
    void (Kushim.transact ledger (Kushim.extend own (note text)))

description :: Text -> Maybe Text
description text = case Text.splitOn "\n---" <$> Text.stripPrefix "---\n" text of
    Just (top : _ : _) | Right (Object fields) <- YAML.parse top, Just (String said) <- KeyMap.lookup "description" fields -> Just (Text.unwords (Text.words said))
    _ -> Nothing
