-- | What a prompt says of a directory of skills.
module SkillsSpec (tests) where

import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Merkavah.Skills qualified as Skills
import System.Directory (createDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "skills"
        [ testCase "each file is listed with its description, and what isn't a skill is left out" $ withSystemTempDirectory "skills" \directory -> do
            let skill name text = createDirectory (directory </> name) >> Text.IO.writeFile (directory </> name </> "SKILL.md") text
            skill "weaving" "---\nname: weaving\ndescription: >-\n  How to weave: the loom,\n  and the wool.\n---\n\n# Weaving\n---\nMore.\n"
            skill "brewing" "---\nname: brewing\ndescription: \"Beer: read it before you brew.\"\n---\n"
            skill "counting" "Count twice."
            createDirectory (directory </> "empty")
            Text.IO.writeFile (directory </> "README.md") "Skills."
            lines' <- drop 2 . Text.lines <$> Skills.listing directory
            lines' @?= ["- `readSkill me " <> Text.show (directory </> name) <> "`" <> said | (name, said) <- [("brewing", ": Beer: read it before you brew."), ("counting", ""), ("weaving", ": How to weave: the loom, and the wool.")]]
        ]
