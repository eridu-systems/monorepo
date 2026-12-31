-- | Snapshots from before modules were renamed.
module RenameSpec (tests) where

import Control.Monad (void)
import Data.IORef (modifyIORef')
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Replumb.Client
import Replumb.Snapshot (hashOfBytes)
import Rig
import System.Directory (removeFile)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

-- | As a session from before modules were renamed was kept.
asBefore :: Snapshot -> Snapshot
asBefore snapshot = Snapshot{definitions = fmap definition snapshot.definitions, allSettings = Map.fromList [(hashOf old, old) | old <- map settings (Map.elems snapshot.allSettings)], scope = snapshot.scope, settings = rehashed <$> snapshot.settings, place = snapshot.place, number = snapshot.number}
  where
    definition :: Definition -> Definition
    definition found =
        found
            { content = case found.content of
                Written text -> Written (before text)
                Saved{variable, typeName, modules, shape, value, derived} -> Saved{variable, typeName = before typeName, modules = map before modules, shape, value, derived}
                stays -> stays
            , settings = rehashed found.settings
            }
    settings found = Settings{imports = map before found.imports, extensions = found.extensions}
    rehashed hash = maybe hash (hashOf . settings) (Map.lookup hash snapshot.allSettings)
    before = Text.replace "Dub" "Plain" . Text.replace "Replumb" "Golem" . Text.replace "Replumb.Client" "Replumb"

tests :: Rig -> TestTree
tests rig =
    testGroup
        "renames"
        [ testCase "a session from before modules were renamed has what it had" do
            kept <- started rig
            void (showing kept "import Replumb.Scope qualified\nimport Replumb.Files qualified as Goats\nimport Data.Char qualified as Plain")
            void (showing kept "import Replumb.Command qualified as Command\nran <- Command.capture (Command.command \"echo\" [\"barley\"])")
            void (showing kept "let who = Replumb.Scope.variable \"WHO\"\n    here = Goats.pwd\n    loud = map Plain.toUpper\n    greeting name = [text|hello #{Replumb.Text.toText name}|] :: Text\n    root = Replumb.pwd")
            void (showing kept "let path = \"golem/src/Golem/Files.hs says import Golem.Files\" -- Golem.Files")
            modifyIORef' kept.snapshot asBefore
            made <- again rig kept
            showing made "(loud \"goat\", greeting \"Ada\", path)" >>= \shown' -> mapM_ (`says` shown') ["GOAT", "hello Ada", "golem/src/Golem/Files.hs says import Golem.Files"]
            showing made "ran.stdout" >>= (@?= "barley\n")
            void (showing made "(,,) <$> who <*> here <*> root")
            -- what is defined now has the names of now, though the settings are from before
            void (showing made "let later = Replumb.pwd")
            later <- again rig made
            void (showing later "later >> here >> root")
            showing later "loud \"goat\"" >>= says "GOAT"
            void (failing later "import Golem.Files")
        , testCase "so has one that had loaded a file" do
            kept <- started rig
            let file = rig.directory </> "Granary.hs"
                source = "module Granary where\nimport Golem.Text qualified as Goat\nimport Plain qualified\nsacks :: String\nsacks = show (Goat.toText (\"nine Golem.Text\" :: String), Plain.toMarkdown True)\n"
            writeFile file (Text.unpack (Text.replace "Plain" "Dub" (Text.replace "import Golem" "import Replumb" source)))
            void (showing kept (Code{text = "load \"" <> Text.pack file <> "\"\nlet more = sacks <> \"!\"", bindings = []}))
            writeFile file (Text.unpack source)
            modifyIORef' kept.snapshot \now -> let old = asBefore now in Snapshot{definitions = old.definitions, allSettings = old.allSettings, scope = old.scope, settings = old.settings, place = old.place{files = [(file, hashOfBytes (encodeUtf8 source))]}, number = old.number}
            made <- again rig kept
            showing made "more" >>= says "nine Golem.Text"
            removeFile file
            later <- again rig made
            showing later "more" >>= says "nine Golem.Text"
        ]
