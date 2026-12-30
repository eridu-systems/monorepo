-- | What an agent is shown of the directories that it works in.
module DirectorySpec (tests) where

import Control.Concurrent.Async (withAsync)
import Control.Monad (guard, void)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Kushim (Entry (..), ofKind)
import Kushim qualified
import Merkavah.Agent
import Merkavah.Directory qualified as Directory
import Merkavah.Event (known, newEvent)
import Merkavah.Replumb.Kept (changeWritten)
import Replumb.Client (Place (..), Snapshot (..))
import Replumb.Client qualified as Replumb
import System.Directory (canonicalizePath, createDirectoryIfMissing, createFileLink)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "directories"
        [ testCase "going to a directory shows the files from its repository's root down to it, each once" $ withSystemTempDirectory "directories" \temporary -> do
            root <- canonicalizePath temporary
            mapM_ (createDirectoryIfMissing True . (root </>)) ["barley/.git", "barley/field/north"]
            Text.IO.writeFile (root </> "AGENTS.md") "Outside."
            Text.IO.writeFile (root </> "barley/AGENTS.md") "Count twice.\n"
            createFileLink "AGENTS.md" (root </> "barley/CLAUDE.md")
            Text.IO.writeFile (root </> "barley/field/north/CLAUDE.md") "Mind the geese."
            Kushim.withLedger (root </> "ledger.db") \ledger -> do
                let place directory = Replumb.empty.place{directory = Just (root </> directory)}
                    goes number from to = void (Kushim.transact ledger (Kushim.extend "nammu" (newEvent ".session-began" (changeWritten (Replumb.difference Replumb.empty{place = place from, number = number - 1} Replumb.empty{place = place to, number}) Map.empty) "")))
                    Agent start = Directory.entering ["AGENTS.md", "CLAUDE.md"] "nammu"
                    seen count = timeout 10_000_000 (awaitOn ledger "nammu" ((\found -> found <$ guard (length found == count)) . map (\entry -> (foldMap id (known "path" entry), entry.event.text)) <$> Kushim.query (ofKind "file")))
                goes 1 "elsewhere" "barley/field"
                goes 2 "barley/field" "barley"
                goes 3 "barley" "barley/field/north"
                withAsync (start ledger) \_ ->
                    fmap snd <$> seen 2
                        >>= ( @?=
                                Just
                                    [ (Text.pack (root </> "barley/AGENTS.md"), "Count twice.")
                                    , (Text.pack (root </> "barley/field/north/CLAUDE.md"), "Mind the geese.")
                                    ]
                            )
        ]
