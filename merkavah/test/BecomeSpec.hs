-- | Which program an agent is at each start, with a compiler that only copies.
module BecomeSpec (tests) where

import Control.Exception (try)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Kushim (Entry (..), Event (..), Ledger)
import Kushim qualified
import Merkavah.Agent (onBranch)
import Merkavah.Become
import Merkavah.Event
import Merkavah.Inference (Stop (..))
import Merkavah.Moment (now)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "become"
        [ testCase "the first start says nothing to the agent, and neither does another of the same" $ withProgram "sheep" \_ ledger starts -> do
            starts >>= (@?= "sheep")
            starts >>= (@?= "sheep")
            shown ledger >>= (@?= [])
        , testCase "a main.hs that has changed is what the agent becomes, which it is told, and stays once the model has answered" $ withProgram "sheep" \own ledger starts -> do
            _ <- starts
            Text.IO.writeFile own.source "goats"
            starts >>= (@?= "goats")
            conclude ledger (Stopped Finished)
            starts >>= (@?= "goats")
            shown ledger >>= (@?= [("became", "Your main.hs is another now:\n- sheep\n+ goats")])
        , testCase "one that ends before the model has answered goes back, once, until main.hs changes again" $ withProgram "sheep" \own ledger starts -> do
            _ <- starts
            Text.IO.writeFile own.source "wolves"
            starts >>= (@?= "wolves")
            starts >>= (@?= "sheep")
            starts >>= (@?= "sheep")
            Text.IO.readFile own.source >>= (@?= "wolves")
            Text.IO.writeFile own.source "goats"
            starts >>= (@?= "goats")
            starts >>= (@?= "sheep")
            map fst <$> shown ledger >>= (@?= ["became", "went-back", "became", "went-back"])
        , testCase "one that failed is tried again if the agent wishes for it" $ withProgram "sheep" \own ledger starts -> do
            _ <- starts
            Text.IO.writeFile own.source "wolves"
            _ <- starts
            starts >>= (@?= "sheep")
            become own ledger "flock"
            starts >>= (@?= "wolves")
        , testCase "a request that was refused is no answer" $ withProgram "sheep" \own ledger starts -> do
            _ <- starts
            Text.IO.writeFile own.source "wolves"
            _ <- starts
            conclude ledger (Rejected "no such model")
            starts >>= (@?= "sheep")
        , testCase "one that doesn't compile leaves the agent what it was, and says why" $ withProgram "sheep" \own ledger starts -> do
            _ <- starts
            Text.IO.writeFile own.source "broken"
            starts >>= (@?= "sheep")
            said <- shown ledger
            map fst said @?= ["went-back"]
            assertBool (show said) (all (("main.hs: the fence is broken" `Text.isInfixOf`) . snd) said)
        , testCase "an agent that wishes to become what doesn't compile hears why at once, and nothing changes" $ withProgram "sheep" \own ledger starts -> do
            _ <- starts
            before <- Kushim.transact ledger (Kushim.lookup "flock")
            Text.IO.writeFile own.source "broken"
            try (become own ledger "flock") >>= \case
                Left (why :: IOError) -> assertBool (show why) ("the fence is broken" `Text.isInfixOf` Text.pack (show why))
                Right () -> assertFailure "it compiled"
            Kushim.transact ledger (Kushim.lookup "flock") >>= (@?= before)
        , testCase "a library that main.hs doesn't compile with any more leaves the program as it was built, and is told once" $ withProgram "sheep" \own ledger starts -> do
            _ <- starts
            breakLibrary own
            starts >>= (@?= "sheep")
            starts >>= (@?= "sheep")
            map fst <$> shown ledger >>= (@?= ["went-back"])
        , testCase "one that ends goes back to the build before it, though the library is another by then, and is told so once" $ withProgram "sheep" \own ledger starts -> do
            _ <- starts
            Text.IO.writeFile own.source "wolves"
            starts >>= (@?= "wolves")
            breakLibrary own
            starts >>= (@?= "sheep")
            starts >>= (@?= "sheep")
            said <- shown ledger
            map fst said @?= ["became", "went-back"]
            assertBool (show said) ("no fences any more" `Text.isInfixOf` snd (last said))
        , testCase "a build that the model hasn't answered doesn't take the place of the last that it has" $ withProgram "sheep" \own ledger starts -> do
            _ <- starts
            conclude ledger (Stopped Finished)
            compileWith own "#!/bin/sh\nwhile [ \"$1\" != -o ]; do shift; done\nprintf 'sheep in a new fence' > \"$2\"\n"
            starts >>= (@?= "sheep in a new fence")
            starts >>= (@?= "sheep in a new fence")
            breakLibrary own
            starts >>= (@?= "sheep")
        , testCase "a program that was compiled and never started isn't one to go back to" $ withProgram "sheep" \own ledger starts -> do
            _ <- starts
            conclude ledger (Stopped Finished)
            Text.IO.writeFile own.source "goats"
            become own ledger "flock"
            breakLibrary own
            starts >>= (@?= "sheep")
        , testCase "a library that is to come and that the program doesn't compile with is foretold, once" $ withProgram "sheep" \own ledger starts -> do
            _ <- starts
            foresee own ledger "flock" >>= (@?= Nothing)
            breakLibrary own
            foresee own ledger "flock" >>= (@?= Just "no fences any more")
            foresee own ledger "flock" >>= (@?= Nothing)
            map fst <$> shown ledger >>= (@?= ["outdated"])
        , testCase "the first error of what GHC says is one line, with its place" do
            firstError "main.hs:3:8: warning: [GHC-66111]\n    Unneeded sheep\n\nmain.hs:30:43: error: [GHC-83865]\n    Couldn't match expected type 'Sheep'\n                with actual type 'Wolf'\n   |\n30 | flock wolf\n" @?= "main.hs:30:43: Couldn't match expected type 'Sheep'"
            firstError "no fences any more\nat all" @?= "no fences any more"
        , testCase "nothing is foretold if main.hs is ready for the library that is to come" $ withProgram "sheep" \own ledger starts -> do
            _ <- starts
            Text.IO.writeFile own.source "goats"
            compileWith own "#!/bin/sh\nfor last; do :; done\ngrep -q goats \"$last\"\n"
            foresee own ledger "flock" >>= (@?= Nothing)
            shown ledger >>= (@?= [])
        ]

-- | Makes this script the compiler. Another process writes it, as one that a test beside this forks would keep a file of ours open, and what is open for writing can't be run.
compileWith :: Program -> Text -> IO ()
compileWith own script = () <$ readProcess "sh" ["-c", "cat > \"$1\" && chmod +x \"$1\"", "sh", own.compiler] (Text.unpack script)

-- | Nothing compiles any more.
breakLibrary :: Program -> IO ()
breakLibrary own = compileWith own "#!/bin/sh\necho 'no fences any more' >&2\nexit 1\n"

-- | The model's answer ends like this.
conclude :: Ledger -> Ending -> IO ()
conclude ledger ending = do
    at <- now
    end <- Kushim.transact ledger (Kushim.lookup "flock") >>= maybe (fail "there is no branch") pure
    () <$ Kushim.transact ledger (Kushim.extend "flock" (answered end at ending Nothing Nothing))

-- | What the agent was told, each by its kind.
shown :: Ledger -> IO [(Text, Text)]
shown ledger = map (\entry -> (entry.event.kind, entry.event.text)) . filter (not . isHidden) <$> onBranch ledger "flock" (Kushim.query mempty)

-- | An agent whose `main.hs` says this, with a compiler to which every text is a program but a broken one. A start gives the program that would run.
withProgram :: Text -> (Program -> Ledger -> IO Text -> IO a) -> IO a
withProgram text action = withSystemTempDirectory "become" \directory -> do
    let own = Program{source = directory </> "main.hs", compiler = directory </> "ghc", built = directory </> "built"}
    compileWith own "#!/bin/sh\nfor last; do :; done\nif grep -q broken \"$last\"; then echo \"$last: the fence is broken\" >&2; exit 1; fi\nwhile [ \"$1\" != -o ]; do shift; done\ncp \"$last\" \"$2\"\n"
    Text.IO.writeFile own.source text
    Kushim.withLedger (directory </> "ledger.db") \ledger -> action own ledger (start own ledger "flock" >>= Text.IO.readFile)
