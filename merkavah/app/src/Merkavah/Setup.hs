-- | From nothing to an agent that one talks to: what has to be asked for that, and what is done then.
module Merkavah.Setup (questions, Plan (..), Computer (..), lookAt, carryOut, agents) where

import Control.Exception (IOException, displayException, try)
import Control.Monad (when)
import Data.Foldable (for_, traverse_)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Facetious (addName, identity, loadKeyPair, userDirectory)
import Kushim (Mark (..), Mode (RO), Transaction)
import Kushim qualified
import Merkavah.Run (ledgerPath, withOwnLedger)
import Merkavah.Setup.Computer (Computer (..), lookAt)
import Merkavah.Setup.Config (Chosen (..), files)
import Merkavah.Setup.Program (Directories (..), compile)
import Merkavah.Setup.Questions (Plan (..), questions)
import Merkavah.Setup.Service qualified as Service
import System.Directory (XdgDirectory (XdgData), createDirectoryIfMissing, getXdgDirectory)
import System.Environment (getEnv)
import System.FilePath ((</>))
import System.Process (callProcess)

-- | Does what was planned, once all of merkavah is there. It gives why it couldn't.
carryOut :: Computer -> Plan -> IO (Either Text ())
carryOut Computer{here} plan =
    either (\why -> Left (Text.pack (displayException (why :: IOException)))) id <$> try do
        traverse_ (write here) plan.new
        compile here >>= \case
            Left why -> pure (Left ("main.hs in " <> Text.pack here.configuration <> " doesn't compile:\n\n" <> why))
            Right _ -> do
                inMenu
                -- agents that stay go on with this version
                stays <- Service.active
                Right <$> when stays Service.restart

write :: Directories -> Chosen -> IO ()
write here chosen = do
    createDirectoryIfMissing True here.configuration
    for_ (files chosen) \(name, text) -> Text.writeFile (here.configuration </> name) text
    -- the agents know the person, and nobody else
    keys <- userDirectory >>= loadKeyPair . (</> "identity")
    addName (here.private </> "facetious" </> "known") chosen.person (identity keys)
    let git arguments = callProcess "git" (["-C", here.configuration, "-c", "user.name=merkavah", "-c", "user.email=merkavah@localhost"] <> arguments)
    git ["init", "--quiet", "--initial-branch=main"]
    git ["add", "."]
    -- it may be the second time, after it didn't compile
    git ["commit", "--quiet", "--allow-empty", "--message", "As merkavah init made it"]

-- | An entry for the program in the desktop's menu.
inMenu :: IO ()
inMenu = do
    program <- getEnv "MERKAVAH_PROGRAM"
    directory <- getXdgDirectory XdgData "applications"
    createDirectoryIfMissing True directory
    writeFile (directory </> "merkavah.desktop") (unlines ["[Desktop Entry]", "Type=Application", "Name=Merkavah", "Comment=An agent that works with you on this computer", "Exec=\"" <> program <> "\"", "Terminal=false", "Categories=Utility;", "StartupWMClass=merkavah"])

-- | The agents of the user's ledger that are no forks, once they are such.
agents :: ([Text] -> Bool) -> IO [Text]
agents are = do
    place <- ledgerPath
    withOwnLedger place \ledger -> Kushim.transact ledger do
        -- a reader's mark is no branch
        ends <- filter (not . Text.elem '/' . (.name) . fst) . Map.toList <$> Kushim.marks
        there <- concat <$> traverse (\(branch, end) -> (\isFork -> [branch.name | not isFork]) <$> forked end) ends
        if are there then pure there else Kushim.retry
  where
    forked :: Kushim.Ref -> Transaction RO Bool
    forked end = Kushim.at end >> not . null <$> Kushim.query (Kushim.newest 1 (Kushim.ofKind ".began"))
