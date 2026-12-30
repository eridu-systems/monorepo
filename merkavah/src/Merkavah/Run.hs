-- | Running agents.
module Merkavah.Run (ownBranch, withForks, unlessForked, openTo, withOwnLedger, ledgerPath, fork, forkTold, end, tell) where

import Control.Concurrent.Async (link, race_, withAsync)
import Control.Exception (bracket, throwIO)
import Control.Monad (guard, void, when)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Facetious (Address, Listener (..), connectKnown, identity, listenAt, loadKeyPair, nameOf, readNames, serve, userDirectory)
import Kushim (Entry (..), Event, Ledger, Mark (..), Mode (RW), Ref, Transaction, ofKind)
import Kushim qualified
import Kushim.Remote (Access (Writing), serveLedger, withRemoteLedger)
import Merkavah.Agent
import Merkavah.Event
import Merkavah.Moment (Moment, now)
import Merkavah.Pointing (missing, nowhere, pointed)
import Network.Socket (close)
import System.Directory (XdgDirectory (XdgState), createDirectoryIfMissing, getXdgDirectory)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))

-- | The branch of this conversation, in @$MERKAVAH_BRANCH@: the command `merkavah` begins a new one each time. Without that it is @main@.
ownBranch :: IO Mark
ownBranch = maybe "main" (Mark . Text.pack) <$> lookupEnv "MERKAVAH_BRANCH"

-- | Opens a ledger: the one in the file, or for @\@NAME@ the one that is served by who has this name in the user's file of known servers.
withOwnLedger :: FilePath -> (Ledger -> IO a) -> IO a
withOwnLedger place action = case place of
    '@' : name -> do
        directory <- userDirectory
        keys <- loadKeyPair (directory </> "identity")
        withRemoteLedger (connectKnown (directory </> "known") (Text.pack name) keys) action
    path -> Kushim.withLedger path action

-- | The ledger that is in @$MERKAVAH_LEDGER@, as 'withOwnLedger' takes it, or the file @merkavah/ledger.db@ in the user's state directory.
ledgerPath :: IO FilePath
ledgerPath = do
    path <- lookupEnv "MERKAVAH_LEDGER" >>= maybe ((</> "ledger.db") <$> getXdgDirectory XdgState "merkavah") pure
    path <$ createDirectoryIfMissing True (takeDirectory path)

-- | The agent on the branch, and on each fork that is made of it, until that is ended.
withForks :: (Mark -> Agent) -> Mark -> Agent
withForks agent branch = Agent \ledger -> let Agent start = agent branch in race_ (ending ledger) (race_ (start ledger >> ending ledger) (beginning ledger branch >>= forks ledger))
  where
    ending ledger = void $ awaitOn ledger branch do
        own <- Kushim.query (Kushim.newest 1 (ofKind ".began"))
        listToMaybe <$> Kushim.query (foldMap (Kushim.since . (.ref)) own <> ofKind ".ended")
    forks ledger seen = do
        (_, next) <- awaitOn ledger branch (listToMaybe <$> Kushim.query (Kushim.oldest 1 (foldMap Kushim.since seen <> ofKind ".forked")))
        let Agent start = withForks agent (Mark (fromMaybe "" (known "branch" next)))
        withAsync (start ledger) \thread -> link thread >> forks ledger (Just next.ref)

-- | Serves the ledger at the address, over Facetious, to those who have these names in the user's file of known identities, and to the user, who may be on another machine. They may do everything in it.
openTo :: Address -> [Text] -> Mark -> Agent
openTo address guests = unlessForked \_ -> Agent \ledger -> do
    directory <- userDirectory
    keys <- loadKeyPair (directory </> "identity")
    let admitted who = (\names -> who <$ if who == identity keys then Just () else names >>= (`nameOf` who) >>= guard . (`elem` guests)) <$> readNames (directory </> "known")
    bracket (listenAt address) close \socket -> serve Listener{keys, socket} admitted \_ -> serveLedger Writing ledger

-- | What an agent does itself and its forks don't.
unlessForked :: (Mark -> Agent) -> Mark -> Agent
unlessForked agent branch = Agent \ledger -> do
    isFork <- isJust <$> beginning ledger branch
    let Agent start = agent branch
    if isFork then pure () else start ledger

-- | Makes a new branch of the name at the event, or at the end of the branch, and tells the agent on it what it is for. It runs where the original does ('withForks').
fork :: Ledger -> Mark -> Maybe Ref -> Mark -> Text -> IO ()
fork ledger original place new task = do
    at <- now
    text <- pointedOnly ledger task
    made <- Kushim.transact ledger (forkTold at (told original.name at text) original place new)
    when (not made) (throwIO (userError ("there is a branch " <> Text.unpack new.name <> " already, or none to fork")))

-- | The same in a transaction, with who says what it is for. It is false if there is a branch of the name already, or none to fork.
forkTold :: Moment -> Event -> Mark -> Maybe Ref -> Mark -> Transaction RW Bool
forkTold at task original place new = do
    taken <- Kushim.lookup new
    from <- maybe (Kushim.lookup original) (pure . Just) place
    case (taken, from) of
        (Nothing, Just from') -> do
            Kushim.mark new from'
            void (Kushim.extend new (began new.name original.name at))
            it <- Kushim.extend new task
            void (Kushim.extend new (woken it))
            True <$ Kushim.extend original (forked new.name from')
        _ -> pure False

-- | Ends a fork: nothing runs on its branch any more, and the branch stays.
end :: Ledger -> Mark -> IO ()
end ledger branch = do
    at <- now
    void (Kushim.transact ledger (Kushim.extend branch (ended at)))

-- | Says something to the agent on the branch, which wakes it. It throws if a ref or a mark in it isn't there.
tell :: Ledger -> Mark -> Text -> Text -> IO ()
tell ledger branch by text = do
    whole <- pointedOnly ledger text
    at <- now
    void (Kushim.transact ledger (Kushim.extend branch (told by at whole) >>= Kushim.extend branch . woken))

-- | 'pointed', if all that it points at is there.
pointedOnly :: Ledger -> Text -> IO Text
pointedOnly ledger text = do
    (lost, whole) <- Kushim.transact ledger ((,) <$> missing text <*> pointed text)
    if null lost then pure whole else throwIO (userError (Text.unpack (nowhere lost)))
