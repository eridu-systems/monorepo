-- | What the tests share: a ledger in a temporary directory, the same served over a socket, two types of events, and copies of this program that act as other processes.
module Support (note, reply, notes', replies, withFile, Opening, withTestLedger, withServedLedger, Service (..), serving, servingBy, transact, texts, tree, grow, helper, ended, takeAll) where

import Control.Concurrent.Async (withAsync)
import Control.Exception (bracket)
import Control.Monad (foldM)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import Facetious (Connection, Identity, KeyPair, Listener (..), connect, identity, loadKeyPair, serve)
import Kushim (Body (..), Entry (..), Event (..), Ledger, Mark (..), Ref, Where, extend, mark, transact, withLedger, written)
import Kushim qualified
import Kushim.Internal.Remote (serveLedgerWithin)
import Kushim.Remote (Access (..), withRemoteLedger)
import Kushim.Stream (Source, Stream (..), withStream)
import Network.Socket (Family (AF_UNIX), SockAddr (SockAddrUnix), Socket)
import Network.Socket qualified as Socket
import System.Environment (getExecutablePath)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess, proc)
import Test.QuickCheck (Gen, choose, listOf)

note :: Text -> Event
note text = Event{kind = "note", header = mempty, body = Text text}

reply :: Ref -> Event
reply to = Event{kind = "reply", header = Map.singleton "to" (written to), body = ""}

notes', replies :: Where
notes' = Kushim.ofKind "note"
replies = Kushim.ofKind "reply"

withFile :: (FilePath -> IO a) -> IO a
withFile use = withSystemTempDirectory "kushim" \directory -> use (directory </> "ledger.db")

-- | Runs a test with a new ledger.
type Opening = forall a. (Ledger -> IO a) -> IO a

withTestLedger :: Opening
withTestLedger use = withFile \path -> withLedger path use

withServedLedger :: Opening
withServedLedger use = withTestLedger \ledger -> serving 10 ledger \service -> withRemoteLedger (snd <$> service.writer) use

-- | A ledger's service on a Unix socket. Each action connects as an identity of its own, and gives the socket too.
data Service = Service
    { writer :: IO (Socket, Connection)
    , reader :: IO (Socket, Connection)
    , stranger :: IO (Socket, Connection)
    }

-- | Serves the ledger with this lease.
serving :: NominalDiffTime -> Ledger -> (Service -> IO a) -> IO a
serving lease ledger = servingBy (\access -> serveLedgerWithin lease access ledger)

-- | Has this hold the conversation with each client.
servingBy :: (Access -> Connection -> IO ()) -> (Service -> IO a) -> IO a
servingBy converse use = withSystemTempDirectory "kushim" \directory -> do
    [server, writer, reader, stranger] <- mapM (loadKeyPair . (directory </>)) ["server", "writer", "reader", "stranger"]
    let address = SockAddrUnix (directory </> "socket")
        accessOf client
            | client == identity writer = Just Writing
            | client == identity reader = Just Reading
            | otherwise = Nothing
        dialAs keys = dial keys (identity server) address
    listening address \socket ->
        withAsync (serve Listener{keys = server, socket} (pure . accessOf) converse) \_ ->
            use Service{writer = dialAs writer, reader = dialAs reader, stranger = dialAs stranger}

-- | Connects with these keys to the service of this identity.
dial :: KeyPair -> Identity -> SockAddr -> IO (Socket, Connection)
dial keys server address = do
    socket <- unixSocket
    Socket.connect socket address
    (socket,) <$> connect keys (== server) socket

listening :: SockAddr -> (Socket -> IO a) -> IO a
listening address use = bracket unixSocket Socket.close \socket -> do
    Socket.bind socket address
    Socket.listen socket 64
    use socket

unixSocket :: IO Socket
unixSocket = Socket.socket AF_UNIX Socket.Stream Socket.defaultProtocol

texts :: [Entry] -> [Text]
texts entries = [entry.event.text | entry <- entries]

-- | The shape of a tree of events: for each, which of those before it to follow, counted back from the latest and wrapped around.
tree :: Gen [Int]
tree = listOf (choose (0, 5))

-- | Appends notes in that shape, numbered from 0, and gives each one's ref and the texts on the way to it.
grow :: Ledger -> [Int] -> IO [(Ref, [Text])]
grow ledger parents = transact ledger (foldM add [] (zip [0 :: Int ..] parents))
  where
    add entries (index, back) = do
        let text = Text.pack (show index)
            name = Mark ("branch" <> text)
        path <- case entries of
            [] -> pure []
            _ -> do
                let (ref, path) = reverse entries !! (back `mod` length entries)
                path <$ mark name ref
        ref <- extend name (note text)
        pure (entries <> [(ref, path <> [text])])

-- | A copy of this program that does what "Main" does with the arguments.
helper :: [String] -> IO CreateProcess
helper arguments = (`proc` arguments) <$> getExecutablePath

-- | Every value of a source that ends.
ended :: Source a -> IO [a]
ended source = withStream source \stream ->
    let continue = stream.next >>= maybe (pure []) (\value -> (value :) <$> continue)
     in continue

-- | The first so many values of a source that goes on.
takeAll :: Int -> Source a -> IO [a]
takeAll number source = withStream source \stream ->
    let continue = \case
            0 -> pure []
            left -> stream.next >>= maybe (pure []) (\value -> (value :) <$> continue (left - 1 :: Int))
     in continue number
