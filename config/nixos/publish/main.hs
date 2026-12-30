-- | `publish`: brings main to the public repository.
module Main (main) where

import Control.Exception (Exception (displayException), Handler (..), IOException, catches)
import Control.Monad (forever, unless)
import Data.Aeson qualified as Aeson
import Data.IORef (newIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Facetious (ConnectionFailure)
import Kushim qualified
import Leaks (Leak, leaksIn, shown)
import Merkavah.Inference (Endpoint (..), Key (..), Request (..))
import Merkavah.Moment (sleep)
import Merkavah.Run qualified as Run
import Publish
import Reader (objections)
import Repository
import System.Environment (getArgs, getEnv, lookupEnv)
import System.Exit (die, exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
    publisher <- fromEnvironment
    getArgs >>= \case
        ["--show"] -> prepare publisher >>= display publisher
        ["--show", "--as-one", message] -> prepareAsOne publisher (Text.pack message) >>= display publisher
        ["--watch"] -> newIORef 0 >>= \failures -> forever (tick publisher failures >> sleep 120)
        [hash] | take 1 hash /= "-" -> publish publisher (Text.pack hash)
        _ -> die "publish --show: prints what would go to the public repository, with its hash last\npublish --show --as-one MESSAGE: the same as a single commit, which passes by one that may never go\npublish HASH: sends what was shown with this hash, and nothing newer"

display :: Publisher -> (Commit, [Leak]) -> IO ()
display publisher (commit, found) = do
    printLog publisher.repository commit
    unless (null found) do
        Text.IO.hPutStrLn stderr (Text.unlines ("\nThis can't go:" : map shown found))
        exitFailure
    verify publisher.repository commit
    Text.IO.putStrLn ("\nIf all of this may be public: publish " <> commit)

fromEnvironment :: IO Publisher
fromEnvironment = do
    directory <- getEnv "PUBLISH_DIRECTORY"
    source <- (,) <$> getEnv "PUBLISH_SOURCE" <*> getEnv "PUBLISH_REF"
    remotes <- maybe [] words <$> lookupEnv "PUBLISH_REMOTES"
    rules <- getEnv "PUBLISH_RULES"
    secrets <- getEnv "PUBLISH_SECRETS" >>= Aeson.eitherDecodeFileStrict >>= either fail pure
    key <- getEnv "PUBLISH_READER_KEY"
    signingKey <- getEnv "PUBLISH_SIGNING_KEY"
    let repository = Repository{directory = directory <> "/repository.git", source, signingKey, remotes}
    pure
        Publisher
            { repository
            , state = directory <> "/judged"
            , leaks = leaksIn repository secrets rules
            , reads = objections (\request -> request{endpoint = request.endpoint{key = KeyFile key}}) repository
            , tell = patricia
            }

-- | Tells the agent Patricia, whose ledger is away while a deploy restarts it.
patricia :: Text -> IO ()
patricia text = Run.withOwnLedger "@Patricia" (\ledger -> Run.tell ledger "Patricia" "publish" text) `catches` [Handler \(why :: IOException) -> again why, Handler \(why :: ConnectionFailure) -> again why, Handler \(why :: Kushim.LedgerError) -> again why]
  where
    again :: (Exception why) => why -> IO ()
    again why = hPutStrLn stderr ("Patricia: " <> displayException why) >> sleep 30 >> patricia text
