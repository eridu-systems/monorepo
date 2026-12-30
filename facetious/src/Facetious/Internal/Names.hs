-- | Files that give identities names, a line @NAME IDENTITY@ for each, or @NAME IDENTITY ADDRESS@ where a server is known to listen: the servers a client knows, a user's petnames, and who may connect to a machine. A line that starts with @#@ is a comment.
module Facetious.Internal.Names (
    Names,
    readNames,
    Peer (..),
    readPeers,
    addName,
    addPeer,
    nameOf,
) where

import Control.Exception (tryJust)
import Control.Monad (guard, unless)
import Data.ByteString qualified as ByteString
import Data.Char (isSpace)
import Data.Foldable (toList)
import Data.List (unsnoc)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Facetious.Internal.Address (Address, addressFromText, addressToText)
import Facetious.Internal.Identity (Identity, identityFromText, identityToText)
import System.Directory qualified as Directory
import System.FilePath (takeDirectory)
import System.IO.Error (isDoesNotExistError)

-- | The identities of each name: several for a person with several devices.
type Names = Map Text (Set Identity)

-- | A line of a file.
data Peer = Peer {name :: Text, identity :: Identity, address :: Maybe Address}
    deriving stock (Eq, Show)

-- | The names in the file, or 'Nothing' if there is none. Throws an 'IOError' that names the line that is neither a name with its identity nor a comment.
readNames :: FilePath -> IO (Maybe Names)
readNames path = fmap (\peers -> Map.fromListWith (<>) [(peer.name, Set.singleton peer.identity) | peer <- peers]) <$> readPeers path

-- | The lines of the file, as 'readNames' reads it.
readPeers :: FilePath -> IO (Maybe [Peer])
readPeers path =
    tryJust (guard . isDoesNotExistError) (ByteString.readFile path) >>= \case
        Left () -> pure Nothing
        Right bytes -> either malformed (pure . Just) (parse (Text.decodeUtf8Lenient bytes))
  where
    malformed line = ioError (userError (path <> ":" <> show line <> ": not a name with an identity, and an address if it has one"))

-- | The number of the first malformed line, if there is one.
parse :: Text -> Either Int [Peer]
parse text = concat <$> traverse named (zip [1 ..] (Text.lines text))
  where
    named (number, line)
        | Text.null entry || "#" `Text.isPrefixOf` entry = Right []
        | otherwise = maybe (Left number) (Right . pure) (peerOf [] (Text.groupBy (\one other -> isSpace one == isSpace other) entry))
      where
        entry = Text.strip line
    -- the last word that is an identity has the name before it and the address after it
    peerOf after pieces = case unsnoc pieces of
        Nothing -> Nothing
        Just (before, word)
            | Just identity <- identityFromText word ->
                let name = Text.stripEnd (Text.concat before)
                    address = Text.strip (Text.concat after)
                 in if Text.null name then Nothing else if Text.null address then Just (Peer name identity Nothing) else Peer name identity . Just <$> addressFromText address
            | otherwise -> peerOf (word : after) before

-- | Adds a line to the file, which is made if it isn't there.
addPeer :: FilePath -> Peer -> IO ()
addPeer path peer = do
    unless (parse line == Right [peer]) (ioError (userError (show peer.name <> " can't be a name in " <> path)))
    Directory.createDirectoryIfMissing True (takeDirectory path)
    existing <- either (\() -> ByteString.empty) id <$> tryJust (guard . isDoesNotExistError) (ByteString.readFile path)
    let separator = if ByteString.null existing || "\n" `ByteString.isSuffixOf` existing then "" else "\n"
    ByteString.appendFile path (Text.encodeUtf8 (separator <> line))
  where
    line = Text.unwords ([peer.name, identityToText peer.identity] <> map addressToText (toList peer.address)) <> "\n"

addName :: FilePath -> Text -> Identity -> IO ()
addName path name identity = addPeer path Peer{name, identity, address = Nothing}

nameOf :: Names -> Identity -> Maybe Text
nameOf names identity = fst <$> Map.lookupMin (Map.filter (Set.member identity) names)
