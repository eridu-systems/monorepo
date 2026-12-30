-- | Serves the ledger in a file to the identities in another, who may all do everything in it. The service has the user's identity.
module Main (main) where

import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Facetious (Address (..), Listener (..), addressFromText, identity, identityToText, listenAt, loadKeyPair, nameOf, readNames, serve, userDirectory)
import Kushim (withLedger)
import Kushim.Remote (Access (..), serveLedger)
import Options.Applicative qualified as Options
import System.FilePath ((</>))
import System.IO (hFlush, stdout)
import System.Posix.Files (setFileMode)

main :: IO ()
main = do
    (file, address, guests) <- Options.execParser (Options.info (service Options.<**> Options.helper) (Options.progDesc "Serve the ledger in the file to those who are let in. Prints its own identity once it listens."))
    keys <- userDirectory >>= loadKeyPair . (</> "identity")
    socket <- listenAt address
    case address of
        -- Every user of the machine may knock: who they are is for the handshake.
        UnixSocket path -> setFileMode path 0o666
        TCP _ _ -> pure ()
    Text.putStrLn (identityToText (identity keys)) >> hFlush stdout
    let admitted who = (\names -> who <$ (names >>= (`nameOf` who))) <$> readNames guests
    withLedger file \ledger -> serve Listener{keys, socket} admitted \_ -> serveLedger Writing ledger
  where
    service =
        (,,)
            <$> Options.strArgument (Options.metavar "FILE" <> Options.help "The ledger, which is made if it isn't there")
            <*> Options.argument (Options.maybeReader (addressFromText . Text.pack)) (Options.metavar "ADDRESS" <> Options.help "Where to listen: a Unix socket's path or HOST:PORT")
            <*> Options.strArgument (Options.metavar "GUESTS" <> Options.help "A file with a line NAME IDENTITY for each who may read and write the ledger. It is read again whenever one connects")
