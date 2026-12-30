-- | Serves sessions at the address it is given, a Unix socket's path or HOST:PORT. It says so once it listens. Who has the user's identity may run anything, and so may those in the user's file `authorized`, a line NAME IDENTITY each.
module Main (main) where

import Data.Maybe (isJust)
import Data.Text qualified as Text
import Facetious (addressFromText, identity, listenAt, loadKeyPair, nameOf, readNames, userDirectory)
import Options.Applicative qualified as Options
import Replumb.Session (serveSessions)
import System.FilePath ((</>))
import System.IO (hFlush, stdout)

main :: IO ()
main = do
    address <- Options.execParser (Options.info (addressParser Options.<**> Options.helper) (Options.progDesc "Serve Haskell sessions to the user's identity, and to those in the user's file `authorized`"))
    directory <- userDirectory
    keys <- loadKeyPair (directory </> "identity")
    socket <- listenAt address
    putStrLn "listening" >> hFlush stdout
    let allowed client
            | client == identity keys = pure True
            | otherwise = maybe False (\names -> isJust (nameOf names client)) <$> readNames (directory </> "authorized")
    serveSessions allowed keys socket
  where
    addressParser = Options.argument (Options.maybeReader (addressFromText . Text.pack)) (Options.metavar "ADDRESS" <> Options.help "Where to listen: a Unix socket's path or HOST:PORT")
