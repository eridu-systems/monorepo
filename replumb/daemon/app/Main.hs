-- | Serves the user's sessions at the path of a Unix socket, or at the socket that systemd hands it, until nothing has needed it for ten minutes. If another serves at the path, it ends at once. Who has the user's identity may run anything, and so may those in the user's file `authorized`, a line NAME IDENTITY each.
module Main (main) where

import Data.Maybe (isJust)
import Facetious (Address (UnixSocket), Listener (..), identity, listenAt, loadKeyPair, nameOf, readNames, userDirectory)
import Network.Socket (mkSocket, setCloseOnExecIfNeeded)
import Replumb.Daemon (serveSessions)
import Replumb.Interpreter (withInterpreter)
import System.Directory (XdgDirectory (XdgCache), getXdgDirectory)
import System.Environment (getArgs, lookupEnv)
import System.Exit (die)
import System.FilePath ((</>))

main :: IO ()
main = do
    given <- lookupEnv "LISTEN_FDS"
    socket <-
        getArgs >>= \case
            [] | isJust given -> setCloseOnExecIfNeeded 3 >> mkSocket 3
            [path] -> listenAt (UnixSocket path)
            _ -> die "usage: replumb SOCKET"
    directory <- userDirectory
    keys <- loadKeyPair (directory </> "identity")
    cache <- getXdgDirectory XdgCache "replumb"
    let allowed client
            | client == identity keys = pure True
            | otherwise = maybe False (\names -> isJust (nameOf names client)) <$> readNames (directory </> "authorized")
    withInterpreter cache \interpreter -> serveSessions interpreter 600 allowed Listener{keys, socket}
