-- | A program's window: a client of the server that its sibling `<name>-server` is, started if there is none. Arguments, and no runtime directory to have a socket in, are the server's own (`--local`, `--build-rc`): it runs in this process's place.
module Main (main) where

import Hekhal.Internal.Client qualified as Client
import System.Environment (getArgs, getExecutablePath)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Posix.Process (executeFile)

main :: IO ()
main = do
    self <- getExecutablePath
    let server = takeDirectory self </> takeFileName self <> "-server"
    getArgs >>= \case
        [] -> Client.socketPath server >>= maybe (executeFile server False ["--local"] Nothing) (`Client.run` server)
        arguments -> executeFile server False arguments Nothing
