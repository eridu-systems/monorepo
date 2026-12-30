{-# LANGUAGE OverloadedStrings #-}

-- | Asks for the URL twice with the token, for tests/secrets.nix.
module Main (main) where

import Control.Monad (replicateM_)
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy.Char8 qualified as Lazy
import Network.HTTP.Client
import Network.HTTP.Client.TLS (newTlsManager)
import System.Environment (getArgs)

main :: IO ()
main = do
    [url, token] <- getArgs
    manager <- newTlsManager
    request <- parseUrlThrow url
    replicateM_ 2 (httpLbs request{requestHeaders = [("Authorization", "Bearer " <> Char8.pack token)]} manager >>= Lazy.putStrLn . responseBody)
