-- | nixos/build-hook.hs as nix runs it, given stand-ins for nix, the machines' reports and build-turn: @build-hook-test HOOK@.
module Main (main) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (forever, replicateM_, unless)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.Text (Text)
import GHC.Clock (getMonotonicTime)
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as Socket
import System.Directory (createDirectory, getTemporaryDirectory, removeFile)
import System.Environment (getArgs)
import System.FilePath ((</>))
import System.IO
import System.Posix.Files (setFileMode)
import System.Process

main :: IO ()
main = do
    [hook] <- getArgs
    directory <- (</> "build-hook-test") <$> getTemporaryDirectory
    createDirectory directory
    port <- answerReports
    let nix = directory </> "nix"
        turn = directory </> "turn"
        turns = directory </> "turns"
        come = directory </> "come"
        derivation = directory </> "light.drv"
        config = directory </> "config"
    -- takes every build and is done with it after a second
    program nix "#!/bin/sh\necho '# accept' >&2\nsleep 1\n"
    -- says what it was asked for, and waits for the file `come`, as build-turn does with a program that it runs
    program turn ("#!/bin/sh\necho \"$@\" >> " <> turns <> "\nwhile [ ! -e " <> come <> " ]; do sleep 0.1; done\n")
    writeFile derivation ""
    Aeson.encodeFile config $
        Aeson.object
            [ "reportPort" .= port
            , "turn" .= [turn]
            , "first" .= ([] :: [Text])
            , "heavyBuild" .= (2 :: Int)
            , "sizes" .= Aeson.object ["nixos-test" .= (3 :: Int)]
            , "machines" .= [machine "other" 1 []]
            , "here" .= machine "here" 0.1 ["big-parallel", "nixos-test"]
            ]

    (Just to, _, Just from, _) <- createProcess (proc hook [nix, config, "0"]){std_in = CreatePipe, std_err = CreatePipe}
    let write = Builder.hPutBuilder to
        -- about a derivation that needs the features
        asked features expected = do
            write (string "try" <> int 1 <> string "x86_64-linux" <> string (ByteString.Char8.pack derivation) <> int (length features) <> foldMap string features)
            hFlush to
            said <- ByteString.Char8.hGetLine from
            equal said ("# " <> expected)
    write (int 1 <> string "builders" <> string "@/machines" <> int 0)

    within 1.5 "heavy builds that wait hold up the others" (replicateM_ 20 (asked ["big-parallel"] "postpone"))
    asked ["nixos-test"] "postpone"
    asked ["big-parallel"] "postpone"
    readFile turns >>= \said -> equal (words said) ["2", "9", "3", "9"]
    writeFile come ""
    threadDelay 500_000
    asked ["big-parallel"] "decline"
    removeFile come

    asked ["big-parallel"] "postpone"
    within 5 "a build that was sent away isn't done until the turn of a waiting one comes" do
        asked [] "accept"
        hClose to
        _ <- ByteString.hGetContents from
        pure ()

-- | The port on which any machine says that it has much memory and no load.
answerReports :: IO Int
answerReports = do
    listener <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
    Socket.bind listener (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    Socket.listen listener 5
    _ <- forkIO $ forever do
        (connection, _) <- Socket.accept listener
        Socket.sendAll connection "8000000 8 0\n"
        Socket.close connection
    fromIntegral <$> Socket.socketPort listener

machine :: Text -> Double -> [Text] -> Aeson.Value
machine name speed features =
    Aeson.object
        [ "hostName" .= name
        , "address" .= ("127.0.0.1" :: Text)
        , "system" .= ("x86_64-linux" :: Text)
        , "sshUser" .= ("nixbuild" :: Text)
        , "sshKey" .= ("/key" :: Text)
        , "maxJobs" .= (1 :: Int)
        , "speedFactor" .= speed
        , "supportedFeatures" .= features
        , "preferLocalBuildOnly" .= False
        ]

program :: FilePath -> String -> IO ()
program path text = writeFile path text >> setFileMode path 0o755

int :: Int -> Builder.Builder
int = Builder.word64LE . fromIntegral

string :: ByteString -> Builder.Builder
string value = int (ByteString.length value) <> Builder.byteString value <> Builder.byteString (ByteString.replicate (negate (ByteString.length value) `mod` 8) 0)

within :: Double -> String -> IO () -> IO ()
within seconds problem action = do
    start <- getMonotonicTime
    action
    end <- getMonotonicTime
    unless (end - start < seconds) (fail problem)

equal :: (Eq a, Show a) => a -> a -> IO ()
equal found expected = unless (found == expected) (fail (show found <> " isn't " <> show expected))
