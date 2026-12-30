-- | What the tests need to run a stand-in program.
module ScriptSupport (writeScript, slowToStop) where

import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import System.Directory qualified as Directory
import System.Posix.Files qualified as Files
import System.Posix.IO qualified as Posix.IO
import System.Posix.IO.ByteString qualified as Posix.IO.ByteString

-- | A bash script, whose interpreter is the @bash@ on the PATH: a build sandbox has no @/usr/bin/env@ to find it with. Written through a descriptor closed on exec, so that no process started meanwhile holds it open for writing, which would make running the script fail as busy.
writeScript :: FilePath -> String -> IO FilePath
writeScript path body = do
    bash <- Directory.findExecutable "bash" >>= maybe (ioError (userError "no bash on the PATH")) pure
    let script = "#!" <> bash <> "\n" <> body
    Exception.bracket
        (Posix.IO.openFd path Posix.IO.WriteOnly Posix.IO.defaultFileFlags{Posix.IO.creat = Just Files.ownerModes, Posix.IO.cloexec = True})
        Posix.IO.closeFd
        \descriptor -> Monad.void (Posix.IO.ByteString.fdWrite descriptor (Text.Encoding.encodeUtf8 (Text.pack script)))
    pure path

-- | A script that runs the program and goes on for a second after it is told to stop, before it stops the program.
slowToStop :: FilePath -> FilePath -> IO FilePath
slowToStop path program =
    writeScript path (unlines ["trap 'sleep 1; kill \"$child\"' TERM", show program <> " \"$@\" <&0 &", "child=$!", "wait \"$child\"", "wait \"$child\""])
