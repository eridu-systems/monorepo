-- | The file operations of "System.Directory", "System.Posix.Files" and "Data.ByteString" that replumb's own use. They take paths that are relative to the directory of the statement that runs them ("Replumb.Internal.Session"), not the process's.
module Replumb.Internal.Directory (
    doesDirectoryExist,
    doesFileExist,
    doesPathExist,
    listDirectory,
    createDirectoryIfMissing,
    copyFileWithMetadata,
    renamePath,
    removeFile,
    removeDirectory,
    removeDirectoryRecursive,
    removePathForcibly,
    pathIsSymbolicLink,
    createFileLink,
    getSymbolicLinkTarget,
    setFileTimesHiRes,
    getFileSize,
    getModificationTime,
    getPermissions,
    findExecutablesInDirectories,
    getSymbolicLinkStatus,
    getFileStatus,
    setFileMode,
    readFile,
    writeFile,
    appendFile,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (POSIXTime)
import Replumb.Internal.Session qualified as Session
import System.Directory qualified as Directory
import System.Posix.Files qualified as Posix
import System.Posix.Types (FileMode)
import Prelude hiding (appendFile, readFile, writeFile)

resolved :: (FilePath -> IO a) -> FilePath -> IO a
resolved operation path = Session.resolve path >>= operation

-- | Whether the path is a directory.
doesDirectoryExist :: FilePath -> IO Bool
doesDirectoryExist = resolved Directory.doesDirectoryExist

-- | Whether the path is a file.
doesFileExist :: FilePath -> IO Bool
doesFileExist = resolved Directory.doesFileExist

-- | Whether anything is at the path.
doesPathExist :: FilePath -> IO Bool
doesPathExist = resolved Directory.doesPathExist

-- | The entries of the directory.
listDirectory :: FilePath -> IO [FilePath]
listDirectory = resolved Directory.listDirectory

-- | Makes the directory, and those above it if asked.
createDirectoryIfMissing :: Bool -> FilePath -> IO ()
createDirectoryIfMissing parents = resolved (Directory.createDirectoryIfMissing parents)

-- | Copies the file, with its permissions and times.
copyFileWithMetadata :: FilePath -> FilePath -> IO ()
copyFileWithMetadata from to = do
    absoluteFrom <- Session.resolve from
    absoluteTo <- Session.resolve to
    Directory.copyFileWithMetadata absoluteFrom absoluteTo

-- | Moves the file or directory.
renamePath :: FilePath -> FilePath -> IO ()
renamePath from to = do
    absoluteFrom <- Session.resolve from
    absoluteTo <- Session.resolve to
    Directory.renamePath absoluteFrom absoluteTo

-- | Removes the file.
removeFile :: FilePath -> IO ()
removeFile = resolved Directory.removeFile

-- | Removes the directory, which must be empty.
removeDirectory :: FilePath -> IO ()
removeDirectory = resolved Directory.removeDirectory

-- | Removes the directory and what is in it.
removeDirectoryRecursive :: FilePath -> IO ()
removeDirectoryRecursive = resolved Directory.removeDirectoryRecursive

-- | Removes what is at the path, if anything, in directories that can't be written to as well.
removePathForcibly :: FilePath -> IO ()
removePathForcibly = resolved Directory.removePathForcibly

-- | Whether the path is a symbolic link.
pathIsSymbolicLink :: FilePath -> IO Bool
pathIsSymbolicLink = resolved Directory.pathIsSymbolicLink

-- | Makes a symbolic link at the second path to the first, which is as it is.
createFileLink :: FilePath -> FilePath -> IO ()
createFileLink target = resolved (Directory.createFileLink target)

-- | Where the symbolic link points, as it is written.
getSymbolicLinkTarget :: FilePath -> IO FilePath
getSymbolicLinkTarget = resolved Directory.getSymbolicLinkTarget

-- | Sets the access and modification times of the path.
setFileTimesHiRes :: FilePath -> POSIXTime -> POSIXTime -> IO ()
setFileTimesHiRes path access modification = resolved (\absolute -> Posix.setFileTimesHiRes absolute access modification) path

-- | The size of the file.
getFileSize :: FilePath -> IO Integer
getFileSize = resolved Directory.getFileSize

-- | When the file was last changed.
getModificationTime :: FilePath -> IO UTCTime
getModificationTime = resolved Directory.getModificationTime

-- | What the owner may do with the path.
getPermissions :: FilePath -> IO Directory.Permissions
getPermissions = resolved Directory.getPermissions

-- | The executables of the name in the directories, which are relative to the statement's directory if they are relative.
findExecutablesInDirectories :: [FilePath] -> String -> IO [FilePath]
findExecutablesInDirectories directories name = do
    absolute <- traverse Session.resolve directories
    Directory.findExecutablesInDirectories absolute name

-- | The status of the path itself, not of what a link points to.
getSymbolicLinkStatus :: FilePath -> IO Posix.FileStatus
getSymbolicLinkStatus = resolved Posix.getSymbolicLinkStatus

-- | The status of the path.
getFileStatus :: FilePath -> IO Posix.FileStatus
getFileStatus = resolved Posix.getFileStatus

-- | Sets the permissions of the path.
setFileMode :: FilePath -> FileMode -> IO ()
setFileMode path mode = resolved (`Posix.setFileMode` mode) path

-- | The bytes of the file.
readFile :: FilePath -> IO ByteString
readFile = resolved ByteString.readFile

-- | Writes the bytes to the file.
writeFile :: FilePath -> ByteString -> IO ()
writeFile path bytes = resolved (`ByteString.writeFile` bytes) path

-- | Adds the bytes to the end of the file.
appendFile :: FilePath -> ByteString -> IO ()
appendFile path bytes = resolved (`ByteString.appendFile` bytes) path
