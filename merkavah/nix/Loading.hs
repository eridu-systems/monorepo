-- | What programs and libraries load, for who takes them along (./bundle.hs, ./pieces.hs).
module Loading (isELF, linked, opened, filesBelow) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as ByteString
import Data.Char (isAlphaNum, isAscii, isDigit)
import Data.List (sort)
import System.Directory (doesDirectoryExist, listDirectory, pathIsSymbolicLink)
import System.FilePath (normalise, (</>))
import System.Process (readProcess)

-- | Whether it is a program or a library, neither an object nor an archive.
isELF :: ByteString -> Bool
isELF bytes = "\x7f\&ELF" `ByteString.isPrefixOf` bytes && ByteString.take 1 (ByteString.drop 16 bytes) `elem` ["\2", "\3"]

-- | The names of the libraries that the file is linked with.
linked :: FilePath -> IO [String]
linked file = lines <$> readProcess "patchelf" ["--print-needed", file] ""

-- | The names of libraries among a file's strings, which it may open.
opened :: ByteString -> [String]
opened bytes = [ByteString.unpack text | text <- drop 1 (dropEnd1 (ByteString.split '\0' bytes)), isLibrary text]
  where
    dropEnd1 list = zipWith const list (drop 1 list)
    isLibrary text =
        "lib" `ByteString.isPrefixOf` text
            && ByteString.all (\character -> isAscii character && isAlphaNum character || character `elem` ("_.+-" :: String)) text
            && maybe False ((> 3) . ByteString.length) (ByteString.stripSuffix ".so" (withoutVersion text))
    withoutVersion text = case ByteString.spanEnd isDigit text of
        (before, digits) | not (ByteString.null digits), Just name <- ByteString.stripSuffix "." before -> withoutVersion name
        _ -> text

-- | The files of a directory, links among them, by their paths from there; of a file, itself.
filesBelow :: FilePath -> FilePath -> IO [FilePath]
filesBelow root path = do
    directory <- doesDirectoryExist (root </> path)
    link <- if directory then pathIsSymbolicLink (root </> path) else pure False
    if directory && not link
        then concat <$> (traverse (filesBelow root . (path </>)) . sort =<< listDirectory (root </> path))
        else pure [normalise path]
