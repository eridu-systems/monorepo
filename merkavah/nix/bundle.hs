-- | Copies programs of the Nix store, and of what they refer to only what they load, into a directory that can be anywhere: @bundle PLAN OUT@. ./bundle.nix has the plan, and says what is where.
--
-- Libraries are all in @lib/@, and found from where the one that needs them is. A program's interpreter can only be an absolute path: @interpreters@ lists the programs, each with the offset of the zeros that whoever unpacks it writes the interpreter's path into.
module Main (main) where

import Control.Monad (filterM, forM_, unless, when)
import Data.Aeson (FromJSON, eitherDecodeFileStrict)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as ByteString
import Data.Char (isAsciiLower, isDigit, isSpace)
import Data.Foldable (traverse_)
import Data.IORef
import Data.List (groupBy, isPrefixOf, nub, sort, stripPrefix)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text
import GHC.Generics (Generic)
import Loading
import System.Directory
import System.Environment (getArgs)
import System.FilePath
import System.Posix.Files (setFileMode)
import System.Process (callProcess, readProcess)

data Plan = Plan
    { files :: Map FilePath FilePath
    -- ^ by where they go
    , libraries :: Map String FilePath
    , without :: [String]
    , units :: [String]
    -- ^ the packages of GHC's
    , packages :: FilePath
    -- ^ GHC's directory of them
    , libc :: FilePath
    }
    deriving (Generic)

instance FromJSON Plan

data Bundle = Bundle {plan :: Plan, out :: FilePath, taken :: IORef (Map String FilePath)}

main :: IO ()
main = do
    [file, out] <- getArgs
    plan <- either fail pure =<< eitherDecodeFileStrict file
    taken <- newIORef Map.empty
    let bundle = Bundle{..}
    -- first, as these are taken where there are two of a name
    forM_ (Map.toList plan.libraries) (uncurry (library bundle))
    forM_ (Map.toList plan.files) \(target, source) -> do
        directory <- doesDirectoryExist source
        if directory
            then filesBelow source "." >>= traverse_ \inside -> place bundle (source </> inside) (out </> target </> inside)
            else canonicalizePath source >>= \real -> place bundle real (out </> target)
    copyPackages bundle
    programs <-
        filesBelow out "." >>= traverse \inside -> do
            link <- pathIsSymbolicLink (out </> inside)
            if link then pure Nothing else fmap (\offset -> show offset <> " " <> inside) <$> loosen out (out </> inside)
    writeFile (out </> "interpreters") (unlines (sort (catMaybes programs)))

place :: Bundle -> FilePath -> FilePath -> IO ()
place bundle source target = do
    link <- pathIsSymbolicLink source
    to <- if link then getSymbolicLinkTarget source else pure "/"
    if isRelative to
        then createDirectoryIfMissing True (takeDirectory target) >> createFileLink to target
        else copy source target >> loadedBy bundle source

copy :: FilePath -> FilePath -> IO ()
copy source target = do
    createDirectoryIfMissing True (takeDirectory target)
    runs <- executable <$> getPermissions source
    copyFile source target
    setFileMode target (if runs then 0o755 else 0o644)

-- * Libraries

library :: Bundle -> String -> FilePath -> IO ()
library bundle name path = do
    real <- canonicalizePath path
    Map.lookup name <$> readIORef bundle.taken >>= \case
        Just other -> when (other /= real && name `Map.notMember` bundle.plan.libraries) do
            same <- (==) <$> ByteString.readFile other <*> ByteString.readFile real
            unless same (putStrLn ("two of " <> name <> ": " <> other <> " is taken, and not " <> real))
        Nothing -> do
            modifyIORef' bundle.taken (Map.insert name real)
            copy real (bundle.out </> "lib" </> name)
            loadedBy bundle real

-- | Takes along what the file is linked with, and what it opens by a name.
loadedBy :: Bundle -> FilePath -> IO ()
loadedBy bundle path = do
    real <- canonicalizePath path
    bytes <- ByteString.readFile real
    when (isELF bytes) do
        directories <- splitOn ':' . strip <$> readProcess "patchelf" ["--print-rpath", real] ""
        needed <- linked real
        forM_ (filter (\name -> name `elem` needed || name `notElem` bundle.plan.without) (nub (needed <> opened bytes))) \name -> do
            let places = [fromOrigin (takeDirectory real) directory </> name | directory <- directories <> [bundle.plan.libc]]
            filterM isLibrary places >>= \case
                found : _ -> library bundle name found
                [] -> when (name `elem` needed) (fail (path <> " needs " <> name <> ", which isn't in " <> unwords directories))
  where
    fromOrigin origin = Text.unpack . Text.replace "$ORIGIN" (Text.pack origin) . Text.pack

isLibrary :: FilePath -> IO Bool
isLibrary file = doesFileExist file >>= \there -> if there then isELF <$> ByteString.readFile file else pure False

-- * GHC's packages

type Package = Map Text.Text Text.Text

-- | Copies the packages of GHC's that the plan names, and those they depend on.
copyPackages :: Bundle -> IO ()
copyPackages bundle = do
    createDirectoryIfMissing True (bundle.out </> "ghc/lib/package.conf.d")
    confs <- filter ((== ".conf") . takeExtension) <$> listDirectory bundle.plan.packages
    there <- Map.fromList <$> traverse (\conf -> (\package -> (field "id" package, (conf, package))) . fieldsOf <$> Text.readFile (bundle.plan.packages </> conf)) confs
    let wanted = [unit | (unit, (_, package)) <- Map.toList there, field "name" package `elem` bundle.plan.units]
        close taken [] = taken
        close taken (unit : later)
            | unit `Map.member` taken = close taken later
            | otherwise = let it = there Map.! unit in close (Map.insert unit it taken) (words (field "depends" (snd it)) <> later)
    forM_ (Map.toList (close Map.empty wanted)) \(unit, (conf, package)) -> copyPackage bundle unit conf package

copyPackage :: Bundle -> String -> FilePath -> Package -> IO ()
copyPackage bundle unit conf package = do
    root <- takeDirectory . takeDirectory <$> canonicalizePath (bundle.plan.packages </> conf)
    let directories name = words (Text.unpack (Text.replace "${pkgroot}" (Text.pack root) (Map.findWithDefault "" name package)))
        target = "ghc/lib/units" </> unit
    forM_ (directories "import-dirs") \directory ->
        filesBelow directory "." >>= traverse_ \file -> when (takeExtension file == ".dyn_hi") (copy (directory </> file) (bundle.out </> target </> file))
    forM_ (words (field "hs-libraries" package)) \name -> forM_ (directories "dynamic-library-dirs") \directory -> do
        there <- doesDirectoryExist directory
        files <- if there then listDirectory directory else pure []
        forM_ (filter (isOfHaskell name) files) \file -> library bundle file (directory </> file)
    forM_ (words (field "extra-libraries" package)) \name -> forM_ (directories "dynamic-library-dirs") \directory -> do
        let file = directory </> "lib" <> name <> ".so"
        found <- isLibrary file
        when found do
            soname <- strip <$> readProcess "patchelf" ["--print-soname", file] ""
            library bundle soname file
            let link = bundle.out </> "lib" </> "lib" <> name <> ".so"
            there <- doesPathExist link
            unless there (createFileLink soname link)
    -- GHC itself reads this one
    constants <- filterM doesFileExist [directory </> "DerivedConstants.h" | directory <- directories "include-dirs"]
    forM_ constants \header -> copy header (bundle.out </> target </> "DerivedConstants.h")
    let inside = Text.pack ("${pkgroot}/units/" <> unit)
        placed =
            Map.fromList ([("import-dirs", inside)] <> [("include-dirs", inside) | not (null constants)] <> [(name, "${pkgroot}/../../lib") | name <- ["library-dirs", "library-dirs-static", "dynamic-library-dirs"]])
                -- neither C's headers nor documentation come along
                <> foldr Map.delete package ["include-dirs", "data-dir", "haddock-interfaces", "haddock-html"]
    Text.writeFile (bundle.out </> "ghc/lib/package.conf.d" </> conf) (Text.concat [name <> ":\n" <> (if Text.null value then "" else "    " <> value <> "\n") | (name, value) <- Map.toList placed])

fieldsOf :: Text.Text -> Package
fieldsOf text = Map.fromList [(name, Text.strip (Text.drop 1 value)) | group <- groupBy (\_ line -> Text.all isSpace (Text.take 1 line)) (Text.lines text), let (name, value) = Text.breakOn ":" (Text.unlines group)]

field :: Text.Text -> Package -> String
field name = Text.unpack . Map.findWithDefault "" name

-- | Whether a file is the shared library, of the threaded runtime or not, that a name of @hs-libraries@ means.
isOfHaskell :: String -> FilePath -> Bool
isOfHaskell name file = case stripPrefix ("lib" <> name) file of
    Just rest | Just version <- stripPrefix "-ghc" (maybe rest id (stripPrefix "_thr" rest)), (number, ".so") <- splitExtension version -> all (\character -> isDigit character || character == '.') number
    _ -> False

-- * What finds its libraries from where it is

-- | Has the file find its libraries, and nothing in the store, and gives the offset of its interpreter, if it has one.
loosen :: FilePath -> FilePath -> IO (Maybe Int)
loosen out path = do
    original <- ByteString.readFile path
    offset <- if isELF original && not isLoader then fromHere else pure Nothing
    bytes <- if isELF original then ByteString.readFile path else pure original
    loose <- if isLoader then withSystemCache bytes else pure bytes
    let nowhere = if ByteString.elem '\0' loose then withoutStore loose else loose
    when (nowhere /= bytes) (ByteString.writeFile path nowhere)
    pure offset
  where
    isLoader = "ld-linux" `isPrefixOf` takeFileName path
    back = joinPath (map (const "..") (splitDirectories (makeRelative out (takeDirectory path)))) </> "lib"
    fromHere = do
        callProcess "strip" ["--strip-all", path]
        callProcess "patchelf" ["--set-rpath", if takeDirectory path == out </> "lib" then "$ORIGIN" else "$ORIGIN" </> back, path]
        -- some libraries have an interpreter, which nothing reads
        if ".so" `Text.isInfixOf` Text.pack (takeFileName path) then pure Nothing else Just <$> emptyInterpreter path

-- | Makes room for an interpreter's path, and says where.
emptyInterpreter :: FilePath -> IO Int
emptyInterpreter path = do
    callProcess "patchelf" ["--set-interpreter", ByteString.unpack room, path]
    (before, found) <- ByteString.breakSubstring room <$> ByteString.readFile path
    let after = ByteString.drop (ByteString.length room) found
    when (ByteString.null found || room `ByteString.isInfixOf` after) (fail (path <> " hasn't its interpreter's path once"))
    ByteString.writeFile path (before <> ByteString.map (const '\0') room <> after)
    pure (ByteString.length before)
  where
    room = ByteString.replicate 4000 'x'

-- | The loader with the system's cache of libraries, as what isn't here is the system's, such as its graphics drivers.
withSystemCache :: ByteString -> IO ByteString
withSystemCache bytes = case ByteString.breakSubstring cache bytes of
    (before, found)
        | not (ByteString.null found)
        , (outside, _) <- ByteString.spanEnd (`notElem` ("/\0" :: String)) before
        , Just start <- ByteString.stripSuffix "/nix/store/" outside ->
            pure (start <> cache <> ByteString.replicate (ByteString.length before - ByteString.length start) '\0' <> ByteString.drop (ByteString.length cache) found)
    _ -> fail "the loader has no cache in the store"
  where
    cache = "/etc/ld.so.cache\0"

-- | Has other text, as long, where the bytes name the store: what is left of its paths in a binary is read where nothing better was told, and must not find a store that happens to be there.
withoutStore :: ByteString -> ByteString
withoutStore = ByteString.concat . go
  where
    go bytes = case ByteString.elemIndex '/' bytes of
        Nothing -> [bytes]
        Just at
            | Just path <- ByteString.stripPrefix "nix/store/" rest -> before : "not/there/" : hashIn (const True) path
            | otherwise -> before : hashIn ("-" `ByteString.isPrefixOf`) rest
          where
            (before, rest) = ByteString.splitAt (at + 1) bytes
    hashIn follows path
        | ByteString.length hash == 32, ByteString.all (\character -> isAsciiLower character || isDigit character) hash, follows later = ByteString.replicate 32 '0' : go later
        | otherwise = go path
      where
        (hash, later) = ByteString.splitAt 32 path

-- * Text

strip :: String -> String
strip = Text.unpack . Text.strip . Text.pack

splitOn :: Char -> String -> [String]
splitOn separator = map Text.unpack . Text.splitOn (Text.singleton separator) . Text.pack
