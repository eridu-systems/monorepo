-- | Divides a directory of ./bundle.nix, so that what is needed first can come first: @pieces PIECES PLAN BUNDLE OUT@.
--
-- PLAN is the bundle's, and PIECES has the pieces in their order, each with its name and the files and directories that it is for. What these load goes along, if no piece before has it, and @rest@ is what is left. @OUT/NAME.files@ lists each, and @OUT/pieces/NAME.interpreters@ its programs.
module Main (main) where

import Control.Monad (filterM, foldM_)
import Data.Aeson (FromJSON, eitherDecodeFileStrict)
import Data.ByteString.Char8 qualified as ByteString
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Generics (Generic)
import Loading
import System.Directory (createDirectoryIfMissing, doesPathExist, pathIsSymbolicLink)
import System.Environment (getArgs)
import System.FilePath ((</>))

data Piece = Piece {name :: String, files :: [FilePath]}
    deriving (Generic)

instance FromJSON Piece

newtype Plan = Plan {without :: [String]}
    deriving (Generic)

instance FromJSON Plan

main :: IO ()
main = do
    [piecesFile, planFile, bundle, out] <- getArgs
    pieces <- either fail pure =<< eitherDecodeFileStrict piecesFile
    plan <- either fail pure =<< eitherDecodeFileStrict planFile
    offsets <- Map.fromList . map (\line -> let (offset, file) = break (== ' ') line in (drop 1 file, offset)) . lines <$> readFile (bundle </> "interpreters")
    createDirectoryIfMissing True (out </> "pieces")
    let divide taken piece = do
            roots <- concat <$> traverse (filesBelow bundle) piece.files
            now <- closure (loaded plan bundle) taken roots
            let files = Set.toList (now Set.\\ taken)
            writeFile (out </> piece.name <> ".files") (unlines files)
            writeFile (out </> "pieces" </> piece.name <> ".interpreters") (unlines [offset <> " " <> file | file <- files, Just offset <- [Map.lookup file offsets]])
            pure now
    foldM_ divide (Set.singleton "interpreters") (pieces <> [Piece "rest" ["."]])

-- | The files with all that these load.
closure :: (FilePath -> IO [FilePath]) -> Set FilePath -> [FilePath] -> IO (Set FilePath)
closure _ taken [] = pure taken
closure loads taken (file : later)
    | file `Set.member` taken = closure loads taken later
    | otherwise = loads file >>= closure loads (Set.insert file taken) . (<> later)

loaded :: Plan -> FilePath -> FilePath -> IO [FilePath]
loaded plan bundle file = do
    link <- pathIsSymbolicLink (bundle </> file)
    bytes <- if link then pure "" else ByteString.readFile (bundle </> file)
    if isELF bytes
        then do
            names <- linked (bundle </> file)
            filterM (doesPathExist . (bundle </>)) ["lib" </> name | name <- names <> filter (`notElem` plan.without) (opened bytes)]
        else pure []
