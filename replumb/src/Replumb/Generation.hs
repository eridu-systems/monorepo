{-# LANGUAGE Trustworthy #-}

-- | A generation is a host's whole view of a configuration, a directory. It holds @package-db/@, a package database with the configuration module "RC" compiled in it and what that needs, and @config.json@, the configuration's pure values, and @source/RC.hs@, the module's source. A host loads one by starting its REPL session with the package database and the module in scope ('Replumb.REPL.loadGeneration'). "Replumb.Generation.Build" makes one in a directory.
module Replumb.Generation (
    Generation (..),
    packageDatabase,
    configurationFile,
    searchIndexFile,
    sourceFile,
    moduleName,
) where

import Data.Text qualified as Text
import System.FilePath ((</>))

-- | A directory that holds a built configuration.
newtype Generation = Generation {directory :: FilePath}
    deriving (Eq, Show)

-- | The package database of the generation.
packageDatabase :: Generation -> FilePath
packageDatabase generation = generation.directory </> "package-db"

-- | The JSON file of the generation's configuration.
configurationFile :: Generation -> FilePath
configurationFile generation = generation.directory </> "config.json"

-- | The file of the generation's search index, which is made when it is built, so that a host that loads it needn't read the interfaces of every module it sees.
searchIndexFile :: Generation -> FilePath
searchIndexFile generation = generation.directory </> "search-index"

-- | The RC module's source, which the session reads the imports of, so that they are in scope as the module's own are.
sourceFile :: Generation -> FilePath
sourceFile generation = generation.directory </> "source" </> Text.unpack moduleName <> ".hs"

-- | The module of a generation that holds the configuration.
moduleName :: Text.Text
moduleName = "RC"
