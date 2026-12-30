{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE Trustworthy #-}

-- | Programs that code finds as it is compiled, so that what runs later doesn't depend on a @PATH@.
module Replumb.BuildTime (builtIn) where

import Data.List qualified as List
import Data.String qualified as String
import Language.Haskell.TH qualified as TH
import Language.Haskell.TH.Syntax qualified as TH
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.FilePath qualified as FilePath
import System.IO.Unsafe qualified as Unsafe

-- | The path in the Nix store of the program that the build's @PATH@ has: @$(builtIn "rg")@. The build fails if it has none.
builtIn :: String -> TH.Q TH.Exp
builtIn name =
    TH.runIO (Directory.findExecutable name) >>= \case
        Just path | "/nix/store/" `List.isPrefixOf` path -> TH.addDependentFile path >> [|String.fromString (located $(TH.litE (TH.stringL path)))|]
        found -> fail (name <> " isn't among the build's inputs" <> foldMap (" but at " <>) found)

-- | The program itself, or the one of its name in @$REPLUMB_TOOLS@, which a copy that runs without the store has.
located :: FilePath -> FilePath
located path = maybe path (FilePath.</> FilePath.takeFileName path) elsewhere

elsewhere :: Maybe FilePath
elsewhere = Unsafe.unsafePerformIO (Environment.lookupEnv "REPLUMB_TOOLS")
{-# NOINLINE elsewhere #-}
