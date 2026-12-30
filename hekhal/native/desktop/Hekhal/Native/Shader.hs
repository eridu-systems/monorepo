{-# LANGUAGE TemplateHaskell #-}

-- | The program that draws drops, for the GPU.
module Hekhal.Native.Shader (
    drop,
) where

import Prelude hiding (drop)

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Unsafe (unsafePackAddressLen)
import Language.Haskell.TH (appE, integerL, litE, stringPrimL, varE)
import Language.Haskell.TH.Syntax (addDependentFile, runIO)
import System.IO.Temp (withSystemTempDirectory)
import System.IO.Unsafe (unsafePerformIO)
import System.Process (callProcess)

-- | As SPIR-V.
drop :: ByteString
drop =
    -- a copy is aligned, as SPIR-V has to be
    ByteString.copy
        $( do
            let source = "shaders/drop.frag"
            addDependentFile source
            code <- runIO $ withSystemTempDirectory "shader" \directory -> do
                let compiled = directory <> "/drop.spv"
                callProcess "glslang" ["-V", "--quiet", "-o", compiled, source]
                ByteString.readFile compiled
            let bytes = appE (appE (varE 'unsafePackAddressLen) (litE (integerL (fromIntegral (ByteString.length code))))) (litE (stringPrimL (ByteString.unpack code)))
            appE (varE 'unsafePerformIO) bytes
         )
