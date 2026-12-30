{-# LANGUAGE Trustworthy #-}

-- | "Data.Text.IO" for statements, which have it as @Text@ and @Text.IO@: what "Replumb.Prelude" has of it, and the rest.
module Replumb.Text.IO (
    putStr,
    putStrLn,
    getLine,
    getContents,
    interact,
    readFile,
    writeFile,
    appendFile,
    module Data.Text.IO,
) where

import Data.Text.IO hiding (appendFile, getContents, getLine, interact, putStr, putStrLn, readFile, writeFile)
import Replumb.Prelude
import Prelude ()
