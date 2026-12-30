-- | The hekhal program: the shell, which an RC module's @main@ adds pages to.
module Main (main) where

import Hekhal.Shell qualified as Shell

main :: IO ()
main = Shell.main
