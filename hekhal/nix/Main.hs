-- | Hekhal with Haskell sessions, for who has no configuration of their own.
module Main (main) where

import Hekhal (defaultHekhal, hekhal, startAt)
import Hekhal.Replumb (replumb)
import Hekhal.Switcher (switching)

main :: IO ()
main = hekhal (defaultHekhal <> replumb <> switching [("<Spc>s", "session:here"), ("<Spc>h", "servers")] <> startAt "session:here")
