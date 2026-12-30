-- | The desktops' hekhal in a window: Haskell sessions on `<Spc>s`, the servers that have some on `<Spc>h`, and the agents of Merkavah on `<Spc>n`. `<Spc><Spc>` lists them all.
module Main (main) where

import Hekhal (defaultHekhal, hekhal, startAt)
import Hekhal.Replumb (replumb)
import Hekhal.Switcher (switching)
import Kushim (Mark (..))
import Merkavah.Pages (agents)
import System.Environment (lookupEnv)

main :: IO ()
main = do
    -- as `merkavah chat` takes it, to look at another ledger
    ledgers <- maybe ["@Patricia", "@Nammu", "@Opus-5", "@Astra", "@Opus-4.5", "@Opus-4.6", "@Fable"] pure <$> lookupEnv "MERKAVAH_LEDGER"
    hekhal $
        mconcat
            [ defaultHekhal
            , replumb
            , agents (.name) "@nick@" ledgers
            , switching [("<Spc>s", "session:here"), ("<Spc>h", "servers"), ("<Spc>n", "agents")]
            , startAt "session:here"
            ]
