-- | The agent's own program, for its statements.
module Merkavah.Program (become) where

import Merkavah.Become qualified as Become
import Merkavah.Me (Me, asMe)
import Replumb.Scope (variable)

-- | You become what your `main.hs` says now, once this turn is over: your context, your session and what is running stay. What GHC has against it is thrown, and then nothing changes. If the new program ends before your model has answered it, you are the one before again, and are told why.
become :: Me -> IO ()
become me = do
    program <- Become.program (\name -> variable name >>= maybe (ioError (userError ("your program isn't yours to change here: $" <> name <> " isn't set"))) pure)
    asMe me (Become.become program)
