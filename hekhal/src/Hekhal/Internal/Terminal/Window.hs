-- | What a window's statements find of their terminal, in the REPL's session.
module Hekhal.Internal.Terminal.Window (environmentOfWindow) where

import Hekhal.Internal.Terminal.Link (Link (..))
import Replumb.Scope qualified as Scope
import System.Environment (getEnvironment)

-- | The environment of the window that the calling statement, or an action run with `REPL.inSession`, belongs to; the process's where there is none.
environmentOfWindow :: IO [(String, String)]
environmentOfWindow = (Scope.kept :: IO (Maybe Link)) >>= maybe getEnvironment (pure . (.environment))
