-- | What GHC's types are made of, and how what GHC prints reads in the session.
module Replumb.Internal.REPL.Types (constructorsIn, render) where

import Data.Text (Text)
import Data.Text qualified as Text
import GHC qualified
import GHC.Core.Type qualified as GHC (splitTyConApp_maybe)
import GHC.Driver.Env qualified as GHC (hsc_units)
import GHC.Driver.Ppr qualified as GHC (showSDocForUser)
import GHC.Utils.Outputable qualified as GHC (SDoc)

-- | The type constructors that the type is written with.
constructorsIn :: GHC.Type -> [GHC.TyCon]
constructorsIn = maybe [] (\(constructor, types) -> constructor : concatMap constructorsIn types) . GHC.splitTyConApp_maybe

-- | With names as code in the session's scope writes them.
render :: GHC.SDoc -> GHC.Ghc Text
render doc = do
    context <- GHC.getNamePprCtx
    dynFlags <- GHC.getSessionDynFlags
    units <- GHC.hsc_units <$> GHC.getSession
    pure (Text.pack (GHC.showSDocForUser dynFlags units context doc))
