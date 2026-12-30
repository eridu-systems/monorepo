-- | The documentation of names, those that input defines too. GHC keeps none for input, so that of each item is kept as an interface's is, under the module that the item was compiled as.
module Replumb.Internal.REPL.Docs (keep, forget, docsOf) where

import Control.DeepSeq qualified as DeepSeq
import Control.Exception qualified as Exception
import Control.Monad.IO.Class qualified as MonadIO
import Data.Foldable qualified as Foldable
import Data.IORef qualified as IORef
import GHC qualified
import GHC.Driver.Env qualified as GHC (hscEPS)
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import GHC.HsToCore.Docs qualified as GHC (extractDocs)
import GHC.Tc.Types qualified as GHC (TcGblEnv (..))
import GHC.Types.Name qualified as GHC (nameModule_maybe)
import GHC.Types.Unique.Map qualified as GHC (isNullUniqMap, lookupUniqMap)
import GHC.Unit.Env qualified as GHC (UnitEnv (..))
import GHC.Unit.External qualified as GHC (ExternalPackageState (..), ExternalUnitCache (..), PackageIfaceTable)
import GHC.Unit.Module.Env qualified as GHC (delModuleEnvList, extendModuleEnv, lookupModuleEnv)
import GHC.Unit.Module.ModIface qualified as GHC (emptyFullModIface, set_mi_docs)
import GHC.Unit.Types qualified as GHC (isInteractiveModule)

-- | Keeps what the comments of checked input say.
keep :: GHC.HscEnv -> GHC.TcGblEnv -> IO ()
keep env checked =
    GHC.extractDocs (GHC.hsc_dflags env) checked >>= Foldable.traverse_ \GHC.Docs{docs_decls} -> do
        -- Unevaluated, it would hold on to all of the compilation.
        Exception.evaluate (DeepSeq.rnf docs_decls)
        if GHC.isNullUniqMap docs_decls
            then pure ()
            else do
                module_ <- Exception.evaluate (GHC.tcg_mod checked)
                interface <- Exception.evaluate (GHC.set_mi_docs (Just GHC.emptyDocs{GHC.docs_decls}) (GHC.emptyFullModIface module_))
                changing env \interfaces -> GHC.extendModuleEnv interfaces module_ interface

-- | Drops what is kept of input that was compiled as these modules.
forget :: [GHC.Module] -> GHC.Ghc ()
forget modules = do
    env <- GHC.getSession
    MonadIO.liftIO do
        Foldable.traverse_ Exception.evaluate modules
        changing env (`GHC.delModuleEnvList` modules)

-- What the change uses has to be evaluated before: evaluating it may read the state that is being changed, which would wait for itself.
changing :: GHC.HscEnv -> (GHC.PackageIfaceTable -> GHC.PackageIfaceTable) -> IO ()
changing env change = IORef.atomicModifyIORef' (GHC.euc_eps (GHC.ue_eps (GHC.hsc_unit_env env))) \state -> (state{GHC.eps_PIT = change (GHC.eps_PIT state)}, ())

-- | The documentation of the name, if it has any.
docsOf :: GHC.Name -> GHC.Ghc (Either GHC.GetDocsFailure (Maybe [GHC.HsDoc GHC.GhcRn]))
docsOf name = case GHC.nameModule_maybe name of
    Just module_ | GHC.isInteractiveModule module_ -> do
        interfaces <- GHC.getSession >>= fmap GHC.eps_PIT . MonadIO.liftIO . GHC.hscEPS
        pure (Right (GHC.lookupModuleEnv interfaces module_ >>= GHC.mi_docs >>= \docs -> GHC.lookupUniqMap (GHC.docs_decls docs) name))
    _ -> fmap fst <$> GHC.getDocs name
