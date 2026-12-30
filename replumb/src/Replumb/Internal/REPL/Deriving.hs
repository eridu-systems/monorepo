-- | 'Serialise' instances that the REPL derives for the types of its input. They are there only while it compiles what saves or reads a value, so code never sees them.
module Replumb.Internal.REPL.Deriving (lacking, derived) where

import Codec.Serialise (Serialise)
import Control.Monad.Catch qualified as Catch
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import GHC qualified
import GHC.Core.DataCon qualified as GHC (dataConOrigArgTys)
import GHC.Core.InstEnv qualified as GHC (ClsInst (..), extendInstEnvList, filterInstEnv, instEnvElts)
import GHC.Core.RoughMap qualified as GHC (RoughMatchTc (..))
import GHC.Core.TyCo.Rep qualified as GHC (scaledThing)
import GHC.Core.TyCon qualified as GHC (tyConVisibleTyVars)
import GHC.Core.Type qualified as GHC (isLiftedTypeKind, tyVarKind)
import GHC.Data.EnumSet qualified as EnumSet
import GHC.Driver.DynFlags qualified as GHC (xopt_set)
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import GHC.Driver.Monad qualified as GHC (modifySession)
import GHC.Generics (Generic)
import GHC.LanguageExtensions qualified as Extension
import GHC.Runtime.Context qualified as GHC (InteractiveContext (..))
import GHC.ThToHs qualified as GHC (convertToHsDecls)
import GHC.Types.Basic qualified as GHC (Origin (..))
import GHC.Types.Name qualified as GHC (getOccString, nameModule_maybe)
import GHC.Types.SourceError qualified as GHC (SourceError)
import GHC.Unit.Types qualified as GHC (isInteractiveModule)
import Language.Haskell.TH.Syntax qualified as TH
import Replumb.Internal.REPL.Bridge qualified as Bridge
import Replumb.Internal.REPL.Imports qualified as Imports
import Replumb.Internal.REPL.Types qualified as Types

-- | The types of the input that a value of this type can hold and that have no 'Serialise' instance.
lacking :: GHC.Type -> GHC.Ghc [GHC.TyCon]
lacking type_ = do
    having <- instancesOf ''Serialise
    let go found = \case
            [] -> found
            constructor : rest
                | Set.member name having || Map.member name found || not (isInput name) -> go found rest
                | otherwise -> go (Map.insert name constructor found) (concatMap Types.constructorsIn (concatMap (map GHC.scaledThing . GHC.dataConOrigArgTys) (GHC.tyConDataCons constructor)) <> rest)
              where
                name = GHC.getName constructor
    pure (Map.elems (go Map.empty (Types.constructorsIn type_)))
  where
    isInput = maybe False GHC.isInteractiveModule . GHC.nameModule_maybe

-- | Runs the action with instances derived for the types, which are compiled together, as they may hold each other. If they can't be, it runs without.
derived :: [GHC.TyCon] -> GHC.Ghc a -> GHC.Ghc a
derived types action = do
    instances <- either (\(_ :: GHC.SourceError) -> []) id <$> Catch.try (compiled types)
    let names = map GHC.is_dfun_name instances
    changingClasses (`GHC.extendInstEnvList` instances)
    action `Catch.finally` changingClasses (GHC.filterInstEnv ((`notElem` names) . GHC.is_dfun_name))
  where
    changingClasses change = changing \now -> let (ofClasses, families) = GHC.ic_instances now in now{GHC.ic_instances = (change ofClasses, families)}

-- The scope is as it was after, but for the number of its next module, which no two may share.
compiled :: [GHC.TyCon] -> GHC.Ghc [GHC.ClsInst]
compiled types = do
    before <- context
    generic <- instancesOf ''Generic
    earlier <- instanceNames
    flip Catch.finally (changing \after -> before{GHC.ic_mod_index = GHC.ic_mod_index after}) do
        changing \now -> now{GHC.ic_dflags = foldl' GHC.xopt_set (GHC.ic_dflags now){GHC.warningFlags = EnumSet.empty} [Extension.StandaloneDeriving, Extension.DeriveGeneric, Extension.FlexibleContexts, Extension.UndecidableInstances]}
        Imports.addOriginals (map GHC.ATyCon types)
        case GHC.convertToHsDecls GHC.FromSource GHC.noSrcSpan (concatMap (declared generic) types) of
            Left _ -> pure []
            Right parsed -> do
                _ <- GHC.runParsedDecls parsed
                filter (\made -> GHC.is_dfun_name made `Set.notMember` earlier && Bridge.isNamed ''Serialise (GHC.is_cls_nm made)) . classes <$> context
  where
    instanceNames = Set.fromList . map GHC.is_dfun_name . classes <$> context
    declared generic constructor =
        [TH.StandaloneDerivD (Just TH.StockStrategy) [] (TH.ConT ''Generic `TH.AppT` applied) | Set.notMember (GHC.getName constructor) generic]
            <> [TH.InstanceD Nothing [TH.ConT ''Serialise `TH.AppT` variable | (variable, True) <- variables] (TH.ConT ''Serialise `TH.AppT` applied) []]
      where
        applied = foldl' TH.AppT (TH.ConT (qualified (GHC.getName constructor))) (map fst variables)
        variables = [(TH.VarT (TH.mkName ("a" <> show index)), GHC.isLiftedTypeKind (GHC.tyVarKind variable)) | (index, variable) <- zip [1 :: Int ..] (GHC.tyConVisibleTyVars constructor)]
    qualified name = TH.Name (TH.mkOccName (GHC.getOccString name)) (TH.NameQ (TH.mkModName (GHC.moduleNameString (GHC.moduleName (GHC.nameModule name)))))

-- | The types of the input that have an instance of the class.
instancesOf :: TH.Name -> GHC.Ghc (Set.Set GHC.Name)
instancesOf class_ = Set.fromList . Maybe.mapMaybe head_ . filter (Bridge.isNamed class_ . GHC.is_cls_nm) . classes <$> context
  where
    head_ made = case GHC.is_tcs made of
        [_, GHC.RM_KnownTc name] -> Just name
        _ -> Nothing

classes :: GHC.InteractiveContext -> [GHC.ClsInst]
classes = GHC.instEnvElts . fst . GHC.ic_instances

context :: GHC.Ghc GHC.InteractiveContext
context = GHC.hsc_IC <$> GHC.getSession

changing :: (GHC.InteractiveContext -> GHC.InteractiveContext) -> GHC.Ghc ()
changing change = GHC.modifySession \env -> env{GHC.hsc_IC = change (GHC.hsc_IC env)}
