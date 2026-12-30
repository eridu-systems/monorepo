-- | What a module's interface gives the search: the names it exports with their types and the first line of their documentation, the synonyms it defines and the instances it has.
module Replumb.Internal.Search.Interface (
    Declared (..),
    Contribution (..),
    contribution,
    evaluated,
    exportsOnly,
    builtinSynonyms,
    binderNames,
) where

import Control.Exception qualified as Exception
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC qualified
import GHC.Core.TyCon qualified as GHC (TyConBndrVis (..))
import GHC.Data.FastString qualified as GHC (unpackFS)
import GHC.Iface.Syntax qualified as GHC (IfaceClassBody (..), IfaceClassOp (..), IfaceClsInst (..), IfaceConDecl (..), IfaceConDecls (..), IfaceDecl (..))
import GHC.Iface.Type qualified as GHC (IfaceAppArgs (..), IfaceBndr (..), IfaceTyCon (..), IfaceType (..), ifLclNameFS)
import GHC.Types.Avail qualified as GHC (availNames)
import GHC.Types.Name qualified as GHC (getOccString, nameModule_maybe)
import GHC.Types.Var qualified as GHC (FunTyFlag (..), VarBndr (..), isVisibleForAllTyFlag)
import Replumb.Internal.Search.Index (Description (..))
import Replumb.Internal.Search.Type (Signature (..), Synonym (..), Type (..))
import Replumb.Internal.Search.Type qualified as Type

-- | A name with what it is.
data Declared = Declared
    { name :: GHC.Name
    , description :: Description
    }

-- | What an interface gives: the names it exports, the declarations of those that are wanted, its synonyms by name and defining module, and for each of its instances of a class with one parameter the class and the head of the type (@Nothing@ for any).
data Contribution = Contribution
    { exported :: [GHC.Name]
    , declared :: [Declared]
    , synonyms :: [((Text, Text), Synonym)]
    , instances :: [(Text, Maybe Text)]
    }

-- | The contribution of an interface, which declares the names it exports, or the given names that it defines instead. Everything it gives is evaluated, so that the interface is not kept by it.
contribution :: Maybe (Set.Set GHC.Name) -> GHC.ModIface -> Contribution
contribution needed iface =
    Contribution
        { exported
        , declared = concatMap declarations decls
        , synonyms = Maybe.mapMaybe synonym decls
        , instances = Maybe.mapMaybe instanceOf (GHC.mi_insts iface)
        }
  where
    exported = concatMap GHC.availNames (GHC.mi_exports iface)
    wanted = (`Set.member` Maybe.fromMaybe (Set.fromList exported) needed)
    decls = map snd (GHC.mi_decls iface)
    declare name description = [Declared{name, description} | wanted name]
    declarations = \case
        GHC.IfaceId{ifName, ifType} -> declare ifName (Value (signature ifType))
        GHC.IfaceData{ifName, ifBinders, ifCons, ifCtxt} ->
            let result = Type.apply (constructor ifName) (map Variable (binderNames ifBinders))
                (keyword, constructors) = case ifCons of
                    GHC.IfAbstractTyCon -> ("data", [])
                    GHC.IfDataTyCon _ cons -> ("data", cons)
                    GHC.IfNewTyCon con -> ("newtype", [con])
             in declare ifName (Declaration (header keyword ifName ifBinders))
                    <> concat [declare (GHC.ifConName con) (Value (constructorSignature ifCtxt result con)) | con <- constructors, null (GHC.ifConEqSpec con)]
        GHC.IfaceSynonym{ifName, ifBinders, ifSynRhs} -> declare ifName (Declaration (header "type" ifName ifBinders <> " = " <> Type.render (convert ifSynRhs)))
        GHC.IfaceFamily{ifName, ifBinders} -> declare ifName (Declaration (header "type family" ifName ifBinders))
        GHC.IfaceClass{ifName, ifBinders, ifBody} ->
            let self = Type.apply (constructor ifName) (map Variable (binderNames ifBinders))
                methods = case ifBody of
                    GHC.IfConcreteClass{ifSigs} -> ifSigs
                    GHC.IfAbstractClass -> []
             in declare ifName (Declaration (header "class" ifName ifBinders))
                    <> concat [declare method (Value (let Signature{context, body} = signature ty in Signature{context = self : context, body})) | GHC.IfaceClassOp method ty _ <- methods]
        _ -> []
    constructorSignature context result con = Signature{context = concatMap (Type.constraints . convert) context, body = foldr (Type.arrow . convert . snd) result (GHC.ifConArgTys con)}
    synonym = \case
        GHC.IfaceSynonym{ifName, ifBinders, ifSynRhs} -> Just ((occurrence ifName, home ifName), Synonym{parameters = binderNames ifBinders, right = convert ifSynRhs})
        _ -> Nothing
    instanceOf GHC.IfaceClsInst{ifInstCls, ifInstTys} = case ifInstTys of
        [Just tyCon] -> Just (occurrence ifInstCls, Just (occurrence (GHC.ifaceTyConName tyCon)))
        [Nothing] -> Just (occurrence ifInstCls, Nothing)
        _ -> Nothing

header :: Text -> GHC.Name -> [GHC.VarBndr GHC.IfaceBndr GHC.TyConBndrVis] -> Text
header keyword name binders = Text.unwords (keyword : occurrence name : binderNames binders)

-- | The names of the type variables that a declaration takes as arguments.
binderNames :: [GHC.VarBndr GHC.IfaceBndr GHC.TyConBndrVis] -> [Text]
binderNames binders = [Text.pack (GHC.unpackFS (GHC.ifLclNameFS variable)) | GHC.Bndr (GHC.IfaceTvBndr (variable, _)) visibility <- binders, visible visibility]
  where
    visible = \case
        GHC.AnonTCB -> True
        GHC.NamedTCB flag -> GHC.isVisibleForAllTyFlag flag

occurrence :: GHC.Name -> Text
occurrence = Type.normalise . Text.pack . GHC.getOccString

home :: GHC.Name -> Text
home = maybe "" (Text.pack . GHC.moduleNameString . GHC.moduleName) . GHC.nameModule_maybe

constructor :: GHC.Name -> Type
constructor name = Constructor (occurrence name) (home name)

signature :: GHC.IfaceType -> Signature
signature = go []
  where
    go context = \case
        GHC.IfaceForAllTy _ inner -> go context inner
        GHC.IfaceFunTy GHC.FTF_C_T _ constraint inner -> go (context <> Type.constraints (convert constraint)) inner
        other -> Signature{context, body = convert other}

convert :: GHC.IfaceType -> Type
convert = \case
    GHC.IfaceTyVar variable -> Variable (Text.pack (GHC.unpackFS (GHC.ifLclNameFS variable)))
    GHC.IfaceFreeTyVar _ -> Variable "_"
    GHC.IfaceLitTy _ -> Constructor "literal" ""
    GHC.IfaceAppTy function arguments -> Type.apply (convert function) (visible arguments)
    GHC.IfaceFunTy _ _ argument result -> Type.arrow (convert argument) (convert result)
    GHC.IfaceForAllTy _ inner -> convert inner
    GHC.IfaceTyConApp tyCon arguments -> Type.apply (constructor (GHC.ifaceTyConName tyCon)) (visible arguments)
    GHC.IfaceCastTy inner _ -> convert inner
    GHC.IfaceCoercionTy _ -> Constructor "coercion" ""
    GHC.IfaceTupleTy _ _ arguments -> let shown = visible arguments in Type.apply (Constructor (if null shown then "()" else Type.tupleName (length shown)) "") shown
  where
    visible = \case
        GHC.IA_Nil -> []
        GHC.IA_Arg argument flag rest -> [convert argument | GHC.isVisibleForAllTyFlag flag] <> visible rest

-- | The contribution with everything it holds evaluated, so that it keeps nothing of the interface it was made from.
evaluated :: Contribution -> IO Contribution
evaluated made = do
    mapM_ (\declared -> Exception.evaluate (weigh declared.description)) made.declared
    mapM_ (Exception.evaluate . Text.length . Type.render . (.right) . snd) made.synonyms
    mapM_ (Exception.evaluate . Text.length . fst) made.instances
    pure made
  where
    weigh = \case
        Value sig -> Text.length (Type.renderSignature sig)
        Declaration line -> Text.length line

-- | The synonyms that no interface declares, as GHC builds them in: @String@.
builtinSynonyms :: [((Text, Text), Synonym)]
builtinSynonyms = [(("String", "GHC.Internal.Base"), Synonym{parameters = [], right = Application (Constructor "[]" "") (Constructor "Char" "")})]

-- | What an interface says of its exports when its declarations can't be read, which GHC refuses of an interface that it has already loaded.
exportsOnly :: GHC.ModIface -> Contribution
exportsOnly iface = Contribution{exported = concatMap GHC.availNames (GHC.mi_exports iface), declared = [], synonyms = [], instances = []}
