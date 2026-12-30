-- | Where a name that isn't in scope is to be had: as a record's field, under another qualifier in the scope, or in a module to import.
module Replumb.Internal.REPL.Remedy (remedies) where

import Control.Monad.IO.Class qualified as MonadIO
import Data.Char qualified as Char
import Data.Functor ((<&>))
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import GHC qualified
import GHC.Core.DataCon qualified as GHC (dataConFieldType)
import GHC.Core.Type qualified as GHC (splitTyConApp_maybe)
import GHC.Data.FastString qualified as GHC (unpackFS)
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import GHC.Runtime.Context qualified as GHC (icReaderEnv)
import GHC.Types.FieldLabel qualified as GHC (flLabel)
import GHC.Types.Name.Occurrence qualified as GHC (isDataConNameSpace, isFieldNameSpace, isTcClsNameSpace, isVarNameSpace, occNameSpace, occNameString)
import GHC.Types.Name.Reader qualified as GHC (GlobalRdrElt, globalRdrEnvElts, greName, greOccName, greRdrNames)
import GHC.Utils.Outputable qualified as GHC (ppr, showPprUnsafe)
import Language.Haskell.Syntax.Basic qualified as GHC (FieldLabelString (..))
import Replumb.Haskell (Namespace (..))
import Replumb.Internal.Diagnostic.Shorten (Missing (..), Sort (..))
import Replumb.Internal.REPL.Unimported qualified as Unimported
import Replumb.Internal.Search.Index qualified as Index

-- | What to write for each of the names, for those that something of exactly that name can be had for: from the scope, and from the index of what the visible modules export if it has been made, which takes too long to make here.
remedies :: Unimported.Exports -> [Missing] -> GHC.Ghc (Map.Map Missing Text)
remedies exports missing = do
    index <- MonadIO.liftIO (Unimported.primedExports exports)
    inScope <- GHC.globalRdrEnvElts . GHC.icReaderEnv . GHC.hsc_IC <$> GHC.getSession
    fields <- sequence [fmap (name,) <$> fieldsInstead inScope name | name <- missing, name.sort == AField]
    pure (Map.fromList ([(name, found) | name <- missing, name.sort `notElem` [AModule, AField], Just found <- [remedy index inScope name]] <> Maybe.catMaybes fields))

-- | What a record has in place of the field: the field of one of its own records, or all it has.
fieldsInstead :: [GHC.GlobalRdrElt] -> Missing -> GHC.Ghc (Maybe Text)
fieldsInstead inScope Missing{name} =
    traverse GHC.lookupName (Maybe.listToMaybe [GHC.greName element | element <- inScope, GHC.isTcClsNameSpace (GHC.occNameSpace (GHC.greOccName element)), Text.takeWhile (/= ' ') (Text.dropEnd 1 record) `elem` written element]) <&> \case
        Just (Just (GHC.ATyCon type_)) -> instead (fieldsOf type_)
        _ -> Nothing
  where
    (record, field) = Text.breakOnEnd "." name
    instead fields
        | field `elem` map fst fields = Just "it isn't in scope: import the type with (..)"
        | inner : _ <- [outer | (outer, type_) <- fields, Just (constructor, _) <- [GHC.splitTyConApp_maybe type_], field `elem` map fst (fieldsOf constructor)] = Just ("did you mean " <> inner <> "." <> field <> "?")
        | null fields = Nothing
        | otherwise = Just ("it has " <> Text.intercalate ", " (map fst fields))
    fieldsOf type_ = List.nubBy (\one other -> fst one == fst other) [(Text.pack (GHC.unpackFS (GHC.field_label (GHC.flLabel label))), GHC.dataConFieldType constructor (GHC.flLabel label)) | constructor <- GHC.tyConDataCons type_, label <- GHC.dataConFieldLabels constructor]

written :: GHC.GlobalRdrElt -> [Text]
written = map (Text.pack . GHC.showPprUnsafe . GHC.ppr) . GHC.greRdrNames

remedy :: Maybe Index.Index -> [GHC.GlobalRdrElt] -> Missing -> Maybe Text
remedy index inScope Missing{sort, name} = Maybe.listToMaybe (field <> map imported (filter meant exporters) <> spelled <> map imported exporters)
  where
    -- NoFieldSelectors has fields in scope that aren't functions.
    field = ["a field: write record." <> base | sort == AValue, any (\element -> GHC.isFieldNameSpace (GHC.occNameSpace (GHC.greOccName element)) && name `elem` written element) inScope]
    (qualifier, base) = splitQualified name
    exporters = maybe [] (\made -> Index.exporters made (if sort == AType then Types else Values) base) index
    meant module_ = not (Text.null qualifier) && ("." <> qualifier <> ".") `Text.isInfixOf` ("." <> module_ <> ".")
    imported module_
        | not (Text.null qualifier) = "import " <> module_ <> (if module_ == qualifier then " qualified" else " qualified as " <> qualifier)
        | sort == AConstructor = "import " <> module_
        | otherwise = "import " <> module_ <> " (" <> (if isOperator base then "(" <> base <> ")" else base) <> ")"
    spelled = ["did you mean " <> Text.intercalate ", " names <> "?" | names@(_ : _) <- [spellings]]
    spellings = List.nub [spelling | element <- inScope, Text.pack (GHC.occNameString (GHC.greOccName element)) == base, ofSort element, spelling <- take 1 (List.sortOn Text.length (written element)), spelling /= name, not ("Prelude." `Text.isPrefixOf` spelling)]
    -- A capital name that a query looks up is a constructor to GHC, and may be a type.
    ofSort element = case sort of
        AType -> GHC.isTcClsNameSpace space
        AConstructor -> GHC.isDataConNameSpace space || GHC.isTcClsNameSpace space
        AValue -> GHC.isVarNameSpace space
        AModule -> False
        AField -> False
      where
        space = GHC.occNameSpace (GHC.greOccName element)

splitQualified :: Text -> (Text, Text)
splitQualified name = go [] (Text.dropAround (`elem` ("()" :: String)) name)
  where
    go qualifiers text = case Text.breakOn "." text of
        (component, rest)
            | Just (initial, _) <- Text.uncons component, Char.isUpper initial, Text.length rest > 1 -> go (component : qualifiers) (Text.drop 1 rest)
        _ -> (Text.intercalate "." (reverse qualifiers), text)

isOperator :: Text -> Bool
isOperator = maybe False (\(initial, _) -> not (Char.isAlpha initial || initial == '_')) . Text.uncons
