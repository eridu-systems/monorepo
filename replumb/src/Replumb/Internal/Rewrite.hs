-- | The syntax pass of replumb's code: quotations expanded ("Replumb.Internal.Quotation"). GHC applies parser plugins to modules only, so the RC file is expanded by 'plugin', and what the REPL parses from input, an item at a time, by 'expanded'.
module Replumb.Internal.Rewrite (
    plugin,
    rescope,
    expanded,
    rewrittenModule,
) where

import Control.Monad.Catch qualified as Catch
import Data.Data qualified as Data
import GHC qualified
import GHC.Data.StringBuffer qualified as GHC (stringToStringBuffer)
import GHC.Driver.Config.Parser qualified as GHC (initParserOpts)
import GHC.Driver.DynFlags qualified as GHC (HasDynFlags (getDynFlags))
import GHC.Driver.Errors.Types qualified as GHC (GhcMessage (GhcPsMessage))
import GHC.Driver.Plugins qualified as GHC (ParsedResult (ParsedResult), Plugin (parsedResultAction, pluginRecompile), PsMessages (PsMessages), defaultPlugin, purePlugin)
import GHC.Parser qualified as Parser (parseModule)
import GHC.Parser.Lexer qualified as GHC (ParseResult (POk), ParserOpts, getPsMessages, initParserState, unP)
import GHC.Types.Error qualified as GHC (isEmptyMessages, unionMessages)
import GHC.Types.Name.Reader qualified as GHC (RdrName (Orig))
import GHC.Types.SourceError qualified as GHC (throwErrors)
import GHC.Types.SrcLoc qualified as GHC (mkRealSrcLoc)
import Replumb.Internal.Quotation (expandQuotations)

-- | The parser plugin that expands the quotations of a module.
plugin :: GHC.Plugin
plugin =
    GHC.defaultPlugin
        { GHC.parsedResultAction = \_ _ (GHC.ParsedResult (GHC.HsParsedModule parsed files) (GHC.PsMessages warnings errors)) -> do
            options <- GHC.initParserOpts <$> GHC.getDynFlags
            let (expandedModule, expansionErrors) = expandQuotations options parsed
            pure (GHC.ParsedResult (GHC.HsParsedModule expandedModule files) (GHC.PsMessages warnings (errors `GHC.unionMessages` expansionErrors)))
        , GHC.pluginRecompile = GHC.purePlugin
        }

-- | The tree with its quotations expanded and 'rescope'd, or GHC's error for one that is wrong.
expanded :: (Data.Data node) => GHC.ParserOpts -> node -> GHC.Ghc node
expanded options node = do
    let (expandedNode, errors) = expandQuotations options node
    if GHC.isEmptyMessages errors then rescope expandedNode else GHC.throwErrors (GHC.GhcPsMessage <$> errors)

-- | The module that the source is the body of, expanded, or nothing if it doesn't parse as one, which is for GHC's own parser to say why.
rewrittenModule :: String -> GHC.Ghc (Maybe (GHC.HsModule GHC.GhcPs))
rewrittenModule source = do
    options <- GHC.initParserOpts <$> GHC.getInteractiveDynFlags
    case GHC.unP Parser.parseModule (GHC.initParserState options (GHC.stringToStringBuffer source) (GHC.mkRealSrcLoc "<interactive>" 1 1)) of
        GHC.POk state parsed
            | GHC.isEmptyMessages (snd (GHC.getPsMessages state)) -> Just . GHC.unLoc <$> expanded options parsed
            | otherwise -> GHC.throwErrors (GHC.GhcPsMessage <$> snd (GHC.getPsMessages state))
        _ -> pure Nothing

-- | The tree with the modules that its original names (those the quotations expand to) point into taken from the session's own scope: a quotation names @capture@ by the unit of the replumb the host runs, which isn't the replumb that the code's imports give if the session sees another unit of it, and then a command's result isn't the type that the code's @.stdout@ is a field of. A module the session doesn't have stays as it was.
rescope :: forall node. (Data.Data node) => node -> GHC.Ghc node
rescope node = everywhereM resolve node
  where
    everywhereM :: forall a. (Data.Data a) => (forall b. (Data.Data b) => b -> GHC.Ghc b) -> a -> GHC.Ghc a
    everywhereM f x = Data.gmapM (everywhereM f) x >>= f
    resolve :: forall b. (Data.Data b) => b -> GHC.Ghc b
    resolve found = case Data.eqT @b @GHC.RdrName of
        Just Data.Refl -> case found of
            GHC.Orig original occurrence -> (\inSession -> GHC.Orig inSession occurrence) <$> Catch.handleAll (const (pure original)) (GHC.lookupModule (GHC.moduleName original) Nothing)
            other -> pure other
        Nothing -> pure found
