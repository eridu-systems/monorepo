-- | The quasiquoters @[text|…|]@, @[sh|…|]@, @[sh'|…|]@, @[hs|…|]@, @[hsType|…|]@ and @[raw|…|]@, expanded in the syntax tree. That happens before anything else looks at it, so that each @#{expression}@ is a real sub-expression, parsed as the rest of the code is.
--
-- A quoter that isn't one of these is left for GHC. The names the expansion uses are original names, so nothing need be imported and nothing can shadow them.
module Replumb.Internal.Quotation (expandQuotations) where

import Control.Monad.Trans.State.Strict qualified as State
import Data.Data qualified as Data
import Data.Functor ((<&>))
import Data.Sequence qualified as Sequence
import Data.String (fromString)
import Data.Text qualified as Text
import GHC qualified
import GHC.Data.FastString qualified as GHC (unpackFS)
import GHC.Data.Strict qualified as Strict
import GHC.Data.StringBuffer qualified as GHC (stringToStringBuffer)
import GHC.Parser qualified as Parser (parseModule, parseStmt)
import GHC.Parser.Errors.Types qualified as GHC (PsMessage)
import GHC.Parser.Lexer qualified as GHC (ParseResult (PFailed, POk), ParserOpts, getPsMessages, initParserState, unP)
import GHC.Types.Error qualified as GHC (Messages, emptyMessages, isEmptyMessages, unionMessages)
import GHC.Types.Name.Occurrence qualified as GHC (occNameString)
import GHC.Types.Name.Reader qualified as GHC (rdrNameOcc)
import GHC.Types.SrcLoc qualified as GHC (mkRealSrcLoc, mkRealSrcSpan, realSrcSpanStart)
import GHC.Utils.Outputable qualified as GHC (text)
import Language.Haskell.TH.Syntax qualified as TH
import Replumb.Code qualified as Code
import Replumb.Command (Shell (..), attach, quote)
import Replumb.Haskell (TypeExpression (..), fromCode)
import Replumb.Internal.Command.Script (placeInterpolations)
import Replumb.Internal.Diagnostic (syntaxError)
import Replumb.Internal.Interpolation (Piece (..), dedent, dedentLines, parseInterpolation, unescapeClosing)
import Replumb.Internal.Quoter (Quoter (..), quoterName, quoterNamed)
import Replumb.Internal.REPL.Bridge (original)
import Replumb.Text (ToText (..))

type Expansion = State.State (GHC.Messages GHC.PsMessage)

-- | The tree with its quotations expanded, and what was wrong with the ones that were.
expandQuotations :: (Data.Data node) => GHC.ParserOpts -> node -> (node, GHC.Messages GHC.PsMessage)
expandQuotations options node = State.runState (expandEverywhere options node) GHC.emptyMessages

expandEverywhere :: forall node. (Data.Data node) => GHC.ParserOpts -> node -> Expansion node
expandEverywhere options node = do
    expandedChildren <- Data.gmapM (expandEverywhere options) node
    case Data.eqT @node @(GHC.LHsExpr GHC.GhcPs) of
        Just Data.Refl -> expandExpression options expandedChildren
        Nothing -> pure expandedChildren

expandExpression :: GHC.ParserOpts -> GHC.LHsExpr GHC.GhcPs -> Expansion (GHC.LHsExpr GHC.GhcPs)
expandExpression options expression@(GHC.L location (GHC.HsUntypedSplice _ (GHC.HsQuasiQuote _ quoter (GHC.L bodyAnnotation body))))
    | Just known <- quoterNamed (Text.pack (GHC.occNameString (GHC.rdrNameOcc quoter))) = do
        let span_ = GHC.locA bodyAnnotation
            start = case span_ of
                GHC.RealSrcSpan real _ -> GHC.realSrcSpanStart real
                GHC.UnhelpfulSpan _ -> GHC.mkRealSrcLoc "<quotation>" 1 1
        built <- build options known start span_ (GHC.unpackFS body)
        pure case built of
            Just expanded -> GHC.L location (GHC.unLoc expanded)
            Nothing -> expression
expandExpression _ expression = pure expression

build :: GHC.ParserOpts -> Quoter -> GHC.RealSrcLoc -> GHC.SrcSpan -> String -> Expansion (Maybe (GHC.LHsExpr GHC.GhcPs))
build options quoter start bodySpan body = case quoter of
    QuoteText -> withPieces dedentLines \locationAt pieces -> fmap (apply 'fromString . pure . apply 'Text.unpack . pure . concatenated) . sequenceA <$> traverse (piece locationAt) pieces
    QuoteHs -> withPieces dedent code
    QuoteRaw -> pure (Just (apply 'fromString [GHC.nlHsLit (GHC.mkHsString (snd <$> unescapeClosing (zip [0 ..] body)))]))
    QuoteHsType -> pure (Just (apply 'TypeExpression [apply 'Text.pack [GHC.nlHsLit (GHC.mkHsString body)]]))
    QuoteSh -> withPieces dedent script
    QuoteShAttached -> fmap (apply 'attach . pure) <$> withPieces dedent script
  where
    sourceLocations = locations start body
    failed locationAt (offset, why) = do
        let at = locationAt offset
            here = GHC.RealSrcSpan (GHC.mkRealSrcSpan at (GHC.mkRealSrcLoc (GHC.srcLocFile at) (GHC.srcLocLine at) (GHC.srcLocCol at + 1))) Strict.Nothing
        State.modify' (`GHC.unionMessages` syntaxError here [] (GHC.text ("[" <> Text.unpack (quoterName quoter) <> "| |]: " <> why)))
        pure Nothing
    withPieces blockOf expand =
        let (offsets, dedented) = unzip (unescapeClosing (blockOf body))
            offsetTable = Sequence.fromList offsets
            locationAt = Sequence.index sourceLocations . Sequence.index offsetTable
         in case parseInterpolation dedented of
                Left why -> failed locationAt why
                Right pieces -> expand locationAt pieces
    script locationAt pieces = case placeInterpolations pieces of
        Left why -> failed locationAt why
        Right placed -> fmap (apply 'shell . pure . concatenated) . sequenceA <$> traverse (word locationAt) placed
    word locationAt = \case
        Interpolated offset source -> fmap (apply 'quote . pure . apply 'toText . pure) <$> interpolated options (locationAt offset) bodySpan source
        literal -> piece locationAt literal
    code locationAt pieces = do
        let (snippet, holes) = withVariables pieces
            errors = snippetErrors options start snippet
        if GHC.isEmptyMessages errors
            then do
                bindings <- traverse (\(variable, offset, source) -> fmap (apply 'Code.binding . (GHC.nlHsLit (GHC.mkHsString variable) :) . pure) <$> interpolated options (locationAt offset) bodySpan source) holes
                pure (sequenceA bindings <&> \bound -> apply 'fromCode [apply 'Code.Code [apply 'Text.pack [GHC.nlHsLit (GHC.mkHsString snippet)], GHC.nlList bound]])
            else Nothing <$ State.modify' (`GHC.unionMessages` errors)
    piece locationAt = \case
        Literal chunk -> pure (Just (apply 'Text.pack [GHC.nlHsLit (GHC.mkHsString chunk)]))
        Interpolated offset source -> fmap (apply 'toText . pure) <$> interpolated options (locationAt offset) bodySpan source

withVariables :: [Piece] -> (String, [(String, Int, String)])
withVariables = go 0
  where
    go :: Int -> [Piece] -> (String, [(String, Int, String)])
    go _ [] = ("", [])
    go number (Literal chunk : rest) = let (text, holes) = go number rest in (chunk <> text, holes)
    go number (Interpolated offset source : rest) =
        let variable = Code.variableName number
            (text, holes) = go (number + 1) rest
         in (variable <> text, (variable, offset, source) : holes)

snippetErrors :: GHC.ParserOpts -> GHC.RealSrcLoc -> String -> GHC.Messages GHC.PsMessage
snippetErrors options start snippet = snd (GHC.getPsMessages state)
  where
    wrapped = "module Snippet where\nsnippet = do\n" <> unlines (("    " <>) <$> lines snippet)
    location = GHC.mkRealSrcLoc (GHC.srcLocFile start) (GHC.srcLocLine start - 2) 1
    state = case GHC.unP Parser.parseModule (GHC.initParserState options (GHC.stringToStringBuffer wrapped) location) of
        GHC.POk parsed _ -> parsed
        GHC.PFailed failed -> failed

concatenated :: [GHC.LHsExpr GHC.GhcPs] -> GHC.LHsExpr GHC.GhcPs
concatenated pieces = apply 'Text.concat [GHC.nlList pieces]

apply :: TH.Name -> [GHC.LHsExpr GHC.GhcPs] -> GHC.LHsExpr GHC.GhcPs
apply = GHC.nlHsApps . original

locations :: GHC.RealSrcLoc -> String -> Sequence.Seq GHC.RealSrcLoc
locations start = Sequence.fromList . scanl advance start
  where
    advance location character
        | character == '\n' = GHC.mkRealSrcLoc (GHC.srcLocFile location) (GHC.srcLocLine location + 1) 1
        | otherwise = GHC.mkRealSrcLoc (GHC.srcLocFile location) (GHC.srcLocLine location) (GHC.srcLocCol location + 1)

interpolated :: GHC.ParserOpts -> GHC.RealSrcLoc -> GHC.SrcSpan -> String -> Expansion (Maybe (GHC.LHsExpr GHC.GhcPs))
interpolated options location bodySpan source = case GHC.unP Parser.parseStmt (GHC.initParserState options (GHC.stringToStringBuffer source) location) of
    GHC.POk state parsed -> do
        record state
        case parsed of
            Just (GHC.L _ (GHC.BodyStmt _ expression _ _)) -> Just <$> expandEverywhere options expression
            _ -> Nothing <$ State.modify' (`GHC.unionMessages` syntaxError bodySpan [] (GHC.text ("a #{" <> source <> "} is not an expression")))
    GHC.PFailed state -> Nothing <$ record state
  where
    record state = State.modify' (`GHC.unionMessages` snd (GHC.getPsMessages state))
