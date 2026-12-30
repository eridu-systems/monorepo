-- | GHC's diagnostics for a reader who pays by the token: where (the span) and what GHC found wrong, in a line where it can (see "Replumb.Internal.Diagnostic.Shorten"). No error codes, and none of what GHC adds around the message.
--
-- > 1:9-18  expected t0 a0, got Int
module Replumb.Internal.Diagnostic.Compact (compact, missingNames) where

import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import GHC.Data.FastString qualified as GHC (unpackFS)
import GHC.Driver.Errors.Ppr ()
import GHC.Driver.Errors.Types qualified as GHC (GhcMessage)
import GHC.Types.Error qualified as GHC (Diagnostic (..), Messages, MsgEnvelope (..), defaultDiagnosticOpts, getMessages, unDecorated)
import GHC.Types.SrcLoc qualified as GHC (RealSrcSpan, SrcSpan (..), realSrcSpanEnd, realSrcSpanStart, srcLocCol, srcLocLine, srcSpanFile)
import GHC.Utils.Error qualified as GHC (sortMsgBag)
import GHC.Utils.Outputable qualified as GHC (SDoc, defaultSDocContext, mkErrStyle, ppr, renderWithContext, withPprStyle)
import Replumb.Internal.Diagnostic.Shorten qualified as Shorten

-- | The diagnostics, sorted by place, one line for each where it can be, and what to do about a String where a Text is wanted, or the other way round, once at the end. The function says what to write for a name that isn't in scope.
compact :: (Shorten.Missing -> Maybe Text.Text) -> GHC.Messages GHC.GhcMessage -> Text.Text
compact remedy messages = Text.intercalate "\n" (concatMap line findings <> ["String vs Text: Text.pack / Text.unpack here" | any (Shorten.isStringVersusText . snd) findings])
  where
    findings = findingsIn messages
    line (place, finding) = case Shorten.said remedy finding of
        first : rest -> place <> "  " <> first : fmap ("  " <>) rest
        [] -> [place]

-- | The names that the diagnostics say aren't in scope.
missingNames :: GHC.Messages GHC.GhcMessage -> [Shorten.Missing]
missingNames = Maybe.mapMaybe (Shorten.missingName . snd) . findingsIn

findingsIn :: GHC.Messages GHC.GhcMessage -> [(Text.Text, Shorten.Finding)]
findingsIn messages = Shorten.combine (found <$> foldr (:) [] (GHC.sortMsgBag Nothing (GHC.getMessages messages)))

found :: GHC.MsgEnvelope GHC.GhcMessage -> (Text.Text, Shorten.Finding)
found envelope = (place, Shorten.shorten (pretty envelope <$> paragraphs))
  where
    diagnostic = GHC.errMsgDiagnostic envelope
    paragraphs = GHC.unDecorated (GHC.diagnosticMessage (GHC.defaultDiagnosticOpts @GHC.GhcMessage) diagnostic) <> fmap GHC.ppr (GHC.diagnosticHints diagnostic)
    place = case GHC.errMsgSpan envelope of
        GHC.RealSrcSpan located _ -> placeOf located
        _ -> ""
    placeOf located = file <> Text.pack (show startLine <> ":" <> show startColumn) <> end
      where
        file = if sourceName located == "<interactive>" then "" else Text.pack (sourceName located) <> ":"
        (startLine, startColumn, endLine, endColumn) = bounds located
        end
            | endLine == startLine = if endColumn - 1 > startColumn then "-" <> Text.pack (show (endColumn - 1)) else ""
            | otherwise = "-" <> Text.pack (show endLine <> ":" <> show (endColumn - 1))

bounds :: GHC.RealSrcSpan -> (Int, Int, Int, Int)
bounds located = (GHC.srcLocLine start, GHC.srcLocCol start, GHC.srcLocLine end, GHC.srcLocCol end)
  where
    start = GHC.realSrcSpanStart located
    end = GHC.realSrcSpanEnd located

sourceName :: GHC.RealSrcSpan -> FilePath
sourceName = GHC.unpackFS . GHC.srcSpanFile

pretty :: GHC.MsgEnvelope e -> GHC.SDoc -> Text.Text
pretty envelope = Text.pack . GHC.renderWithContext GHC.defaultSDocContext . GHC.withPprStyle (GHC.mkErrStyle (GHC.errMsgContext envelope))
