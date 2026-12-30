-- | Errors of the syntax passes, reported as GHC reports those of its parser.
module Replumb.Internal.Diagnostic (syntaxError) where

import GHC.Parser.Errors.Ppr ()
import GHC.Parser.Errors.Types qualified as GHC (PsMessage (PsUnknownMessage))
import GHC.Types.Error qualified as GHC (DiagnosticMessage (..), DiagnosticReason (ErrorWithoutFlag), GhcHint, Messages, NoDiagnosticOpts (NoDiagnosticOpts), UnknownDiagnostic (UnknownDiagnostic), mkDecorated, singleMessage)
import GHC.Types.SrcLoc qualified as GHC (SrcSpan)
import GHC.Utils.Error qualified as GHC (mkErrorMsgEnvelope)
import GHC.Utils.Outputable qualified as GHC (SDoc, neverQualify)

-- | A parse error at the location, with the hints and the message.
syntaxError :: GHC.SrcSpan -> [GHC.GhcHint] -> GHC.SDoc -> GHC.Messages GHC.PsMessage
syntaxError location hints message =
    GHC.singleMessage . GHC.mkErrorMsgEnvelope location GHC.neverQualify . GHC.PsUnknownMessage . GHC.UnknownDiagnostic (const GHC.NoDiagnosticOpts) $
        GHC.DiagnosticMessage{GHC.diagMessage = GHC.mkDecorated [message], GHC.diagReason = GHC.ErrorWithoutFlag, GHC.diagHints = hints}
