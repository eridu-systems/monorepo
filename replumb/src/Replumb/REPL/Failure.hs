{-# LANGUAGE Trustworthy #-}

-- | Why a REPL refuses or fails what it is asked, and how that reads.
module Replumb.REPL.Failure (
    REPLFailure (..),
    ItemFailure (..),
    failure,
    render,
    notInScope,
    explaining,
    attempt,
) where

import Control.Exception qualified as Exception
import Control.Monad.Catch qualified as Catch
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import GHC qualified
import GHC.Driver.Errors.Types qualified as GHC (GhcMessage)
import GHC.Types.Error qualified as GHC (Messages)
import GHC.Types.SourceError qualified as GHC (srcErrorMessages)
import GHC.Utils.Outputable qualified as GHC (showPprUnsafe)
import Replumb.Exception qualified as Exception
import Replumb.Haskell (Name (..))
import Replumb.Internal.Diagnostic.Compact qualified as Compact
import Replumb.Internal.Diagnostic.Shorten (Missing (..), Sort (AField))
import Replumb.Message qualified as Message

-- | What goes wrong in a REPL.
data REPLFailure
    = -- | GHC refused the code, and what to write for the names that aren't in scope.
      GhcRejected (Map.Map Missing Text.Text) (GHC.Messages GHC.GhcMessage)
    | -- | The code, or GHC, threw.
      ExceptionRaised Exception.SomeException
    | NoDocumentation GHC.GetDocsFailure
    | -- | The name is no module, value or type of the session to take out of its scope.
      NothingToUnscope Name
    | -- | Building a generation failed, with the compiler's output.
      BuildFailed Text.Text
    | -- | The item of the input, from 1, that failed, the line it starts at, its source and why; those before it ran.
      ItemFailed Int Int Text.Text REPLFailure
    | -- | Code interpolates a value of a type, and a module of it, that the REPL doesn't have.
      TypeUnavailable Text.Text Text.Text
    | -- | A source isn't of the shape that was asked of it, and why.
      SourceRejected Text.Text
    | -- | Its caller interrupted it.
      Interrupted
    | -- | A generation was loaded while a statement ran, so what it would bind is dropped.
      ScopeReplaced
    | -- | A name that several things have, qualified.
      AmbiguousName Text.Text [Text.Text]
    | -- | A name that is a value or a type, where a module was asked for, and what it is.
      NotAModule Text.Text [Text.Text]
    | -- | A name that nothing is known of.
      NothingKnown Text.Text
    | -- | A module that doesn't export the name it qualifies.
      NotExported Text.Text Text.Text
    | -- | A name qualified with what is no module of the session.
      NoSuchModule Text.Text Text.Text

instance Show REPLFailure where
    show = Text.unpack . render

instance Exception.Exception REPLFailure where
    displayException = show

-- | GHC's own words where it has them.
render :: REPLFailure -> Text.Text
render = \case
    GhcRejected remedies messages -> Compact.compact (`Map.lookup` remedies) messages
    ExceptionRaised exception -> Exception.describe exception
    NoDocumentation reason -> Text.pack (GHC.showPprUnsafe reason)
    NothingToUnscope Name{text} -> Message.nothingToUnscope text
    BuildFailed output -> output
    SourceRejected why -> why
    Interrupted -> Message.interrupted
    ScopeReplaced -> Message.scopeReplaced
    AmbiguousName name candidates -> Message.ambiguousName name candidates
    NotAModule name kinds -> Message.notAModule name kinds
    NothingKnown name -> Message.nothingKnown name
    NotExported module_ name -> Message.notExported module_ name
    NoSuchModule module_ name -> Message.noSuchModule module_ name
    TypeUnavailable typeName module_ -> Message.typeUnavailable typeName module_
    ItemFailed item line source inner ->
        Message.itemFailed (Text.pack (show item)) (Text.pack (show line)) source (render inner)

-- | The names, as the code writes them, that GHC refused the code for as they aren't in scope.
notInScope :: REPLFailure -> [Text.Text]
notInScope = \case
    GhcRejected _ messages -> [missing.name | missing <- Compact.missingNames messages, missing.sort /= AField]
    ItemFailed _ _ _ inner -> notInScope inner
    ExceptionRaised raised | Just inner <- Exception.fromException raised -> notInScope inner
    _ -> []

-- | Has the failure say of a name that isn't in scope what the function knows of it, in place of what to write for it.
explaining :: (Text.Text -> Maybe Text.Text) -> REPLFailure -> REPLFailure
explaining known = \case
    GhcRejected remedies messages -> GhcRejected (Map.fromList [(missing, why) | missing <- Compact.missingNames messages, Just why <- [known missing.name]] <> remedies) messages
    ItemFailed item line source inner -> ItemFailed item line source (explaining known inner)
    ExceptionRaised raised | Just inner <- Exception.fromException raised -> explaining known inner
    other -> other

-- | The failure that an exception is.
failure :: Exception.SomeException -> REPLFailure
failure exception
    | Just (ItemFailure item line source inner) <- Exception.fromException exception = ItemFailed item line source (failure inner)
    | Just thrown <- Exception.fromException exception = thrown
    | Just sourceError <- Exception.fromException exception = GhcRejected Map.empty (GHC.srcErrorMessages sourceError)
    | otherwise = ExceptionRaised exception

-- | GHC throws some failures and returns others; this returns both.
attempt :: GHC.Ghc (Either REPLFailure a) -> GHC.Ghc (Either REPLFailure a)
attempt step = either (Left . failure) id <$> Catch.try step

-- | Thrown when an item of a block of input fails, with the item's number, the line it starts at, its source, and what it threw: 'failure' reads it as 'ItemFailed'.
data ItemFailure = ItemFailure Int Int Text.Text Exception.SomeException
    deriving (Show)

instance Exception.Exception ItemFailure
