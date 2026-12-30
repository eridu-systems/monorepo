{-# LANGUAGE Trustworthy #-}

-- | Turning language extensions on and off for the statements and declarations that follow, through the flags GHC reads (@-XLambdaCase@, @-XNoLambdaCase@), so that what an extension implies comes with it.
module Replumb.Internal.REPL.Extensions (
    enable,
    disable,
    Direction (..),
    named,
    flagName,
    interactiveFlags,
) where

import Data.List qualified as List
import Data.Text (Text)
import Data.Text qualified as Text
import GHC qualified
import GHC.Driver.DynFlags qualified as GHC (xopt_set, xopt_unset)
import GHC.Driver.Session qualified as GHC (FlagSpec (..), xFlags)
import GHC.LanguageExtensions.Type (Extension)
import Language.Haskell.TH.LanguageExtensions qualified as LangExt

-- | Turns an extension on, with those it implies.
enable :: Extension -> GHC.Ghc ()
enable extension = setFlag ("-X" <> flagName extension)

-- | Turns an extension off.
disable :: Extension -> GHC.Ghc ()
disable extension = setFlag ("-XNo" <> flagName extension)

setFlag :: String -> GHC.Ghc ()
setFlag flag = do
    logger <- GHC.getLogger
    original <- GHC.getInteractiveDynFlags
    (changed, _, _) <- GHC.parseDynamicFlags logger original [GHC.noLoc flag]
    GHC.setInteractiveDynFlags changed

-- | The name that flags have for the extension.
flagName :: Extension -> String
flagName extension = case [GHC.flagSpecName spec | spec <- GHC.xFlags, GHC.flagSpecFlag spec == extension] of
    name : _ -> name
    [] -> show extension

-- | The flags that input is compiled with, before any is changed, from the session's. The prompt generalises a binding without arguments and defaults ambiguous types as GHCi's does: integers, doubles and text. The default for JSON names its class, which takes NamedDefaults.
interactiveFlags :: GHC.DynFlags -> GHC.DynFlags
interactiveFlags = (`GHC.xopt_set` LangExt.NamedDefaults) . (`GHC.xopt_set` LangExt.ExtendedDefaultRules) . (`GHC.xopt_unset` LangExt.MonomorphismRestriction)

-- | Whether a flag turns an extension on or off.
data Direction = Enable | Disable
    deriving (Eq, Show)

-- | The extension that a GHC flag such as @-XLambdaCase@ or @-XNoLambdaCase@ names, and whether the flag turns it on or off.
named :: Text -> Maybe (Direction, Extension)
named flag = do
    name <- Text.unpack <$> Text.stripPrefix "-X" flag
    case List.find ((== name) . GHC.flagSpecName) GHC.xFlags of
        Just spec -> Just (Enable, GHC.flagSpecFlag spec)
        Nothing -> do
            positive <- List.stripPrefix "No" name
            spec <- List.find ((== positive) . GHC.flagSpecName) GHC.xFlags
            Just (Disable, GHC.flagSpecFlag spec)
