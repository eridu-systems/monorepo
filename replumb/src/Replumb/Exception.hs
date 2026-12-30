{-# LANGUAGE Trustworthy #-}

-- | Catching the exceptions of code that may crash, as monitors and RC files do.
module Replumb.Exception (trySynchronous, describe, reportPlainly) where

import Control.Exception qualified as Exception
import Data.Text qualified as Text

-- | Catches synchronous exceptions only, so that cancelling a thread still stops it.
trySynchronous :: IO a -> IO (Either Exception.SomeException a)
trySynchronous action =
    Exception.try action >>= \case
        Left exception
            | Just (_ :: Exception.SomeAsyncException) <- Exception.fromException exception -> Exception.throwIO exception
        result -> pure result

-- | The exception's own words, without the backtrace that displaying a 'Exception.SomeException' adds.
describe :: (Exception.Exception exception) => exception -> Text.Text
describe exception = case Exception.toException exception of
    Exception.SomeException inner -> Text.pack (Exception.displayException inner)

newtype Uncaught = Uncaught Text.Text

instance Show Uncaught where
    show (Uncaught message) = Text.unpack message

instance Exception.Exception Uncaught where
    backtraceDesired _ = False

-- | Throws any synchronous exception of the action as 'Uncaught'.
reportPlainly :: IO a -> IO a
reportPlainly action =
    trySynchronous action >>= either (Exception.throwIO . Uncaught . describe) pure
