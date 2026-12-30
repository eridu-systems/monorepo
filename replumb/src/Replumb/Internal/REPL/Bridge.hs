-- | The REPL refers to these by their original names, so they need no import in its scope and code in it can't shadow them. Values cross between the host and the interpreter with 'Unsafe.unsafeCoerce', which is sound because the interpreter loads the same replumb the host runs.
module Replumb.Internal.REPL.Bridge (
    Runner (..),
    ErasedRunner,
    erase,
    runWith,
    asAction,
    asText,
    shownBy,
    Captured (..),
    captured,
    glimpsed,
    original,
    isNamed,
    it,
    value,
    handOver,
    handedOver,
    handedOverBytes,
    introduced,
    Held (..),
    held,
    reach,
) where

import Codec.Serialise (Serialise)
import Codec.Serialise qualified as Serialise
import Control.Concurrent.Async qualified as Async
import Control.Exception qualified as Exception
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Functor ((<&>))
import Data.IORef qualified as IORef
import Data.Text qualified as Text
import Data.Typeable (Typeable)
import Data.Typeable qualified as Typeable
import Foreign.Ptr qualified as Foreign
import Foreign.StablePtr qualified as Foreign
import GHC.Exts qualified as Exts
import GHC.ThToHs qualified as GHC (thRdrNameGuesses)
import GHC.Types.Name qualified as GHC (Name, nameModule_maybe, nameOccName)
import GHC.Types.Name.Occurrence qualified as GHC (mkVarOcc)
import GHC.Types.Name.Reader qualified as GHC (RdrName (..), mkRdrUnqual)
import Language.Haskell.TH.Syntax qualified as TH
import Replumb.Code qualified as Code
import Replumb.Display (AsShow (..), Display, ToDisplay (..))
import Replumb.Internal.Session qualified as Session
import System.IO.Unsafe qualified as Unsafe
import System.Mem qualified as Mem
import Unsafe.Coerce qualified as Unsafe

-- | How the REPL runs the statements of its host's monad.
newtype Runner host = Runner (forall a. host a -> IO a)

-- | A 'Runner' with its monad forgotten, as the interpreted code holds it: the statement's type says what it runs.
type ErasedRunner = Exts.Any -> IO Exts.Any

-- | Forgets the monad of the runner.
erase :: Runner host -> ErasedRunner
erase (Runner run) action = run (Unsafe.unsafeCoerce action)

-- | Runs the host's action with the runner of the statement that the calling thread is running.
runWith :: forall host a. host a -> IO a
runWith action =
    Session.current >>= \case
        Just Session.Context{runner = Just run} -> Unsafe.unsafeCoerce <$> run (Unsafe.unsafeCoerce action)
        _ -> ioError (userError "a host statement ran outside the statement that has its runner")

-- | Makes the type checker insist that a value of an RC module is an @IO ()@.
asAction :: IO () -> IO ()
asAction = id

-- | Makes the type checker insist that an expression is text.
asText :: Text.Text -> Text.Text
asText = id

-- | How the REPL shows a statement's value whose type has no 'Replumb.Display.ToDisplay' instance: by 'show'.
shownBy :: (Show a) => a -> IO Display
shownBy = toDisplay . AsShow

-- | What serialising a value came to: 'Unserialisable' has no instance for it, or an undefined part or an exception in it, 'TooLarge' is past 16 MiB, or infinite.
data Captured = Captured Code.Binding | Unserialisable | TooLarge

-- | The value as a binding of the variable. A string gives no byte to count before all of it is packed, so what serialising allocates is bounded too, which is counted for a thread of its own.
captured :: (Typeable a, Serialise a) => String -> a -> IO Captured
captured name contents = bounded serialising <&> either (maybe Unserialisable (const TooLarge)) id
  where
    mebibyte :: (Num a) => a
    mebibyte = 1024 * 1024
    serialising = if longString then pure TooLarge else measured
    -- Serialising a string first scans it, which for a cyclic one never ends, allocates nothing and can't be interrupted.
    longString = maybe False (not . null . drop (16 * mebibyte)) (Typeable.cast contents :: Maybe String)
    measured = do
        bytes <- Exception.evaluate (ByteString.Lazy.toStrict (ByteString.Lazy.take (16 * mebibyte + 1) (Serialise.serialise contents)))
        pure if ByteString.length bytes > 16 * mebibyte then TooLarge else Captured (Code.binding (Text.pack name) contents){Code.bytes = bytes}

-- | The first of what 'show' says of a value, if it says anything.
glimpsed :: (Show a) => a -> IO (Maybe Text.Text)
glimpsed contents = either (const Nothing) Just <$> bounded (Exception.evaluate (Text.pack (take 2000 (show contents))))

-- | The result, or that the action threw, or that it allocated more than 1 GiB, in a thread that is counted for itself.
bounded :: IO a -> IO (Either (Maybe Exception.AllocationLimitExceeded) a)
bounded action =
    Async.withAsync (Mem.setAllocationCounter (1024 * 1024 * 1024) >> Mem.enableAllocationLimit >> action) Async.waitCatch >>= \case
        Right result -> pure (Right result)
        Left failure
            | Just exceeded <- Exception.fromException failure -> pure (Left (Just exceeded))
            | Just (Exception.SomeAsyncException _) <- Exception.fromException failure -> Exception.throwIO failure
            | otherwise -> pure (Left Nothing)

-- | The original name of a top-level thing, as a quote like @'runWith@ gives it.
original :: TH.Name -> GHC.RdrName
original name = case GHC.thRdrNameGuesses name of
    [rdrName] -> rdrName
    _ -> error ("not the name of a top-level thing: " <> show name)

-- | Whether the GHC name is the Template Haskell one.
isNamed :: TH.Name -> GHC.Name -> Bool
isNamed thName name = case original thName of
    GHC.Orig module_ occurrence -> GHC.nameModule_maybe name == Just module_ && GHC.nameOccName name == occurrence
    _ -> False

-- | GHCi's @it@.
it :: GHC.RdrName
it = GHC.mkRdrUnqual (GHC.mkVarOcc "it")

-- | What an expression's value is compiled as, before it is named 'it'. Not a Haskell identifier.
value :: GHC.RdrName
value = GHC.mkRdrUnqual (GHC.mkVarOcc "merkavah value")

handOverSlot :: IORef.IORef Exts.Any
handOverSlot = Unsafe.unsafePerformIO (IORef.newIORef (error "nothing was handed over"))
{-# NOINLINE handOverSlot #-}

-- | Puts a host value where 'handedOver' takes it from, for the statement that binds it. The slot is global because the interpreted statement names it as a symbol; it is only used inside a request that holds the process-wide turn of GHC's thread ('Replumb.REPL.bind'), so no two hand-overs overlap.
handOver :: a -> IO ()
handOver = IORef.writeIORef handOverSlot . Unsafe.unsafeCoerce

-- | The value of 'handOver', at the type the statement that takes it gives.
handedOver :: IO a
handedOver = Unsafe.unsafeCoerce <$> IORef.readIORef handOverSlot

-- | The value whose CBOR was handed over.
handedOverBytes :: (Serialise a) => IO a
handedOverBytes = handedOver >>= Exception.evaluate . Serialise.deserialise . ByteString.Lazy.fromStrict

-- | A value of the interpreter's, evaluated or not, as object code has it.
data Held a = Held a

-- | The value that the stable pointer at the address is of, which may be freed once this is evaluated.
held :: Int -> Held a
held address = Unsafe.unsafePerformIO (Held <$> Foreign.deRefStablePtr (Foreign.castPtrToStablePtr (Foreign.intPtrToPtr (Foreign.IntPtr address))))
{-# NOINLINE held #-}

reach :: Held a -> a
reach (Held contents) = contents
{-# NOINLINE reach #-}

-- | What a statement asks of its REPL, at the type its caller names, as the REPL gave it for the statement that the calling thread is running.
introduced :: IO a
introduced =
    Session.current >>= \case
        Just Session.Context{introduction = Just asked} -> pure (Unsafe.unsafeCoerce asked)
        _ -> ioError (userError "not inside a statement of a REPL")
