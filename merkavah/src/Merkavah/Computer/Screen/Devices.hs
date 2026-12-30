-- | A keyboard and a pointer for a Wayland compositor, by its virtual-keyboard and virtual-pointer protocols. They stay plugged in, as a program loses the first key of a keyboard that has just come.
module Merkavah.Computer.Screen.Devices (Devices (..), withDevices) where

import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar qualified as MVar
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.ByteString.Unsafe qualified as ByteString.Unsafe
import Data.Char qualified as Char
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Word (Word32)
import Foreign.C (CChar, CInt (..), CSize (..))
import Foreign.C qualified
import Foreign.Ptr (Ptr)
import GHC.Clock (getMonotonicTimeNSec)
import Merkavah.Computer.Keys (Key (..), Modifier (..), Stroke (..))
import Merkavah.Computer.Surface (Pointer (..))
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as Socket.ByteString
import Numeric (showHex)
import System.IO qualified as IO
import System.IO.Temp qualified as Temp
import System.Posix.IO qualified as Posix
import System.Posix.Types (CSsize (..))

foreign import ccall "computer_send_descriptor" sendDescriptor :: CInt -> Ptr CChar -> CSize -> CInt -> IO CSsize

data Devices = Devices
    { pointer :: (Int, Int) -> Pointer -> IO ()
    , stroke :: Stroke -> IO ()
    }

data Told = Told
    { globals :: Map Text Word32
    -- ^ The names of what the compositor offers, by interface.
    , synced :: Word32
    -- ^ The last callback that it has come to.
    , ended :: Maybe Text
    -- ^ Why it tells no more.
    }

data Argument = Number Word32 | Words Text

-- | Devices for a screen of this size, of the compositor at the socket.
withDevices :: FilePath -> (Int, Int) -> (Devices -> IO a) -> IO a
withDevices path (width, height) action =
    Exception.bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close \socket -> do
        Socket.connect socket (Socket.SockAddrUnix path)
        told <- STM.newTVarIO Told{globals = Map.empty, synced = 0, ended = Nothing}
        identifiers <- IORef.newIORef display
        let new = IORef.atomicModifyIORef' identifiers \newest -> (newest + 1, newest + 1)
            send object opcode arguments = Socket.ByteString.sendAll socket (request object opcode arguments)
            synchronize = do
                callback <- new
                send display 0 [Number callback]
                state <- STM.atomically do
                    now <- STM.readTVar told
                    now <$ STM.check (now.synced >= callback || Maybe.isJust now.ended)
                mapM_ (ioError . userError . Text.unpack) state.ended
        Async.withAsync (listen socket told) \_ -> do
            registry <- new
            send display 1 [Number registry]
            synchronize
            offered <- (.globals) <$> STM.readTVarIO told
            let bind interface = do
                    name <- maybe (ioError (userError ("the compositor has no " <> Text.unpack interface))) pure (Map.lookup interface offered)
                    object <- new
                    object <$ send registry 0 [Number name, Words interface, Number 1, Number object]
            seat <- bind "wl_seat"
            keyboards <- bind "zwp_virtual_keyboard_manager_v1"
            keyboard <- new
            send keyboards 0 [Number seat, Number keyboard]
            pointers <- bind "zwlr_virtual_pointer_manager_v1"
            mouse <- new
            send pointers 0 [Number seat, Number mouse]
            let keymap other = Temp.withSystemTempFile "keymap" \file handle -> do
                    let text = Text.Encoding.encodeUtf8 (keymapOf other) <> "\0"
                    ByteString.hPut handle text
                    IO.hClose handle
                    Exception.bracket (Posix.openFd file Posix.ReadOnly Posix.defaultFileFlags) Posix.closeFd \descriptor -> do
                        _ <- Socket.withFdSocket socket \number ->
                            ByteString.Unsafe.unsafeUseAsCStringLen (request keyboard 0 [Number 1, Number (fromIntegral (ByteString.length text))]) \(bytes, size) ->
                                Foreign.C.throwErrnoIfMinus1 "keymap" (sendDescriptor number bytes (fromIntegral size) (fromIntegral descriptor))
                        synchronize
            keymap (Character 'é')
            spare <- MVar.newMVar (Character 'é')
            let place key = case List.find (elem key . snd) layout of
                    Just (code, written) -> pure (code, [Shift | List.elemIndex key written == Just 1])
                    Nothing -> (spareCode, []) <$ MVar.modifyMVar_ spare \now -> key <$ Monad.when (now /= key) (keymap key)
                stroke Stroke{held, key} = do
                    (number, shifting) <- place key
                    let press state = milliseconds >>= \time -> send keyboard 1 [Number time, Number number, Number state]
                        holding mask = send keyboard 2 [Number mask, Number 0, Number 0, Number 0]
                    holding (List.foldl' (.|.) 0 (map maskOf (held <> shifting)))
                    press 1
                    press 0
                    holding 0
                    synchronize
                pointer (x, y) kind = do
                    time <- milliseconds
                    let move = send mouse 1 (Number time : map (Number . fromIntegral) [x, y, width, height])
                        button state = send mouse 2 [Number time, Number 0x110, Number state]
                    case kind of
                        Moved -> move
                        Dragged -> move
                        Pressed -> button 1
                        Released -> button 0
                        -- In 24.8 fixed point, from a touchpad, whose scrolling has no steps.
                        Wheeled amount -> send mouse 5 [Number 2] >> send mouse 3 [Number time, Number 0, Number (fromIntegral (amount * 256))]
                    send mouse 4 []
                    synchronize
            action Devices{pointer, stroke}
  where
    display = 1
    milliseconds = fromIntegral . (`div` 1_000_000) <$> getMonotonicTimeNSec
    maskOf = \case
        Shift -> 1
        Ctrl -> 4
        Alt -> 8
        Super -> 64

request :: Word32 -> Word32 -> [Argument] -> ByteString
request object opcode arguments = built (Builder.word32LE object <> Builder.word32LE (shiftL (fromIntegral (ByteString.length body) + 8) 16 .|. opcode)) <> body
  where
    built = ByteString.Lazy.toStrict . Builder.toLazyByteString
    body = built (foldMap argument arguments)
    argument = \case
        Number number -> Builder.word32LE number
        Words text ->
            let bytes = Text.Encoding.encodeUtf8 text <> "\0"
             in Builder.word32LE (fromIntegral (ByteString.length bytes)) <> Builder.byteString bytes <> Builder.byteString (ByteString.replicate (negate (ByteString.length bytes) `mod` 4) 0)

listen :: Socket.Socket -> STM.TVar Told -> IO ()
listen socket told = go "" `Exception.finally` end "the screen has ended"
  where
    change = STM.atomically . STM.modifyTVar' told
    end why = change \now -> now{ended = Just (Maybe.fromMaybe why now.ended)}
    go buffer
        | ByteString.length buffer >= 8
        , ByteString.length buffer >= size = do
            heard (wordAt buffer 0) (wordAt buffer 4 .&. 0xffff) (ByteString.drop 8 (ByteString.take size buffer))
            go (ByteString.drop size buffer)
        | otherwise = Socket.ByteString.recv socket 65_536 >>= \more -> Monad.unless (ByteString.null more) (go (buffer <> more))
      where
        size = fromIntegral (shiftR (wordAt buffer 4) 16)
    -- Object 1 is the display, which tells what was wrong, and 2 the registry. All others that say something here are callbacks, or older than any that is waited for.
    heard :: Word32 -> Word32 -> ByteString -> IO ()
    heard 1 0 body = end ("the screen refused a request: " <> textAt body 8)
    heard 2 0 body = change \now -> now{globals = Map.insert (textAt body 4) (wordAt body 0) now.globals}
    heard object _ _ = Monad.when (object > 2) (change \now -> now{synced = max now.synced object})
    textAt body offset = Text.Encoding.decodeUtf8Lenient (ByteString.take (fromIntegral (wordAt body offset) - 1) (ByteString.drop (offset + 4) body))

-- | A number of the protocol's, which are in the machine's order: x86's and ARM's.
wordAt :: ByteString -> Int -> Word32
wordAt bytes offset = ByteString.foldr (\byte above -> shiftL above 8 .|. fromIntegral byte) 0 (ByteString.take 4 (ByteString.drop offset bytes))

-- | The keys of a US keyboard by their codes, as Chromium drops what comes from one that no keyboard has, each with what it writes without Shift and with it.
layout :: [(Word32, [Key])]
layout =
    row 2 "1234567890-=" "!@#$%^&*()_+"
        <> row 16 "qwertyuiop[]" "QWERTYUIOP{}"
        <> row 30 "asdfghjkl;'`" "ASDFGHJKL:\"~"
        <> row 43 "\\zxcvbnm,./" "|ZXCVBNM<>?"
        <> [(1, [Escape]), (14, [BackSpace]), (15, [Tab]), (28, [Return]), (57, [Character ' ']), (87, [F 11]), (88, [F 12]), (102, [Home]), (103, [ArrowUp]), (104, [PageUp]), (105, [ArrowLeft]), (106, [ArrowRight]), (107, [End]), (108, [ArrowDown]), (109, [PageDown]), (110, [Insert]), (111, [Delete])]
        <> [(58 + fromIntegral index, [F index]) | index <- [1 .. 10]]
  where
    row first = zipWith3 (\code one other -> (code, [Character one, Character other])) [first ..]

-- | F13's, which writes any character that the others don't, by a keymap for it.
spareCode :: Word32
spareCode = 183

-- | A keymap in xkb's language, whose codes are 8 more, given what the spare key writes.
keymapOf :: Key -> Text
keymapOf spare =
    Text.unlines $
        ["xkb_keymap {", "xkb_keycodes \"computer\" {", "minimum = 8;", "maximum = 255;"]
            <> ["<K" <> number code <> "> = " <> number (code + 8) <> ";" | (code, _) <- keys]
            <> ["};", "xkb_types \"computer\" { include \"complete\" };", "xkb_compatibility \"computer\" { include \"complete\" };", "xkb_symbols \"computer\" {"]
            <> ["key <K" <> number code <> "> {[" <> Text.intercalate ", " (map symbol written) <> "]};" | (code, written) <- keys]
            <> ["};", "};"]
  where
    keys = (spareCode, [spare]) : layout
    number :: (Show a) => a -> Text
    number = Text.pack . show
    symbol = \case
        Character character -> "U" <> Text.justifyRight 4 '0' (Text.pack (showHex (Char.ord character) ""))
        ArrowUp -> "Up"
        ArrowDown -> "Down"
        ArrowLeft -> "Left"
        ArrowRight -> "Right"
        PageUp -> "Prior"
        PageDown -> "Next"
        F index -> "F" <> number index
        other -> Text.pack (show other)
