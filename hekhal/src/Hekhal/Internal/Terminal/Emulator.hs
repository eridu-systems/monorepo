-- | A terminal emulator, libvterm behind `cbits/hekhal_vterm.c`. What a program on a terminal writes goes in with `feed`, and what shows (the screen, the lines that scrolled off it, where the cursor is, whether the program is on the alternate screen) is read out as styled rows; keys go in with `press` as the bytes a program on a terminal reads. An emulator may be used from several threads: each call is one step.
module Hekhal.Internal.Terminal.Emulator (
    Emulator,
    Status (..),
    new,
    feed,
    press,
    wheel,
    resize,
    status,
    screenRow,
    takeScrollback,
) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Data.Bits (shiftR, testBit, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Char (chr)
import Data.Int (Int32)
import Data.List (groupBy)
import Data.Text (Text)
import Data.Text qualified as Text
import Foreign (ForeignPtr, FunPtr, Ptr, allocaArray, allocaBytes, newForeignPtr, peekArray, withForeignPtr)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..), CSize (..), CUInt (..))

import Dub.Key (Key (..), Modifier (..))
import Hekhal.View (Color (..), CursorLook (..), CursorShape (..), Span (..), Style (..), plainStyle)

data Terminal

foreign import ccall unsafe "hekhal_term_new" newTerminal :: CInt -> CInt -> IO (Ptr Terminal)
foreign import ccall unsafe "&hekhal_term_free" freeTerminal :: FunPtr (Ptr Terminal -> IO ())
foreign import ccall unsafe "hekhal_term_write" writeTerminal :: Ptr Terminal -> CString -> CSize -> IO ()
foreign import ccall unsafe "hekhal_term_take_output" takeOutput :: Ptr Terminal -> CString -> CSize -> IO CSize
foreign import ccall unsafe "hekhal_term_resize" resizeTerminal :: Ptr Terminal -> CInt -> CInt -> IO ()
foreign import ccall unsafe "hekhal_term_state" stateOf :: Ptr Terminal -> Ptr Int32 -> IO ()
foreign import ccall unsafe "hekhal_term_row" rowOf :: Ptr Terminal -> CInt -> Ptr Int32 -> IO ()
foreign import ccall unsafe "hekhal_term_scrollback_width" scrollbackWidth :: Ptr Terminal -> CInt -> IO CInt
foreign import ccall unsafe "hekhal_term_scrollback_row" scrollbackRowOf :: Ptr Terminal -> CInt -> Ptr Int32 -> IO ()
foreign import ccall unsafe "hekhal_term_drop_scrollback" dropScrollback :: Ptr Terminal -> IO ()
foreign import ccall unsafe "hekhal_term_key" keyOf :: Ptr Terminal -> CInt -> CInt -> IO ()
foreign import ccall unsafe "hekhal_term_character" characterOf :: Ptr Terminal -> CUInt -> CInt -> IO ()
foreign import ccall unsafe "hekhal_term_wheel" wheelOf :: Ptr Terminal -> CInt -> CInt -> CInt -> IO ()

foreign import capi "vterm.h value VTERM_KEY_ENTER" keyEnter :: CInt
foreign import capi "vterm.h value VTERM_KEY_TAB" keyTab :: CInt
foreign import capi "vterm.h value VTERM_KEY_BACKSPACE" keyBackspace :: CInt
foreign import capi "vterm.h value VTERM_KEY_ESCAPE" keyEscape :: CInt
foreign import capi "vterm.h value VTERM_KEY_UP" keyUp :: CInt
foreign import capi "vterm.h value VTERM_KEY_DOWN" keyDown :: CInt
foreign import capi "vterm.h value VTERM_KEY_LEFT" keyLeft :: CInt
foreign import capi "vterm.h value VTERM_KEY_RIGHT" keyRight :: CInt
foreign import capi "vterm.h value VTERM_KEY_INS" keyInsert :: CInt
foreign import capi "vterm.h value VTERM_KEY_DEL" keyDelete :: CInt
foreign import capi "vterm.h value VTERM_KEY_HOME" keyHome :: CInt
foreign import capi "vterm.h value VTERM_KEY_END" keyEnd :: CInt
foreign import capi "vterm.h value VTERM_KEY_PAGEUP" keyPageUp :: CInt
foreign import capi "vterm.h value VTERM_KEY_PAGEDOWN" keyPageDown :: CInt
foreign import capi "vterm.h value VTERM_KEY_FUNCTION_0" keyFunctionZero :: CInt
foreign import capi "vterm.h value VTERM_MOD_SHIFT" modifierShift :: CInt
foreign import capi "vterm.h value VTERM_MOD_ALT" modifierAlt :: CInt
foreign import capi "vterm.h value VTERM_MOD_CTRL" modifierCtrl :: CInt

-- | A screen of a size, with what has scrolled off it, and the program that writes to it.
data Emulator = Emulator {terminal :: ForeignPtr Terminal, lock :: MVar ()}

-- | What an emulator is showing: its size, where its cursor is and whether it shows, whether the program is on the alternate screen (which has no scrollback), and how many lines have scrolled off the main one.
-- | What an emulator is showing: its size, where its cursor is, whether it shows and how it looks, whether the program is on the alternate screen (which has no scrollback), and how many lines have scrolled off the main one.
data Status = Status {rows :: Int, columns :: Int, cursorRow :: Int, cursorColumn :: Int, cursorVisible :: Bool, cursorLook :: CursorLook, alternate :: Bool, scrolledOff :: Int}
    deriving (Eq, Show)

-- | An emulator of that many rows and columns, with nothing on it.
new :: Int -> Int -> IO Emulator
new rows columns = do
    terminal <- newTerminal (fromIntegral rows) (fromIntegral columns) >>= newForeignPtr freeTerminal
    Emulator terminal <$> newMVar ()

locked :: Emulator -> (Ptr Terminal -> IO a) -> IO a
locked emulator action = withMVar emulator.lock \_ -> withForeignPtr emulator.terminal action

said :: Ptr Terminal -> IO ByteString
said terminal = allocaBytes chunk \buffer -> ByteString.concat <$> collect buffer
  where
    chunk = 4096
    collect buffer = do
        taken <- fromIntegral <$> takeOutput terminal buffer (fromIntegral chunk)
        if taken == 0
            then pure []
            else (:) <$> ByteString.packCStringLen (buffer, taken) <*> collect buffer

-- | Gives the emulator what the program wrote, and gives back what the emulator says to the program in answer.
feed :: Emulator -> ByteString -> IO ByteString
feed emulator bytes = locked emulator \terminal -> do
    unsafeUseAsCStringLen bytes \(pointer, size) -> writeTerminal terminal pointer (fromIntegral size)
    said terminal

-- | The bytes a program reads when the key is pressed with the modifiers held, as the program has asked the terminal to send them (an arrow is another sequence in the application's cursor mode).
press :: Emulator -> Key -> [Modifier] -> IO ByteString
press emulator key modifiers = locked emulator \terminal -> do
    case key of
        KChar character -> characterOf terminal (fromIntegral (fromEnum character)) (held (filter (/= MShift) modifiers))
        KEnter -> keyOf terminal keyEnter held'
        KEsc -> keyOf terminal keyEscape held'
        KBS -> keyOf terminal keyBackspace held'
        KDel -> keyOf terminal keyDelete held'
        KTab -> keyOf terminal keyTab held'
        KBackTab -> keyOf terminal keyTab (held (MShift : modifiers))
        KUp -> keyOf terminal keyUp held'
        KDown -> keyOf terminal keyDown held'
        KLeft -> keyOf terminal keyLeft held'
        KRight -> keyOf terminal keyRight held'
        KHome -> keyOf terminal keyHome held'
        KEnd -> keyOf terminal keyEnd held'
        KPageUp -> keyOf terminal keyPageUp held'
        KPageDown -> keyOf terminal keyPageDown held'
        KInsert -> keyOf terminal keyInsert held'
        KFunction number -> keyOf terminal (keyFunctionZero + fromIntegral number) held'
        KModifier _ -> pure ()
    said terminal
  where
    held' = held modifiers
    held = foldr (\modifier bits -> bits + weight modifier) 0
    weight = \case
        MShift -> modifierShift
        MAlt -> modifierAlt
        MCtrl -> modifierCtrl
        MSuper -> 0

-- | The bytes a program reads when the wheel is turned over a column and a row, down if the last is positive: none, unless it asked for the mouse.
wheel :: Emulator -> Int -> Int -> Int -> IO ByteString
wheel emulator column row rows = locked emulator \terminal -> wheelOf terminal (fromIntegral column) (fromIntegral row) (fromIntegral (fromEnum (rows > 0))) >> said terminal

-- | Gives the emulator a new size.
resize :: Emulator -> Int -> Int -> IO ()
resize emulator rows columns = locked emulator \terminal -> resizeTerminal terminal (fromIntegral rows) (fromIntegral columns)

-- | How the emulator is.
status :: Emulator -> IO Status
status emulator = locked emulator statusOf

statusOf :: Ptr Terminal -> IO Status
statusOf terminal = allocaArray 10 \array -> do
    stateOf terminal array
    values <- map fromIntegral <$> peekArray 10 array
    pure case values of
        [rows, columns, cursorRow, cursorColumn, visible, alternate, _, scrolledOff, shape, _] ->
            -- the cursor is never shown blinking
            Status{cursorVisible = visible /= (0 :: Int), cursorLook = CursorLook (shapeOf shape) False, alternate = alternate /= (0 :: Int), ..}
        _ -> error "hekhal_term_state gives ten numbers"
  where
    shapeOf = \case
        2 -> Underline
        3 -> Bar
        _ -> Block :: CursorShape

-- | A row of what is on the screen, from the top, in as many columns as the emulator has.
screenRow :: Emulator -> Int -> IO [Span]
screenRow emulator row = locked emulator \terminal -> do
    columns <- (.columns) <$> statusOf terminal
    allocaArray (columns * integersPerCell) \array -> do
        rowOf terminal (fromIntegral row) array
        peekSpans columns array

-- | The lines that have scrolled off the top of the main screen, the oldest first, each in as many columns as it had, which the emulator then no longer has.
takeScrollback :: Emulator -> IO [[Span]]
takeScrollback emulator = locked emulator \terminal -> do
    count <- (.scrolledOff) <$> statusOf terminal
    traverse (rowAt terminal) (take count [0 ..]) <* dropScrollback terminal
  where
    rowAt terminal index = do
        columns <- fromIntegral <$> scrollbackWidth terminal index
        allocaArray (columns * integersPerCell) \array -> do
            scrollbackRowOf terminal index array
            peekSpans columns array

-- | Made at once: a cell's integers, unread, take a hundred times what its character does.
peekSpans :: Int -> Ptr Int32 -> IO [Span]
peekSpans columns array = do
    spans <- spansOf <$> peekArray (columns * integersPerCell) array
    foldr seq () spans `seq` pure spans

integersPerCell :: Int
integersPerCell = 10

spansOf :: [Int32] -> [Span]
spansOf = map merge . groupBy (\a b -> fst a == fst b) . concatMap cellOf . chunks
  where
    chunks [] = []
    chunks values = let (cell, rest) = splitAt integersPerCell values in cell : chunks rest
    merge group@((style, _) : _) = Span style (Text.concat (map snd group))
    merge [] = Span plainStyle ""
    cellOf = \case
        [first, a, b, c, d, e, _, attributes, foreground, background]
            | first == -1 -> []
            | otherwise -> [(styleOf attributes foreground background, glyphOf (first : takeWhile (/= 0) [a, b, c, d, e]))]
        _ -> []
    glyphOf = \case
        0 : _ -> " "
        characters -> Text.pack (map (chr . min 0x10FFFF . fromIntegral) characters) :: Text

styleOf :: Int32 -> Int32 -> Int32 -> Style
styleOf attributes foreground background =
    plainStyle
        { bold = testBit attributes 0
        , underline = testBit attributes 1
        , italic = testBit attributes 2
        , inverse = testBit attributes 3
        , struck = testBit attributes 4
        , foreground = colorOf foreground
        , background = colorOf background
        }
  where
    colorOf color
        | color < 0 = Nothing
        | color >= 0x1000000 = Just (RGB (fromIntegral (color `shiftR` 16 .&. 255)) (fromIntegral (color `shiftR` 8 .&. 255)) (fromIntegral (color .&. 255)))
        | otherwise = Just (Indexed (fromIntegral color))
