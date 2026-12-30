{-# LANGUAGE NoFieldSelectors #-}

-- | SDL's window: its events, and drawing in its pixels. All but 'wake' is for the main thread alone.
module Hekhal.Native.Window (
    Window,
    open,
    wake,
    density,
    size,
    dark,
    typing,
    titled,
    typingAt,
    Event (..),
    next,
    waiting,
    Rectangle (..),
    begin,
    clip,
    fill,
    layer,
    writing,
    covered,
    soaking,
    Material (..),
    drop,
    dent,
    shadow,
    lettersSize,
    keepLetter,
    write,
    rolling,
    copy,
    browse,
    present,
    described,
) where

import Prelude hiding (drop)

import Control.Exception qualified as Exception
import Control.Monad (join, when, zipWithM_)
import Data.Bits (testBit, (.&.))
import Data.ByteString qualified as ByteString
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Char (chr)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Word (Word8)
import Dub.Key (Key (..), Modifier (..))
import Foreign (Ptr, alloca, allocaArray, castPtr, nullPtr, peek, peekArray, pokeElemOff, withArray)
import Foreign.C (CDouble (..), CFloat (..), CInt (..), CString, peekCString, withCString)
import GHC.Float (double2Float)
import Hekhal.Internal.Liquid (Part (..))
import Hekhal.Internal.Look (Color (..))
import Hekhal.Internal.Native (Input (..), Phase (..))
import Hekhal.Native.Shader qualified as Shader
import Hekhal.Scene qualified as Scene
import Numeric (showFFloat)

newtype Window = Window (Ptr Window)

open :: String -> Int -> Int -> IO Window
open title width height = do
    window <- withCString title \name -> unsafeUseAsCStringLen Shader.drop \(shader, bytes) -> hekhal_window_open name (fromIntegral width) (fromIntegral height) (fromIntegral lettersSize) (castPtr shader) (fromIntegral bytes)
    if window == nullPtr then hekhal_window_error >>= peekCString >>= ioError . userError else pure (Window window)

-- | Gives the window a 'Woken', from any thread.
wake :: Window -> IO ()
wake (Window window) = hekhal_window_wake window

-- | How many pixels a unit of a scene is.
density :: Window -> IO Double
density (Window window) = realToFrac <$> hekhal_window_density window

-- | In the units of scenes.
size :: Window -> IO (Double, Double)
size (Window window) = alloca \width -> alloca \height -> do
    hekhal_window_size window width height
    (,) <$> (fromIntegral <$> peek width) <*> (fromIntegral <$> peek height)

-- | Whether the desktop is dark, as far as it says.
dark :: IO Bool
dark = (/= 0) <$> hekhal_window_dark

titled :: Window -> Text -> IO ()
titled (Window window) title = ByteString.useAsCString (encodeUtf8 title) (hekhal_window_title window)

-- | Whether keys are text, which come as 'Typed' then, by way of the input method.
typing :: Window -> Bool -> IO ()
typing (Window window) = hekhal_window_typing window . fromIntegral . fromEnum

-- | Where text goes, in the units of scenes, beside which the input method shows its candidates.
typingAt :: Window -> Double -> Double -> Double -> Double -> IO ()
typingAt (Window window) left top width height = hekhal_window_typing_at window (round left) (round top) (round width) (round height)

-- | The mouse is at a place, in the units of scenes, or has left the window.
data Event = Woken | Resized | Closed | Pointed (Maybe (Double, Double)) | Told Input
    deriving (Eq, Show)

-- | The next event, once there is one.
next :: Window -> IO Event
next window = receive window 1 >>= maybe (next window) pure . join

-- | The events that have come already. Of a mouse that went from place to place meanwhile only the last one counts.
waiting :: Window -> IO [Event]
waiting window = foldr after [] <$> come
  where
    come = receive window 0 >>= maybe (pure []) (\event -> maybe id (:) event <$> come)
    after event later = case (event, later) of
        (Pointed _, Pointed _ : _) -> later
        (Told (Dragged _ _), Told (Dragged _ _) : _) -> later
        _ -> event : later

-- | Nothing if there is no event, and an event of nothing for one that means nothing here.
receive :: Window -> CInt -> IO (Maybe (Maybe Event))
receive (Window window) wait = allocaArray 3 \numbers -> allocaArray capacity \text -> do
    kind <- hekhal_window_next window wait numbers text (fromIntegral capacity)
    [first, second, third] <- map realToFrac <$> peekArray 3 numbers
    let said = decodeUtf8Lenient <$> ByteString.packCString text
    case kind of
        -1 -> pure Nothing
        1 -> pure (Just (Just Woken))
        2 -> Just <$> traverse pasting (pressedKey (round first) (round second) (round third))
        3 -> Just . Just . Told . Typed <$> said
        4 -> Just . Just . Told . Composing <$> said
        5 -> pure (Just (Just (Told (Wheel first second third))))
        6 -> pure (Just (Just Resized))
        7 -> pure (Just (Just (Told (Focused (first /= 0)))))
        8 -> pure (Just (Just Closed))
        9 -> pure (Just (Just (Pointed (Just (first, second)))))
        10 -> pure (Just (Just (Pointed Nothing)))
        11 -> pure (Just (Just (Told (Clicked first second))))
        12 -> pure (Just (Just (Told (Dragged first second))))
        13 -> pure (Just (Just (Told (Dark (first /= 0)))))
        14 -> pure (Just (Just (Told (Tapped first second))))
        _ -> pure (Just Nothing)
  where
    capacity = 4096
    pasting = \case
        Pressed phase (KChar character) [MCtrl] | phase /= Release, character `elem` ['v', 'V'] -> Told . Pasted <$> clipboard
        input -> pure (Told input)

clipboard :: IO Text
clipboard = Exception.bracket hekhal_window_clipboard sdl_free (fmap decodeUtf8Lenient . ByteString.packCString)

-- | A shifted character is the character alone, as terminals give it.
pressedKey :: Int -> Int -> Int -> Maybe Input
pressedKey phase code held = do
    key <- keyOf code
    let modifiers = [modifier | (bit, modifier) <- zip [0 ..] [MShift, MCtrl, MAlt, MSuper], testBit held bit]
        unshifted = filter (/= MShift) modifiers
    pure case key of
        KTab | MShift `elem` modifiers -> Pressed pressed KBackTab unshifted
        KChar character | character /= ' ' -> Pressed pressed key unshifted
        _ -> Pressed pressed key modifiers
  where
    pressed = case phase of
        0 -> Press
        1 -> Repeat
        _ -> Release

-- | SDL's keycodes (SDL_keycode.h): a character's is the character, and that of a key with none is its scancode with bit 30 set.
keyOf :: Int -> Maybe Key
keyOf code
    | testBit code 30 = lookup (code .&. 0xFFFF) others
    | testBit code 29 = Nothing
    | otherwise = case code of
        0 -> Nothing
        0x08 -> Just KBS
        0x09 -> Just KTab
        0x0D -> Just KEnter
        0x1B -> Just KEsc
        0x7F -> Just KDel
        _ -> Just (KChar (chr code))
  where
    others =
        [(0x49, KInsert), (0x4A, KHome), (0x4B, KPageUp), (0x4C, KDel), (0x4D, KEnd), (0x4E, KPageDown), (0x4F, KRight), (0x50, KLeft), (0x51, KDown), (0x52, KUp), (0x58, KEnter)]
            <> zip [0x3A .. 0x45] (map KFunction [1 ..])
            <> zip [0x68 .. 0x73] (map KFunction [13 ..])
            <> zip [0x54 .. 0x57] (map KChar "/*-+")
            <> zip [0x59 .. 0x63] (map KChar "1234567890.")
            <> zip [0xE0 .. 0xE3] modifiers
            <> zip [0xE4 .. 0xE7] modifiers
    modifiers = map KModifier [MCtrl, MShift, MAlt, MSuper]

-- | In pixels.
data Rectangle = Rectangle {left :: Int, top :: Int, width :: Int, height :: Int}
    deriving (Eq, Show)

-- | Starts a frame, of one colour.
begin :: Window -> Color -> IO ()
begin (Window window) color = orThrow (hekhal_window_begin window color.red color.green color.blue)

-- | What is drawn from here on is drawn within the rectangle.
clip :: Window -> Rectangle -> IO ()
clip (Window window) area = hekhal_window_clip window (fromIntegral area.left) (fromIntegral area.top) (fromIntegral area.width) (fromIntegral area.height)

fill :: Window -> Rectangle -> Color -> IO ()
fill (Window window) area color = hekhal_window_fill window (fromIntegral area.left) (fromIntegral area.top) (fromIntegral area.width) (fromIntegral area.height) color.red color.green color.blue

-- | What has been drawn is under what is drawn from here on, in the whole window.
layer :: Window -> IO ()
layer (Window window) = hekhal_window_layer window

-- | Draws not on the page, but what is to be 'Written' on a drop.
writing :: Window -> IO () -> IO ()
writing (Window window) draw = hekhal_window_write window 1 *> draw *> hekhal_window_write window 0

-- | How much of each pixel of the texture of letters is covered.
covered :: Window -> IO (Ptr Word8)
covered (Window window) = hekhal_window_covered window

-- | Has something put ink into pixels of the window, given how wide and high it is and a box that is to have all of it, which is then to be drawn as 'Ink' in a colour, with the letters that it has, as hekhal_pool_letters does. Is where that is, if anywhere.
soaking :: Window -> Color -> (Ptr Word8 -> CInt -> CInt -> Ptr CInt -> IO (Ptr CFloat, CInt)) -> IO (Maybe Rectangle)
soaking (Window window) color putting = allocaArray 2 \extent -> withArray [maxBound, maxBound, 0, 0] \box -> do
    pixels <- hekhal_window_ink window extent
    [width, height] <- peekArray 2 extent
    (letters, count) <- putting pixels width height box
    hekhal_window_soak window box letters count color.red color.green color.blue
    [left, top, right, bottom] <- peekArray 4 box
    pure if left >= right || top >= bottom then Nothing else Just (Rectangle (fromIntegral left) (fromIntegral top) (fromIntegral (right - left)) (fromIntegral (bottom - top)))

-- | What a drop is made of: mercury or pewter floats over the text, glass is over what is chosen, and a shade over what was chosen where the cursor isn't now. Written is what 'writing' drew, on a drop of metal, around whose rim it goes. Ink is what was soaked.
data Material = Mercury | Pewter | Glass | Shade | Written | Ink
    deriving (Enum)

-- | Draws a drop, whose shape is in pixels, over the layer below, which has a density.
drop :: Window -> Double -> Material -> [Part] -> IO ()
drop (Window window) density' material shape =
    allocaArray (11 * count) \numbers -> do
        for_ (zip [0, 11 ..] shape) \(from, Part blur (atTop, atBottom) (Scene.Rectangle left top width height) body) ->
            zipWithM_ (\index number -> pokeElemOff numbers (from + index) (CFloat (double2Float number))) [0 ..] [left, top, left + width, top + height, blur, body.left, body.top, body.width, body.height, atTop, atBottom]
        hekhal_window_drop window numbers (fromIntegral count) (realToFrac density') (fromIntegral (fromEnum material))
  where
    count = length shape

-- | Presses dents of these shapes, in pixels, into what is drawn already, which is dark or not and has a density.
dent :: Window -> Double -> Bool -> [Part] -> IO ()
dent (Window window) density' isDark shapes = for_ shapes \(Part blur _ (Scene.Rectangle left top width height) _) ->
    hekhal_window_dent window (realToFrac left) (realToFrac top) (realToFrac width) (realToFrac height) (realToFrac blur) (realToFrac density') (if isDark then 1 else 0)

-- | The shadow of a sheet that is over all that is below a shape, on what is drawn already, which is dark or not and has a density. It is so strong, up to 1.
shadow :: Window -> Double -> Bool -> Double -> Part -> IO ()
shadow (Window window) density' isDark strength (Part _ _ (Scene.Rectangle left top width height) _) =
    hekhal_window_shadow window (realToFrac left) (realToFrac top) (realToFrac width) (realToFrac height) (realToFrac strength) (realToFrac density') (if isDark then 1 else 0)

-- | How wide and high the texture of letters is.
lettersSize :: Int
lettersSize = 2048

-- | Puts pixels, of four bytes each, at a place in the texture of letters.
keepLetter :: Window -> Rectangle -> Ptr Word8 -> IO ()
keepLetter (Window window) area = hekhal_window_keep_letter window (fromIntegral area.left) (fromIntegral area.top) (fromIntegral area.width) (fromIntegral area.height)

-- | Draws so many letters, each by seven numbers: its place in the texture of letters, the pixel where its left top corner goes, and 1 if it has colours of its own. The white of the others is in the colour.
write :: Window -> Ptr CFloat -> Int -> Color -> IO ()
write (Window window) numbers count color = hekhal_window_letters window numbers (fromIntegral count) color.red color.green color.blue

copy :: Window -> Text -> IO ()
copy _ text = ByteString.useAsCString (encodeUtf8 text) hekhal_window_copy

browse :: Window -> Text -> IO Bool
browse _ address = (/= 0) <$> ByteString.useAsCString (encodeUtf8 address) hekhal_window_browse

-- | For people: what draws the window, its size, and how long the last frames took that were in motion.
described :: Window -> IO Text
described window@(Window pointer) = do
    driver <- allocaArray 512 \text -> hekhal_window_driver pointer text 512 *> (decodeUtf8Lenient <$> ByteString.packCString text)
    (width, height) <- size window
    scale <- density window
    [count, median, slow, _, _] <- allocaArray 5 \told -> hekhal_frames told *> peekArray 5 told
    pure . Text.unlines $
        [ "drawn by " <> driver
        , Text.show (round width :: Int) <> " × " <> Text.show (round height :: Int) <> " at a scale of " <> Text.pack (showFFloat (Just 2) scale "")
        , Text.show (round count :: Int) <> " frames in motion, " <> milliseconds median <> " apart, 5% of them more than " <> milliseconds slow
        ]
  where
    milliseconds (CDouble time) = Text.pack (showFFloat (Just 1) time " ms")

-- | Shows what has been drawn.
present :: Window -> IO ()
present (Window window) = orThrow (hekhal_window_present window)

orThrow :: IO CInt -> IO ()
orThrow action = action >>= \done -> when (done == 0) (hekhal_window_error >>= peekCString >>= ioError . userError)

foreign import ccall hekhal_window_open :: CString -> CInt -> CInt -> CInt -> Ptr Word8 -> CInt -> IO (Ptr Window)

foreign import ccall unsafe hekhal_window_error :: IO CString

foreign import ccall unsafe hekhal_window_wake :: Ptr Window -> IO ()

foreign import ccall unsafe hekhal_window_density :: Ptr Window -> IO CDouble

foreign import ccall unsafe hekhal_window_size :: Ptr Window -> Ptr CInt -> Ptr CInt -> IO ()

foreign import ccall unsafe hekhal_window_covered :: Ptr Window -> IO (Ptr Word8)

foreign import ccall unsafe hekhal_window_ink :: Ptr Window -> Ptr CInt -> IO (Ptr Word8)

foreign import ccall unsafe hekhal_window_soak :: Ptr Window -> Ptr CInt -> Ptr CFloat -> CInt -> Word8 -> Word8 -> Word8 -> IO ()

foreign import ccall unsafe hekhal_window_dark :: IO CInt

foreign import ccall hekhal_window_typing :: Ptr Window -> CInt -> IO ()

foreign import ccall hekhal_window_title :: Ptr Window -> CString -> IO ()

foreign import ccall unsafe hekhal_window_typing_at :: Ptr Window -> CInt -> CInt -> CInt -> CInt -> IO ()

foreign import ccall hekhal_window_next :: Ptr Window -> CInt -> Ptr CDouble -> CString -> CInt -> IO CInt

foreign import ccall hekhal_window_begin :: Ptr Window -> Word8 -> Word8 -> Word8 -> IO CInt

foreign import ccall hekhal_window_layer :: Ptr Window -> IO ()

foreign import ccall hekhal_window_write :: Ptr Window -> CInt -> IO ()

foreign import ccall unsafe hekhal_window_clip :: Ptr Window -> CInt -> CInt -> CInt -> CInt -> IO ()

foreign import ccall unsafe hekhal_window_fill :: Ptr Window -> CFloat -> CFloat -> CFloat -> CFloat -> Word8 -> Word8 -> Word8 -> IO ()

foreign import ccall unsafe hekhal_window_drop :: Ptr Window -> Ptr CFloat -> CInt -> CFloat -> CInt -> IO ()

foreign import ccall unsafe hekhal_window_shadow :: Ptr Window -> CFloat -> CFloat -> CFloat -> CFloat -> CFloat -> CFloat -> CInt -> IO ()

foreign import ccall unsafe hekhal_window_dent :: Ptr Window -> CFloat -> CFloat -> CFloat -> CFloat -> CFloat -> CFloat -> CInt -> IO ()

foreign import ccall unsafe hekhal_window_keep_letter :: Ptr Window -> CInt -> CInt -> CInt -> CInt -> Ptr Word8 -> IO ()

-- | What is written in it rolls to and fro for as long as it is shown.
rolling :: Window -> IO () -> IO ()
rolling (Window window) write' = hekhal_window_rolling window 1 *> write' <* hekhal_window_rolling window 0

foreign import ccall unsafe hekhal_window_rolling :: Ptr Window -> CInt -> IO ()

foreign import ccall unsafe hekhal_window_letters :: Ptr Window -> Ptr CFloat -> CInt -> Word8 -> Word8 -> Word8 -> IO ()

foreign import ccall hekhal_window_copy :: CString -> IO ()
foreign import ccall hekhal_window_browse :: CString -> IO CInt

foreign import ccall hekhal_window_clipboard :: IO CString

foreign import ccall unsafe "SDL_free" sdl_free :: CString -> IO ()

foreign import ccall unsafe hekhal_window_driver :: Ptr Window -> CString -> CInt -> IO ()

foreign import ccall unsafe hekhal_frames :: Ptr CDouble -> IO ()

foreign import ccall hekhal_window_present :: Ptr Window -> IO CInt
