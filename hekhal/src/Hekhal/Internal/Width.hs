-- | How many columns a character takes in a terminal: glibc's widths, which follow current Unicode, so that emoji and combining marks are as terminals draw them.
module Hekhal.Internal.Width (
    characterWidth,
) where

import Foreign.C (CInt (..), CString, CWchar (..), withCString)
import System.IO.Unsafe (unsafePerformIO)

foreign import capi unsafe "locale.h setlocale"
    setlocale :: CInt -> CString -> IO CString

foreign import capi "locale.h value LC_CTYPE" lcCtype :: CInt

foreign import capi unsafe "wchar.h wcwidth" wcwidth :: CWchar -> CInt

-- | Sets the locale that has the widths, once, before the first width is asked.
{-# NOINLINE widthsKnown #-}
widthsKnown :: ()
widthsKnown = unsafePerformIO (withCString "C.UTF-8" (setlocale lcCtype) >> pure ())

-- | 0 for what combines with the character before it, 2 for what is wide, and 1 for the rest, which includes what glibc can't print, such as unassigned code points: terminals give those a column.
characterWidth :: Char -> Int
characterWidth c =
    widthsKnown `seq` case wcwidth (fromIntegral (fromEnum c)) of
        w | w < 0 -> 1
        w -> min 2 (fromIntegral w)
