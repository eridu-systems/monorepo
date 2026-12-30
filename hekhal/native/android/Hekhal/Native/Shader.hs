-- | The program that draws drops, for the GPU, compiled before this is.
module Hekhal.Native.Shader (
    drop,
) where

import Prelude hiding (drop)

import Data.ByteString (ByteString)
import Data.ByteString.Unsafe (unsafePackCStringLen)
import Foreign (Ptr, peek)
import Foreign.C (CInt (..), CString)
import System.IO.Unsafe (unsafePerformIO)

-- | As SPIR-V.
drop :: ByteString
drop = unsafePerformIO (peek hekhal_shader_size >>= \size -> unsafePackCStringLen (hekhal_shader, fromIntegral size))

foreign import ccall "&" hekhal_shader :: CString

foreign import ccall "&" hekhal_shader_size :: Ptr CInt
