-- | A pseudoterminal: the program's end is a terminal, and ours is a descriptor that reads what the program writes and writes what it reads.
module Hekhal.Internal.Terminal.Pty (
    open,
    resize,
) where

import Foreign.C.Types (CInt (..))
import System.Posix.IO (FdOption (CloseOnExec, NonBlockingRead), setFdOption)
import System.Posix.Terminal (openPseudoTerminal)
import System.Posix.Types (Fd (..))

foreign import ccall unsafe "hekhal_set_window_size" setWindowSize :: CInt -> CInt -> CInt -> IO ()

-- | Our end and the program's end of a new pseudoterminal. Neither is inherited by the programs started meanwhile: the one that runs on the terminal is given its end when it starts.
open :: IO (Fd, Fd)
open = do
    (master, slave) <- openPseudoTerminal
    setFdOption master CloseOnExec True
    setFdOption slave CloseOnExec True
    setFdOption master NonBlockingRead True
    pure (master, slave)

-- | Tells the program on the terminal its size, rows and columns, which it hears of as a window change.
resize :: Fd -> Int -> Int -> IO ()
resize (Fd descriptor) rows columns = setWindowSize descriptor (fromIntegral rows) (fromIntegral columns)
