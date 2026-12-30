-- | The terminal of a window, as far as giving it to a program goes: the statements that the window's REPL runs, which are no part of the app, find the window's link in their session (`Replumb.Scope.kept`). A program on a terminal of the shell's (`Hekhal.Internal.Shell.Attached`) that takes the alternate screen is passed through to it: its output is written to the terminal as it is, and the app draws nothing until it is given back.
module Hekhal.Internal.Terminal.Foreground (
    handOver,
    passThrough,
    forward,
    giveBack,
    unlessPassing,
) where

import Control.Concurrent.MVar (modifyMVar_, withMVar)
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder, byteString)
import Data.Text qualified as Text
import Hekhal.Internal.Message qualified as Message
import Hekhal.Internal.Terminal.Link (Command, Link)
import Hekhal.Internal.Terminal.Link qualified as Link
import Hekhal.Terminal.Screen (Colors (..))
import Replumb.Scope qualified as Scope
import System.Exit (ExitCode)

-- | Gives the calling statement's window's terminal to the program until it ends, and says how: it is an error where the session has no window.
handOver :: Command -> IO ExitCode
handOver command = (Scope.kept :: IO (Maybe Link)) >>= maybe (ioError (userError (Text.unpack Message.noTerminal))) (\link -> link.handOver command)

-- | Starts passing the link's terminal through, after the screen the program has so far (as the colours the terminal has), which is written to it.
passThrough :: Link -> (Colors -> Builder) -> IO ()
passThrough link screen = modifyMVar_ link.passing (\_ -> link.send (screen (if link.trueColor then TrueColor else Palette256)) >> pure True)

-- | Writes what the program wrote to the terminal, if it is passed through.
forward :: Link -> ByteString -> IO ()
forward link bytes = withMVar link.passing \on -> if on then link.send (byteString bytes) else pure ()

-- | Stops passing the terminal through, and puts back the modes the app has it in that the program may have changed. The app draws everything again.
giveBack :: Link -> IO ()
giveBack link = modifyMVar_ link.passing \on -> if on then link.send restored >> pure False else pure False
  where
    restored = "\ESC[0m\ESC[?1002l\ESC[?1003l\ESC[?1000h\ESC[?1006h\ESC[?2004l\ESC[?1004l\ESC[?1l\ESC>\ESC[?7h\ESC[?25l\ESC[0 q"

-- | The action, unless the terminal is passed through, which is the result given then. The terminal isn't passed through or given back while it runs.
unlessPassing :: Link -> a -> IO a -> IO a
unlessPassing link skipped action = withMVar link.passing \on -> if on then pure skipped else action
