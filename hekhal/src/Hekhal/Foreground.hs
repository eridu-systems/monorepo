-- | Programs that take the terminal over, as a shell's foreground jobs do: nvim, btop, a pager. The window leaves the alternate screen and raw mode, gives the program the terminal (its input and output, as the foreground process group, so that it gets what the terminal sends: ^C, ^Z and a changed size), waits for it to end and draws the window again.
module Hekhal.Foreground (
    run,
) where

import Replumb.Complete (Path (..))
import Replumb.Files (pwd)
import System.Exit (ExitCode)

import Hekhal.Internal.Terminal.Foreground (handOver)
import Hekhal.Internal.Terminal.Link (Command (..))
import Hekhal.Internal.Terminal.Window (environmentOfWindow)

-- | Runs the program, found on the path, with the arguments, in the directory and the environment of the statement, while it has the terminal to itself: @run "nvim" ["notes.md"]@. Gives its exit code: 128 and the signal if a signal ended it, 127 if it was not found. Fails where there is no terminal to give, as in a window that has none.
run :: FilePath -> [String] -> IO ExitCode
run program arguments = do
    Path directory <- pwd
    environment <- environmentOfWindow
    handOver Command{program, arguments, directory, environment}
