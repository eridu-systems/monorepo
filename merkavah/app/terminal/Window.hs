-- | The window of the program, which is another one, so that one that can't open takes nothing along.
module Window (opened, coming) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Merkavah.Setup.Fetching (Arrived, described, fetch)
import Merkavah.Setup.Program (Directories (..))
import System.Directory (createDirectoryIfMissing)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode, WriteMode), hFlush, hGetLine, stdout, withFile)
import System.IO.Error (tryIOError)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, waitForProcess)

-- | Opens it, with these arguments, if there is a display, and gives whether it did. It goes on without this program and its terminal. Where the system's graphics drivers don't do, ours come first.
opened :: Directories -> [String] -> IO Bool
opened here arguments = do
    displays <- traverse lookupEnv ["WAYLAND_DISPLAY", "DISPLAY"]
    lookupEnv "MERKAVAH_WINDOW" >>= \case
        Just window | any (maybe False (/= "")) displays -> do
            createDirectoryIfMissing True here.cache
            attempt window >>= \case
                Left why | "GPU" `Text.isInfixOf` why -> fetch "drivers" (coming "Graphics drivers") >>= either (instead . Left) (const (attempt window >>= instead))
                result -> instead result
        _ -> pure False
  where
    instead = \case
        Right () -> pure True
        Left why -> False <$ Text.putStrLn ("The window couldn't open, so all goes on here. (" <> Text.take 200 why <> ")")
    attempt window = do
        let file = here.cache </> "window.log"
        (_, out, _, process) <- withFile "/dev/null" ReadMode \nothing -> withFile file WriteMode \log' -> createProcess (proc window arguments){std_in = UseHandle nothing, std_out = CreatePipe, std_err = UseHandle log'}
        told <- maybe (pure (Left (userError ""))) (tryIOError . hGetLine) out
        case told of
            Right _ -> pure (Right ())
            Left _ -> waitForProcess process >> Left . Text.strip <$> Text.readFile file

-- | Shows how far something is, over what it showed before.
coming :: Text -> Arrived -> IO ()
coming what arrived = Text.putStr ("\r" <> what <> ": " <> described arrived <> " ") >> hFlush stdout
