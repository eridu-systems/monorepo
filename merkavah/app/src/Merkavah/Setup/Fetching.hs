-- | The pieces of merkavah that come once the window is open.
module Merkavah.Setup.Fetching (Arrived (..), fetch, described) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import GHC.Generics (Generic)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (Handle, hGetLine)
import System.IO.Error (tryIOError)
import System.Process (CreateProcess (..), StdStream (..), proc, waitForProcess, withCreateProcess)
import Text.Read (readMaybe)

-- | So many bytes, of so many.
data Arrived = Arrived {bytes, whole :: Int}
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

described :: Arrived -> Text
described Arrived{bytes, whole} = Text.show (bytes `div` 1_000_000) <> " of " <> Text.show (whole `div` 1_000_000) <> " MB"

-- | Has a piece come if it isn't there, by `$MERKAVAH_FETCH`, and gives the action how far it is, or in the end why it didn't come. Called again, it goes on from there.
fetch :: String -> (Arrived -> IO ()) -> IO (Either Text ())
fetch piece arrived =
    lookupEnv "MERKAVAH_FETCH" >>= \case
        Nothing -> pure (Right ())
        Just program -> withCreateProcess (proc program [piece]){std_in = NoStream, std_out = CreatePipe, std_err = CreatePipe} \_ out err process -> do
            mapM_ following out
            why <- foldMap Text.hGetContents err
            (\exit -> if exit == ExitSuccess then Right () else Left (Text.strip why)) <$> waitForProcess process
  where
    following :: Handle -> IO ()
    following out =
        tryIOError (hGetLine out) >>= \case
            Left _ -> pure ()
            Right line -> do
                case map readMaybe (words line) of
                    [Just bytes, Just whole] -> arrived Arrived{bytes, whole}
                    _ -> pure ()
                following out
