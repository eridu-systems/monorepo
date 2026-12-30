-- | The monad that key bindings and configuration run in, and what its actions ask of the shell, which does them when the action has ended.
module Hekhal.Internal.Monad (
    HekhalM,
    Request (..),
    request,
    asked,
) where

import Control.Exception qualified as Exception
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Trans.Reader (ReaderT (..))
import Data.Dynamic (Dynamic)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as Text

import Hekhal.Keys (Keys)
import Hekhal.Page (Page, PageName)
import Hekhal.Text (Mode)

-- | What an action asks of the shell.
data Request
    = Bind Mode Keys (HekhalM ())
    | -- | Types the text into the window the cursor is in, as if its keys were pressed, bindings aside.
      Type Text
    | Open PageName
    | AddPage Page
    | -- | Gives every page the event, as `Posted`.
      Post Dynamic
    | OpenPrompt

-- | An action of the shell: key bindings, and what they do.
newtype HekhalM a = HekhalM (ReaderT (Request -> IO ()) IO a)
    deriving newtype (Functor, Applicative, Monad, MonadIO)

-- | The action that asks the shell for the request.
request :: Request -> HekhalM ()
request wanted = HekhalM (ReaderT (\ask -> ask wanted))

-- | Runs the action, for what it asked, in order, and why it ended early if it did.
asked :: HekhalM a -> IO ([Request], Maybe Text)
asked (HekhalM action) = do
    requests <- newIORef []
    outcome <- Exception.try @Exception.SomeException (runReaderT action (\ask -> modifyIORef requests (ask :)))
    (,either (Just . Text.pack . Exception.displayException) (const Nothing) outcome) . reverse <$> readIORef requests
