-- | The system clipboard.
module Hekhal.Clipboard (
    copy,
) where

import Data.Text (Text)
import Hekhal.Internal.Clipboard (clipboardOf, feed)
import Hekhal.Internal.Message qualified as Message
import Hekhal.Internal.Terminal.Window (environmentOfWindow)

-- | Puts the text on the clipboard of the desktop, Wayland or X11, that the window of the calling statement or `REPL.inSession` is on, or says why it couldn't.
copy :: Text -> IO (Either Text ())
copy text = environmentOfWindow >>= \environment -> maybe (pure (Left Message.noClipboard)) (feed environment text) (clipboardOf environment)
