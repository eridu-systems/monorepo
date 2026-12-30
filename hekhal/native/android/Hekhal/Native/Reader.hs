-- | Nothing is read yet by TalkBack, the screen reader of phones, which needs AccessKit's adapter for Android.
module Hekhal.Native.Reader (
    Reader,
    open,
    update,
    focused,
) where

import Hekhal.Internal.Native (Input, Screen)
import Hekhal.Internal.Shape (Fonts)

data Reader = Reader

open :: IO (Maybe (Fonts, Screen)) -> ([Input] -> IO ()) -> IO Reader
open _ _ = pure Reader

update :: Reader -> IO ()
update Reader = pure ()

focused :: Reader -> Bool -> IO ()
focused Reader _ = pure ()
