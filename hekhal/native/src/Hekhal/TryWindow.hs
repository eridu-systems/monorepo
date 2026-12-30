-- | A page to try a window with, on a machine that nobody has tried it on.
module Hekhal.TryWindow (
    tryWindow,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Hekhal.App
import Hekhal.LogRow (logRow)
import Hekhal.Widget

tryWindow :: Config
tryWindow = pages (\link -> if link == "try this window" then Just Page{start = Try "", world = mempty} else Nothing) <> startAt "try this window"

newtype Try = Try {typed :: Text}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Try) where
    shown page = Some (List (map markdown instructions, [logRow "you" Nothing (Editable page.typed)], [Words ("Line " <> Text.show number <> ", for there to be something to scroll.") | number <- [1 .. 100 :: Int]]))

instructions :: [Text]
instructions =
    [ "# Try this window\n\n1. **Is it sharp?** Look at these letters: *Office, fjord, naïve*, `il1 O0 {}`. Make the window larger and smaller."
    , "2. **Does it feel slow?** Press `i` and type a few lines below. Press `Esc`, and hold `j` and `k` to go down and up. Turn the mouse's wheel."
    , "3. **Does copying work, both ways?** Put the cursor on a line, press `C`, and paste it in another program. Copy something there, come back, and press `Ctrl+V`."
    , "Then close the window, and the terminal asks what you saw."
    ]
