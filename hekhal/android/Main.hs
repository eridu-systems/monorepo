-- | hekhal on a phone: a page of text that opens a window over it, and how long its frames take.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (forever)
import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (TimeOfDay (..))
import Foreign (Ptr, allocaArray, peekArray)
import Foreign.C (CDouble (..))
import GHC.Generics (Generic)
import Hekhal
import Hekhal.Clock (Clock (..))
import Hekhal.LogRow (logRow)
import Hekhal.Replumb (replumb)
import Hekhal.Replumb.Talk (ownIdentity)
import Hekhal.Switcher (switching)
import Hekhal.Widget
import Numeric (showFFloat)

main :: IO ()
main = hekhal (defaultHekhal <> replumb <> pages (\link -> if link == "phone" then Just phone else Nothing) <> switching [("<Spc>p", "phone"), ("<Spc>h", "servers")] <> startAt "phone")

-- | The frames are how many there were in motion, and between them and of the work for one the median and the time that 95% are under, in ms.
data Phone = Phone {identity, draft :: Text, said :: [Text], isOpen :: Bool, frames :: [Double]}
    deriving (Eq, Generic, ToJSON, FromJSON)

phone :: Page
phone =
    Page
        { start = Phone{identity = "", draft = "", said = [], isOpen = False, frames = []}
        , world = \here -> do
            identity <- ownIdentity
            here.change \page -> page.identity $= identity
            forever do
                frames <- allocaArray 5 \told -> hekhal_frames told >> peekArray 5 told
                here.change \page -> page.frames $= map realToFrac frames
                threadDelay 1_000_000
        }

instance Widget (Place Phone) where
    shown page = Some (Stack (Some (List (introduction, map row (zip [0 .. 199] (cycle rows)), [logRow "me" Nothing (Words line) | line <- now page.said], Writing page)) : [Some (Frames page) | now page.isOpen]))
      where
        introduction =
            [ markdown "# hekhal, natively\n\nThis is **the same renderer** as on the desktops: *SDL's*, over Vulkan, with letters by HarfBuzz and FreeType, and what is liquid by one shader. Office, fjord, naïve, ⠋⠙⠹ and `code`."
            , Some (Flow (Button "Open a window" [page.isOpen $= True], Words "of mercury, which says how long the frames take, or", Button "write" [write], Words "."))
            , Some (Words ("To servers, this phone is " <> now page.identity <> "."))
            , markdown "```haskell\nmain :: IO ()\nmain = hekhal (defaultHekhal <> replumb)\n```"
            ]
        row :: (Int, (Words, Text)) -> Some
        row (number, (who, line)) = logRow who (Just (Clock (TimeOfDay (9 + number `div` 60) (number `mod` 60) 0))) (Words (Text.show number <> ": " <> line))
        rows =
            [ ("alice", "Rows of a log, for there to be something to scroll. They are laid out as they come into sight.")
            , ("dafin", "What is in sight is drawn anew for each frame.")
            , ("ninshubur", "This one is long enough to go over several rows on a narrow screen, so that its words break and hyphenate as they do elsewhere, which takes the longest of what is done for a page.")
            ]

newtype Writing = Writing (Place Phone)
    deriving (Eq)

instance Widget Writing where
    shown (Writing page) = logRow "me" Nothing (Source page.draft)
    actions (Writing page) = action "send" [page.said $~ (<> [now page.draft]), page.draft $= ""]

newtype Frames = Frames (Place Phone)
    deriving (Eq)

instance Widget Frames where
    shown (Frames page) = markdown case now page.frames of
        [count, between, slowBetween, work, slowWork] ->
            Text.unlines
                [ "**" <> Text.show (round count :: Int) <> " frames** in motion"
                , ""
                , "| | median | 95% |"
                , "|---|---|---|"
                , "| between | " <> milliseconds between <> " | " <> milliseconds slowBetween <> " |"
                , "| work | " <> milliseconds work <> " | " <> milliseconds slowWork <> " |"
                ]
        _ -> ""
      where
        milliseconds time = Text.pack (showFFloat (Just 1) time " ms")
    actions (Frames page) = action "close" [page.isOpen $= False]

foreign import ccall unsafe hekhal_frames :: Ptr CDouble -> IO ()
