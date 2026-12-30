-- | A program in a native window, on the thread of the window's: each turn takes what has come, and draws the program once.
module Hekhal.Internal.Native (
    Window (..),
    Input (..),
    Phase (..),
    Screen (..),
    Leaf (..),
    Plane (..),
    Strip (..),
    run,
) where

import Control.Concurrent.STM (atomically, flushTQueue, newTQueueIO, writeTQueue)
import Control.Monad (foldM)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Dub.Key (Key, Modifier)
import Hekhal.Internal.Heard (Heard)
import Hekhal.Internal.Look (Look)
import Hekhal.Scene (Scene)

data Window = Window
    { next :: IO (Maybe [Input])
    -- ^ Waits until there is input or the window is woken, and gives nothing once it is closed. Its size comes first.
    , wake :: IO ()
    -- ^ From any thread.
    , present :: Screen -> IO ()
    , copy :: Text -> IO ()
    -- ^ To the clipboard.
    , browse :: Text -> IO Bool
    -- ^ Has the desktop open an address, if it can.
    }

data Input
    = -- | The size of the window, in the units of scenes: at first, and whenever it changes.
      Sized Double Double
    | Pressed Phase Key [Modifier]
    | Typed Text
    | -- | What another program copied.
      Pasted Text
    | -- | What an input method has so far, which the text it commits or an empty one replaces.
      Composing Text
    | -- | The wheel over a place, by how far it scrolls, down if positive.
      Wheel {left :: Double, top :: Double, by :: Double}
    | -- | The mouse's button goes down at a place.
      Clicked {left :: Double, top :: Double}
    | -- | The mouse's button goes up where it went down.
      Tapped {left :: Double, top :: Double}
    | -- | The mouse goes to a place while its button is down.
      Dragged {left :: Double, top :: Double}
    | -- | Another program puts a text in place of the one to edit at a place.
      Filled {left :: Double, top :: Double, text :: Text}
    | Focused Bool
    | -- | Whether the desktop is dark: at first, and whenever it changes.
      Dark Bool
    deriving (Eq, Show)

data Phase = Press | Repeat | Release
    deriving (Eq, Show)

-- | What is to be seen of a program, with what each of its panes says, and whether keys are text, which input methods then compose, or commands.
data Screen = Screen {look :: Look, title :: Text, scene :: Scene, leaf :: Leaf, typing :: Bool, heard :: Map Int [Heard]}
    deriving (Eq)

-- | Which page is seen, by the how many-th it is that the window is at, and how many times it and the pages in windows over it have said what they show, by the number of the pane that shows it. One that isn't loaded has nothing to show yet, but will soon.
data Leaf = Leaf {number :: Int, told :: Map Int Int, isLoaded :: Bool, plane :: Plane}
    deriving (Eq, Show)

-- | The branch that a page is, by its address, and where all are that lie beside each other, in the window or beyond its edges.
data Plane = Plane {branch :: Text, strips :: Map Text Strip}
    deriving (Eq, Show)

-- | How far to the right a branch is, how far down what it shares with the page's ends, and the panes that show it, if it is in the window.
data Strip = Strip {left, foot :: Double, panes :: Set Int}
    deriving (Eq, Show)

-- | Runs a program until its update gives nothing or the window is closed. Its threads give it events by the function it starts with. The window's inputs of a turn come before them, so that the program knows its size first.
run :: Window -> ((event -> IO ()) -> IO model) -> (Either event Input -> model -> IO (Maybe model)) -> (model -> Screen) -> IO ()
run window start update screenOf = do
    events <- newTQueueIO
    let go model =
            window.next >>= \case
                Nothing -> pure ()
                Just inputs -> do
                    posted <- atomically (flushTQueue events)
                    foldM (\now input -> maybe (pure Nothing) (update input) now) (Just model) (map Right inputs <> map Left posted) >>= \case
                        Nothing -> pure ()
                        Just after -> window.present (screenOf after) >> go after
    start (\event -> atomically (writeTQueue events event) >> window.wake) >>= go
