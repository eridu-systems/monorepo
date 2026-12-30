-- | What a kind of window has to be able to do, and all that is made of that.
module Merkavah.Computer.Surface (
    Doing,
    Surface (..),
    Grip (..),
    Pointer (..),
    perform,
    clicking,
    settled,
    say,
) where

import Control.Concurrent qualified as Concurrent
import Control.Monad qualified as Monad
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT, except, runExceptT, throwE)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Clock (getMonotonicTime)
import Merkavah.Computer (Act (..), Place (..))
import Merkavah.Computer.Keys (Key (..), Modifier (..), Stroke (..), strokes)
import Merkavah.Computer.Words (Thing (..), Wanted (..), named, written)

-- | What can fail with a reason that an agent reads.
type Doing = ExceptT Text IO

data Surface = Surface
    { heading :: Doing Text
    -- ^ The window's title, and its address if it has one.
    , things :: Doing (Thing Grip)
    , picture :: Doing ByteString
    , pointer :: (Int, Int) -> Pointer -> Doing ()
    , stroke :: Stroke -> Doing ()
    , go :: Text -> Doing ()
    , settling :: Doing () -> Doing ()
    -- ^ Does it, and waits until what it led to is there.
    , close :: Doing ()
    }

-- | How a thing is acted on.
data Grip = Grip
    { point :: Doing (Maybe (Int, Int))
    -- ^ A pixel of it that nothing covers, scrolled to.
    , click :: Doing ()
    , fill :: Text -> Doing ()
    -- ^ Puts the text in it in place of what it has.
    }

data Pointer = Moved | Dragged | Pressed | Released | Wheeled Int
    deriving (Eq, Show)

-- | Does it, given what the window said when it was last asked.
perform :: Surface -> Text -> Act -> Doing ()
perform surface before = \case
    Click (At x y) -> clicking surface (x, y)
    Click (Called name) -> find Anything name >>= (.click)
    Fill (At x y) text -> do
        clicking surface (x, y)
        surface.stroke (Stroke [Ctrl] (Character 'a'))
        if Text.null text then surface.stroke (Stroke [] BackSpace) else mapM_ (surface.stroke . Stroke [] . Character) (Text.unpack text)
    Fill (Called name) text -> do
        grip <- find ToWriteIn name
        grip.fill text
    Press keys -> except (strokes keys) >>= mapM_ surface.stroke
    Scroll place amount -> do
        middle <- pixel place
        surface.pointer middle Moved
        surface.pointer middle (Wheeled amount)
    Drag from to -> do
        start@(startX, startY) <- pixel from
        end@(endX, endY) <- pixel to
        surface.pointer start Moved
        surface.pointer start Pressed
        -- A page takes one jump for no drag.
        Monad.forM_ [1 .. 10] \step -> surface.pointer (startX + (endX - startX) * step `div` 10, startY + (endY - startY) * step `div` 10) Dragged
        surface.pointer end Released
    Go address -> surface.go address
    Wait -> liftIO getMonotonicTime >>= waited
  where
    waited start = do
        now <- say surface
        time <- liftIO getMonotonicTime
        Monad.when (now == before && time - start < 10) (liftIO (Concurrent.threadDelay 200_000) >> waited start)
    find wanted name = (.grip) <$> (surface.things >>= except . named wanted name)
    pixel = \case
        At x y -> pure (x, y)
        Called name -> find Anything name >>= (.point) >>= maybe (throwE ("\"" <> name <> "\" is covered, or not drawn")) pure

clicking :: Surface -> (Int, Int) -> Doing ()
clicking surface place = mapM_ (surface.pointer place) [Moved, Pressed, Released]

-- | Waits until two looks in a row are the same and nothing is on its way, or for 3 seconds without another look, or for 15.
settled :: Surface -> Doing Bool -> Doing ()
settled surface busy = liftIO getMonotonicTime >>= \start -> go start start Nothing
  where
    go start since seen = do
        liftIO (Concurrent.threadDelay 200_000)
        look <- liftIO (runExceptT (say surface))
        waiting <- busy
        time <- liftIO getMonotonicTime
        let same = Just look == seen
            since' = if same then since else time
        Monad.unless (same && not waiting || time - since' > 3 || time - start > 15) (go start since' (Just look))

-- | What the window says, under its heading.
say :: Surface -> Doing Text
say surface = do
    heading <- surface.heading
    text <- written <$> surface.things
    pure (heading <> "\n" <> if Text.null text then "(nothing here has words: `look` shows it)\n" else text)
