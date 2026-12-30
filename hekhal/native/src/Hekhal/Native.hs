-- | Hekhal's windows: SDL's, drawn with the glyphs of FreeType, and read to screen readers by AccessKit.
module Hekhal.Native (
    hekhal,
    tried,
    withWindow,
) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, flushTQueue, newTQueueIO, readTQueue, tryReadTQueue, writeTQueue)
import Control.Exception (SomeException, evaluate, throwIO, try)
import Control.Monad (when)
import Data.Foldable (for_, traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Text (Text)
import Dub.Key (Key (..), Modifier (..))
import GHC.Clock (getMonotonicTime)
import Hekhal.App (Config, runApp)
import Hekhal.Internal.Kept qualified as Kept
import Hekhal.Internal.Look (Look (dries, fonts))
import Hekhal.Internal.Moving (Moving (pointer))
import Hekhal.Internal.Moving qualified as Moving
import Hekhal.Internal.Native (Input (..), Screen (..), Window (..))
import Hekhal.Internal.Pointer (Grip (..))
import Hekhal.Internal.Steps (forgetful)
import Hekhal.Native.Paint (Painter)
import Hekhal.Native.Paint qualified as Paint
import Hekhal.Native.Reader qualified as Reader
import Hekhal.Native.Window (Event (..))
import Hekhal.Native.Window qualified as Window
import Hekhal.Scene

-- | The program that a configuration makes, in a window, whose past is kept in the directory, if in any.
hekhal :: Maybe FilePath -> Look -> Config -> IO ()
hekhal directory look config = maybe ($ forgetful) Kept.withWindow directory \keeper -> withWindow (runApp keeper look config)

-- | The same, and afterwards what draws the window and how fast, for people.
tried :: Look -> Config -> IO Text
tried look config = snd <$> describing (runApp forgetful look config)

-- | What the window shows, whether that has yet to be drawn, and what moves as it was at a time, and for how long things have moved by then.
data Drawn = Drawn {screen :: Screen, isNew :: Bool, painter :: Painter, moving :: Moving, time, moved :: Double}

-- | Opens a window for a program. It is for the main thread alone, which goes on drawing what moves while the program, in a thread of its own, works out what comes next.
withWindow :: (Window -> IO result) -> IO result
withWindow = fmap fst . describing

describing :: (Window -> IO result) -> IO (result, Text)
describing program = do
    window <- Window.open "hekhal" 960 640
    last' <- newIORef Nothing
    stale <- newIORef True
    asked <- newTQueueIO
    -- a window is on the screen only once it has been drawn
    read' <- newIORef Nothing
    requested <- newTQueueIO
    reader <- Reader.open (readIORef read') (\inputs -> atomically (writeTQueue requested inputs) *> Window.wake window)
    let size = uncurry Sized <$> Window.size window
        next =
            readIORef last' >>= \case
                Nothing -> (\sized isDark -> Just [sized, isDark]) <$> size <*> (Dark <$> Window.dark)
                Just drawn -> do
                    events <- eventsAfter drawn
                    for_ [on | Told (Focused on) <- events] (Reader.focused reader)
                    -- the mouse's cursor is away while keys are used
                    let pointed = foldl' (\moving (grip, place) -> Moving.pointed drawn.screen.scene grip place moving)
                        hidden before after = isJust before.moving.pointer && isNothing after.moving.pointer
                    before <- readIORef last'
                    modifyIORef' last' (fmap (\now -> now{moving = pointed now.moving (mapMaybe pointing events)}))
                    after <- readIORef last'
                    when (or (hidden <$> before <*> after)) (traverse_ paint after)
                    let resized = Resized `elem` events
                        inputs = [input | Told input <- events, not (drawn.screen.typing && isCharacter input)]
                    when resized (writeIORef stale True)
                    others <- concat <$> atomically (flushTQueue requested)
                    if Closed `elem` events then pure Nothing else Just <$> if resized then (: inputs <> others) <$> size else pure (inputs <> others)
        paint drawn = Paint.paint drawn.painter window drawn.moving drawn.screen.scene
        -- until something comes, what moves is drawn as it goes on
        eventsAfter drawn
            | isAtRest drawn = (:) <$> Window.next window <*> Window.waiting window
            | otherwise =
                Window.waiting window >>= \case
                    [] -> frame drawn >>= eventsAfter
                    events -> pure events
        present screen = do
            before <- readIORef last'
            again <- readIORef stale
            _ <- evaluate (forced screen.scene)
            when (again || fmap (.screen) before /= Just screen) do
                painter <- case before of
                    Just drawn | drawn.screen.look.fonts == screen.look.fonts -> pure (Paint.repainting screen.look drawn.painter)
                    _ -> onMain (Paint.painter screen.look)
                there <- evaluate (Moving.forced (Moving.aimed screen.look.dries (if screen.typing then screen.scene.caret else Nothing) screen.leaf screen.scene (maybe Moving.still (.moving) before)))
                Paint.pouring painter window onMain there screen.scene
                -- the program goes on while it is drawn
                atomically $
                    writeTQueue asked $
                        Nothing <$ do
                            when (fmap (.screen.title) before /= Just screen.title) (Window.titled window screen.title)
                            when (fmap (.screen.typing) before /= Just screen.typing) (Window.typing window screen.typing)
                            now <- fmap . onward <$> getMonotonicTime <*> readIORef last'
                            time <- getMonotonicTime
                            let moved = maybe 0 (.moved) now
                                drawn = Drawn{screen, isNew = True, painter, moving = maybe there (\it -> Moving.overtaken screen.scene (moved - maybe 0 (.moved) before) it.moving there) now, time, moved}
                            writeIORef last' (Just drawn)
                            writeIORef stale False
                            for_ (caretPlace screen.scene) \area -> Window.typingAt window area.left area.top area.width area.height
        onMain :: IO answer -> IO answer
        onMain action = do
            answer <- newEmptyMVar
            atomically (writeTQueue asked (Nothing <$ (action >>= putMVar answer)))
            takeMVar answer
        -- does what it is asked for until the program has ended, and draws what moves in between
        serve =
            readIORef last' >>= \case
                Just drawn | not (isAtRest drawn) -> atomically (tryReadTQueue asked) >>= maybe (frame drawn *> serve) answered
                _ -> atomically (readTQueue asked) >>= answered
        answered action = action >>= maybe serve pure
        frame drawn = do
            time <- getMonotonicTime
            let later = (onward time drawn){isNew = False}
            writeIORef last' (Just later)
            paint later
            when drawn.isNew (writeIORef read' (Just (drawn.painter.fonts, drawn.screen)) *> Reader.update reader)
            pure later
    _ <- forkIO (try (program Window{next = onMain next, wake = Window.wake window, present, copy = onMain . Window.copy window, browse = onMain . Window.browse window}) >>= atomically . writeTQueue asked . pure . Just)
    result <- serve >>= either (throwIO @SomeException) pure
    (result,) <$> Window.described window
  where
    isAtRest drawn = not drawn.isNew && Moving.resting drawn.moving
    -- a window that wasn't drawn for a while goes on where it was
    onward time drawn = let seconds = min (1 / 30) (time - drawn.time) in drawn{moving = Moving.advanced seconds drawn.moving, time, moved = drawn.moved + seconds}
    pointing = \case
        Pointed place -> Just (Loose, place)
        Told (Clicked left top) -> Just (Loose, Just (left, top))
        Told (Dragged left top) -> Just (Held, Just (left, top))
        Told (Tapped left top) -> Just (Loose, Just (left, top))
        Told (Pressed _ key _) | notModifier key -> Just (Loose, Nothing)
        _ -> Nothing
    notModifier = \case
        KModifier _ -> False
        _ -> True
    -- while text is typed, its characters come as text
    isCharacter = \case
        Pressed _ (KChar _) modifiers -> all (== MShift) modifiers
        _ -> False

-- | The line the caret is in.
caretPlace :: Scene -> Maybe Rectangle
caretPlace scene = do
    caret <- scene.caret
    pane <- Map.lookup caret.pane scene.panes
    Map.lookup caret.item pane.items >>= \case
        Line{place} -> Just (inWindow pane place)
        _ -> Nothing
