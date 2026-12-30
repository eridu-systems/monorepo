-- | Runs an app in a terminal, with no library between: raw mode, our own screen to diff against, and each of the terminal's extensions the terminal has. It asks what the terminal has when it starts, and uses what is there:
--
-- * the kitty keyboard protocol, which reports releases and repeats and modifiers pressed by themselves;
-- * synchronized output, so that a frame is shown whole (a terminal without it ignores the request for it);
-- * the kitty graphics protocol and sixel, for the pictures a view places;
-- * the wheel of the mouse, in SGR's encoding.
module Hekhal.Terminal (
    Input (..),
    Capabilities (..),
    run,
    runOn,
) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.STM (TQueue, atomically, flushTQueue, newTQueueIO, readTQueue, writeTQueue)
import Control.Exception (bracket)
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder, byteString)
import Data.Foldable (fold)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import System.Timeout (timeout)

import Data.ByteString qualified as ByteString
import Data.Map.Strict qualified as Map

import Dub.Key (Key (..), Modifier (..))
import Hekhal.Internal.Terminal.Foreground qualified as Foreground
import Hekhal.Internal.Terminal.Input (Phase (..), Report (..), parse)
import Hekhal.Internal.Terminal.Link (Incoming (..), Link (..), withTTY)
import Hekhal.Terminal.Graphics (Protocol (..))
import Hekhal.Terminal.Graphics qualified as Graphics
import Hekhal.Terminal.Screen
import Hekhal.View

-- | What the app is told: keys, in presses, repeats while held and releases (the last two only from terminals with the kitty keyboard protocol), a wheel turned over a place of the screen: a column, a row, and by how many rows it scrolls, down if positive; the size of the terminal, which comes first, before anything is drawn, and again whenever it changes; and what the app's own threads give.
data Input event
    = Key Key [Modifier]
    | KeyRepeat Key [Modifier]
    | KeyRelease Key [Modifier]
    | Wheel Int Int Int
    | Resize Int Int
    | Custom event
    deriving (Functor, Foldable, Traversable)

-- | What the terminal turned out to have, which the app may use: whether the keyboard reports releases, and how pictures can be shown. Where they can't be, a picture's rows stay empty, so the app should leave pictures out of its text.
data Capabilities = Capabilities
    { releases :: Bool
    , synchronized :: Bool
    , graphics :: Maybe Protocol
    , colors :: Colors
    }

data Arrival event = Reported Report | NewSize Int Int | Posted event | Restored | Closed

data Step event = Give (Input event) | Repaint | Stop

-- | Runs an app in the terminal this process is in. See 'runOn'.
run :: (Int -> Int -> model -> View path) -> (Input event -> model -> IO (Maybe model)) -> (Capabilities -> (event -> IO ()) -> IO model) -> IO ()
run view update start = withTTY \link -> runOn link view update start

-- | Draws what the view says of the model after the inputs that have come, and gives each input to the app, which ends with nothing. The app starts knowing what the terminal has, with a way to give inputs of its own, from threads of its own. Its first input is a 'Resize', the only way it learns the size.
runOn :: Link -> (Int -> Int -> model -> View path) -> (Input event -> model -> IO (Maybe model)) -> (Capabilities -> (event -> IO ()) -> IO model) -> IO ()
runOn link view update start = do
    arrivals <- newTQueueIO
    bracket (forkIO (readInputs link.receive arrivals)) killThread \_ -> do
        capabilities <- detect link arrivals
        model <- start capabilities (atomically . writeTQueue arrivals . Posted)
        let (width, height) = link.size
        loop capabilities arrivals nothingDrawn width height model [Give (Resize width height)]
  where
    loop capabilities arrivals drawn width height model = \case
        [] -> do
            drawn' <- Foreground.unlessPassing link nothingDrawn (draw link capabilities drawn width height (view width height model))
            next <- atomically (readTQueue arrivals >>= \first -> (first :) <$> flushTQueue arrivals)
            loop capabilities arrivals drawn' width height model (concatMap (inputsOf width height) next)
        Stop : _ -> pure ()
        Repaint : rest -> do
            when capabilities.releases (link.send "\ESC[>27u")
            loop capabilities arrivals nothingDrawn width height model rest
        Give input : rest ->
            let (width', height') = case input of
                    Resize w h -> (w, h)
                    _ -> (width, height)
             in update input model >>= maybe (pure ()) (\model' -> loop capabilities arrivals drawn width' height' model' rest)
    inputsOf _ _ = \case
        Reported report -> Give <$> inputOf report
        NewSize w h -> [Give (Resize w h)]
        Posted event -> [Give (Custom event)]
        Restored -> [Repaint]
        Closed -> [Stop]

nothingDrawn :: Drawn
nothingDrawn = Drawn Nothing Nothing thinCursor [] Map.empty

data Drawn = Drawn {screen :: !(Maybe Screen), cursor :: !(Maybe (Int, Int)), cursorLook :: !CursorLook, placed :: ![(Text, [Rectangle])], sent :: !(Map Text Int)}

draw :: Link -> Capabilities -> Drawn -> Int -> Int -> View path -> IO Drawn
draw link capabilities drawn width height shown = do
    let screen = compose width height shown.layers
        text = transition capabilities.colors drawn.screen drawn.cursor drawn.cursorLook screen shown.cursor shown.cursorLook
        (pictures, placed, sent) = maybe (mempty, drawn.placed, drawn.sent) (\protocol -> pictureUpdate protocol (isJust text) drawn shown.images) capabilities.graphics
    link.send (fold text <> pictures)
    pure (Drawn (Just screen) shown.cursor shown.cursorLook placed sent)

pictureUpdate :: Protocol -> Bool -> Drawn -> [Placement] -> (Builder, [(Text, [Rectangle])], Map Text Int)
pictureUpdate protocol textChanged drawn placements = (output, wanted, sent')
  where
    wanted = [(p.name, Graphics.visibleParts p) | p <- placements]
    fresh = [p | p <- placements, Map.notMember p.name drawn.sent]
    sent' = foldl (\ids p -> Map.insert p.name (Map.size ids + 1) ids) drawn.sent fresh
    numberOf p = Map.findWithDefault 0 p.name sent'
    moved = wanted /= drawn.placed || not (null fresh) || (protocol == Sixel && textChanged && not (null placements))
    output
        | not moved = mempty
        | otherwise = foldMap (Graphics.hide protocol) [n | (name, _) <- drawn.placed, Just n <- [Map.lookup name drawn.sent]] <> foldMap (\p -> Graphics.transmit protocol (numberOf p) p.picture) fresh <> foldMap (\p -> Graphics.put protocol (numberOf p) p) placements

readInputs :: IO Incoming -> TQueue (Arrival event) -> IO ()
readInputs receive arrivals = go ByteString.empty
  where
    go pending =
        receive >>= \case
            Bytes chunk -> settle (pending <> chunk)
            Resized width height -> atomically (writeTQueue arrivals (NewSize width height)) >> go pending
            Returned -> atomically (writeTQueue arrivals Restored) >> go pending
            Hangup -> atomically (writeTQueue arrivals Closed)
    settle bytes = do
        let (reports, rest) = parse bytes
        mapM_ (atomically . writeTQueue arrivals . Reported) reports
        if rest == "\ESC"
            then
                timeout 30_000 receive >>= \case
                    Nothing -> atomically (writeTQueue arrivals (Reported (KeyReport Press KEsc []))) >> go ByteString.empty
                    Just (Bytes more) -> settle (rest <> more)
                    Just (Resized width height) -> atomically (writeTQueue arrivals (NewSize width height)) >> settle rest
                    Just Returned -> atomically (writeTQueue arrivals Restored) >> settle rest
                    Just Hangup -> atomically (writeTQueue arrivals Closed)
            else go rest

inputOf :: Report -> [Input event]
inputOf = \case
    KeyReport Press (KModifier _) _ -> []
    KeyReport Press key modifiers -> [Key key modifiers]
    KeyReport Repeat key modifiers -> [KeyRepeat key modifiers]
    KeyReport Release key modifiers -> [KeyRelease key modifiers]
    WheelReport column row rows -> [Wheel column row rows]
    _ -> []

detect :: Link -> TQueue (Arrival event) -> IO Capabilities
detect link arrivals = do
    link.send (byteString queries)
    answers <- fromMaybe [] <$> timeout 1_000_000 (collect [])
    let reported = [r | Reported r <- answers]
        keyboard = not (null [() | KeyboardFlags _ <- reported])
        attributes = concat [a | Attributes a <- reported]
        capabilities =
            Capabilities
                { releases = keyboard
                , synchronized = or [on | SynchronizedOutput on <- reported]
                , graphics = if or [ok | GraphicsReply ok <- reported] then Just Kitty else if 4 `elem` attributes then Just Sixel else Nothing
                , colors = if link.trueColor then TrueColor else Palette256
                }
    when keyboard (link.send "\ESC[>27u")
    mapM_ (atomically . writeTQueue arrivals) [arrival | arrival <- answers, not (isAnswer arrival)]
    pure capabilities
  where
    queries = "\ESC[?u\ESC[?2026$p\ESC_Gi=31,s=1,v=1,a=q,t=d,f=24;AAAA\ESC\\\ESC[c" :: ByteString
    collect found = do
        arrival <- atomically (readTQueue arrivals)
        case arrival of
            Reported (Attributes _) -> pure (reverse (arrival : found))
            Closed -> pure (reverse (arrival : found))
            _ -> collect (arrival : found)
    isAnswer = \case
        Reported (KeyboardFlags _) -> True
        Reported (SynchronizedOutput _) -> True
        Reported (Attributes _) -> True
        Reported (GraphicsReply _) -> True
        _ -> False
