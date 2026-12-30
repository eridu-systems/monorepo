-- | A test that no key, nor what the mouse does, keeps an app busy: all sorts of them at a log with a row to type in, in windows of all sizes, each of which has a time to be done in. What moves comes to rest after them.
module TypingSpec (tests) where

import Control.Concurrent.Async (poll, withAsync)
import Control.Concurrent.STM
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (when)
import Data.Aeson (FromJSON, ToJSON)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (TimeOfDay (..))
import Dub.Key (Key (..), Modifier (..))
import GHC.Generics (Generic)
import Hekhal.App hiding (window)
import Hekhal.App qualified as App
import Hekhal.Clock (Clock (..))
import Hekhal.Internal.Look (Look (dries), light)
import Hekhal.Internal.Mercury (Layer (..), layers)
import Hekhal.Internal.Moving (Moving (..), advanced, aimed, pointed, resting, still)
import Hekhal.Internal.Native (Input (Clicked, Dragged, Sized, Typed, Wheel), Phase (..), Screen (..), Window (..))
import Hekhal.Internal.Native qualified as Native
import Hekhal.Internal.Pointer qualified as Pointer
import Hekhal.Internal.Slosh (bodies)
import Hekhal.Internal.Steps (forgetful)
import Hekhal.LogRow (logRow)
import Hekhal.Scene (Scene (..))
import Hekhal.Widget (Checkbox (..), Editable (..), Flow (..), Here (..), List (..), Place, Row (..), Some (..), Stack (..), Widget, Words (..), action, each, markdown, ($=), ($~))
import Hekhal.Widget qualified as Widget
import System.Timeout (timeout)
import Test.QuickCheck qualified as QuickCheck
import Test.Tasty qualified as Tasty
import Test.Tasty.QuickCheck qualified as Tasty.QuickCheck

-- | What is done at the window. A character is a key, or text while text is typed.
data Act = Character Char | Held Phase Key [Modifier] | Said Text | Mouse Input | Pointed Double Double | Resized Double Double
    deriving (Eq, Show)

tests :: FilePath -> Tasty.TestTree
tests fonts =
    Tasty.testGroup
        "Typing"
        [ Tasty.QuickCheck.testProperty "whatever is typed, each key is soon done, and what moves comes to rest" $
            QuickCheck.forAllShrink (QuickCheck.listOf entry) (QuickCheck.shrinkList (const [])) \said ->
                QuickCheck.forAllShrink (QuickCheck.listOf act) (QuickCheck.shrinkList (const [])) \acts ->
                    QuickCheck.ioProperty (maybe (QuickCheck.property True) (`QuickCheck.counterexample` False) <$> trouble fonts said acts)
        ]
  where
    act =
        QuickCheck.frequency
            [ (12, Character <$> QuickCheck.elements "hjklwWeE0$^,gG;:.cxXCvVzZsSJiaIAoOdfFtT%123 qkcc")
            , (3, Said <$> QuickCheck.elements texts)
            , (3, Held Press <$> QuickCheck.elements [KEnter, KEsc, KBS, KTab, KBackTab, KLeft, KRight, KUp, KDown, KHome, KEnd, KDel, KPageUp, KPageDown] <*> pure [])
            , (2, Held Press . KChar <$> QuickCheck.elements "jkeydufbhhhl" <*> pure [MCtrl])
            , (2, Held Press . KChar <$> QuickCheck.elements "hjklweWEia,;" <*> pure [MAlt])
            , (1, QuickCheck.elements [Held Press KEnter [MAlt], Held Repeat (KChar 'd') [], Held Release (KChar 'd') [], Held Repeat (KChar 'j') []])
            , (1, QuickCheck.oneof [Mouse <$> (Clicked <$> place <*> place), Mouse <$> (Dragged <$> place <*> place), Mouse <$> (Wheel <$> place <*> place <*> QuickCheck.choose (-200, 200)), Pointed <$> place <*> place])
            , (1, Resized <$> QuickCheck.elements [0, 1, 20, 90, 300, 960, 2560] <*> QuickCheck.elements [0, 1, 20, 90, 300, 640, 1400])
            ]
    place = QuickCheck.choose (-10, 700)
    texts = ["", " ", "a", "two words", "漢字🙂", "e\x301\x301", "👩\x200d👩\x200d👧", "\x301", "(a [b] {c})", "https://example.com/a/b?c=d", "\xAD\x200b\t", "\n", "\n\n", "עברית", Text.replicate 60 "w", Text.unwords (replicate 15 "word")]
    entry = Entry <$> QuickCheck.elements ["", "You", "a long name here"] <*> QuickCheck.elements (texts <> ["", "- one\n- two\n\n> three", "| a | b |\n|---|---|\n| c | |", "```haskell\nx = 1\n\n```", "---"]) <*> pure False

-- | What goes wrong when all that is done at the window of a new app, if anything does.
trouble :: FilePath -> [Entry] -> [Act] -> IO (Maybe String)
trouble fonts said acts = do
    telling <- newTQueueIO
    idle <- newTVarIO False
    typed <- newTVarIO False
    moving <- newIORef (still, Scene Map.empty Nothing)
    let seen = readIORef moving >>= \(now, shown) -> evaluate (length (show (bodies now.slosh, map (.shapes) (snd (layers shown now.windows)), Pointer.shape <$> now.pointer)))
        window =
            Window
                { next = atomically (writeTVar idle True) >> atomically (Just . pure <$> readTQueue telling <* writeTVar idle False)
                , wake = atomically (writeTQueue telling (Native.Focused True))
                , present = \screen -> do
                    _ <- evaluate (length (show screen.scene))
                    modifyIORef' moving \(now, _) -> (advanced (1 / 60) (aimed screen.look.dries (if screen.typing then screen.scene.caret else Nothing) screen.leaf screen.scene now), screen.scene)
                    _ <- seen
                    atomically (writeTVar typed screen.typing)
                , copy = \_ -> pure ()
                , browse = \_ -> pure False
                }
        give input = atomically (writeTQueue telling input)
        perform = \case
            Character character -> readTVarIO typed >>= \text -> give (if text then Typed (Text.singleton character) else Native.Pressed Press (KChar character) [])
            Held phase key' modifiers -> give (Native.Pressed phase key' modifiers)
            Said text -> readTVarIO typed >>= \typing' -> when typing' (give (Typed text))
            Mouse input -> give input
            Pointed left top -> modifyIORef' moving \(now, shown) -> (pointed shown Pointer.Loose (Just (left, top)) now, shown)
            Resized width height -> give (Sized width height)
        rest = \case
            0 -> pure False
            left -> readIORef moving >>= \(now, _) -> if resting now then pure True else modifyIORef' moving (\(before, shown) -> (advanced (1 / 60) before, shown)) >> seen >> rest (left - 1 :: Int)
    withAsync (runApp forgetful (light fonts) (config said) window) \app -> do
        let done = atomically (readTVar idle >>= check >> isEmptyTQueue telling >>= check)
            go = \case
                [] -> (\calm -> if calm then Nothing else Just "it doesn't come to rest") <$> rest 600
                one : others ->
                    timeout 5_000_000 (perform one >> done) >>= \case
                        Just () -> go others
                        Nothing -> Just . maybe ("busy with " <> show one) (("ended by " <>) . show) <$> poll app
        try (go (Resized 600 400 : acts)) >>= either (\failure -> pure (Just (show (failure :: SomeException)))) pure

-- | What was said, by whom, and whether all of it is seen.
data Entry = Entry {who, text :: Text, isOpen :: Bool}
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

instance Widget (Place Entry) where
    shown entry = logRow (Words (Widget.now entry.who)) (Just (Clock (TimeOfDay 14 30 0))) (markdown (Widget.now entry.text) : [Some (Flow (Words "more", Checkbox entry.isOpen)) | Widget.now entry.isOpen])
    actions entry = action "open" [entry.isOpen $~ not]

data Talk = Talk {entries :: [Entry], draft :: Text}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Talk) where
    shown talk = Some (Log mempty mempty (each talk.entries, Writing talk))

newtype Writing = Writing (Place Talk)
    deriving (Eq)

instance Widget Writing where
    shown (Writing talk) = logRow "You" (Just (Clock (TimeOfDay 14 30 0))) (Editable talk.draft)
    actions (Writing talk) = action "send" [talk.entries $~ (<> [Entry "You" (Widget.now talk.draft) False]), talk.draft $= ""]

-- | What floats over the log, if it does.
data Floats = Floats {list, prompt :: Bool, query :: Text}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Floats) where
    shown floats = Some (Stack ([Some Here] <> [Some (Over (List (map Words ["one", "", "three"])) floats.list) | Widget.now floats.list] <> [Some (Over (Row (Words "find", Editable floats.query)) floats.prompt) | Widget.now floats.prompt]))
    actions floats = action "list" [floats.list $= True] <> action "prompt" [floats.prompt $= True]

data Over what = Over what (Place Bool)
    deriving (Eq)

instance (Widget what) => Widget (Over what) where
    shown (Over what _) = Some what
    actions (Over _ isOpen) = action "close" [isOpen $= False]

config :: [Entry] -> Config
config entries =
    defaultHekhal
        <> pages (\link -> if link == "log" then Just Page{start = Talk entries "", world = mempty} else Nothing)
        <> startAt "log"
        <> App.window Page{start = Floats False False "", world = mempty}
        <> key "<Spc>c" "list"
        <> key "<Spc>k" "prompt"
