-- | Tests of an app in a window, which here is the test.
module AppSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM
import Control.Exception (evaluate)
import Control.Monad (filterM, forM_, forever, unless, void)
import Data.Aeson (FromJSON, ToJSON)
import Data.ByteString qualified as ByteString
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (TimeOfDay (..))
import Dub.Key (Key (..), Modifier (..))
import GHC.Generics (Generic)
import Hekhal.App hiding (window)
import Hekhal.App qualified as App
import Hekhal.Clock (Clock (..))
import Hekhal.Internal.Kept (withWindow)
import Hekhal.Internal.Look (Look (dries), dark, light)
import Hekhal.Internal.Native (Input (Dark, Focused, Pasted, Sized, Typed), Phase (..), Screen (..), Window (..))
import Hekhal.Internal.Native qualified as Native
import Hekhal.Internal.Steps (forgetful)
import Hekhal.LogRow (Folding (..), Unfolded, folding, logRow)
import Hekhal.Scene (Frame (..), Item (..), Pane (..), Rectangle (..), Run (..), Scene (..), written)
import Hekhal.Scene qualified as Scene
import Hekhal.Widget (Button (..), Checkbox (..), Column (..), Editable (..), Flow (..), Here (..), List (..), Place, Row (..), Share (..), Some (..), Stack (..), Widget, Words (..), action, asked, lanes, markdown, ($=), ($~))
import Hekhal.Widget qualified as Widget
import Kushim (Mark (..))
import Kushim qualified
import System.Directory (doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | Names, one of which can be picked.
data Board = Board {names :: [Text], picked :: Text}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Board) where
    shown board = Some (List ([Card name board.picked | name <- Widget.now board.names], Words ("picked " <> Widget.now board.picked)))

newtype Unreadable = Unreadable Text
    deriving newtype (ToJSON, FromJSON)

data Card = Card Text (Place Text)
    deriving (Eq)

instance Widget Card where
    shown (Card name _) = Some (Words name)
    actions (Card name picked) = action "pick" [picked $= name] <> action "open" [follow ("card:" <> name)]
    name (Card name _) = Just name

-- | What floats over the page, if it does.
data Floats = Floats {menu, more :: Bool, picked :: Text}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Floats) where
    shown floats = Some (Stack (Some Here : [Some (Menu names at floats.picked) | (names, at) <- [(["three", "four"], floats.menu), (["five", "six"], floats.more)], Widget.now at]))
    actions floats = action "menu" [floats.menu $= True] <> action "more" [floats.more $= True] <> mconcat [action name [follow link] | (name, link) <- [("log", "log"), ("other", "branch:other"), ("sentence", "sentence"), ("slow", "slow"), ("web", "https://example.org"), ("long", "card:" <> Text.replicate 300 "→"), ("failing", "failing"), ("folded", "folded")]]

-- | Something folded, which is also a link.
newtype Folded = Folded {unfolded :: Unfolded}
    deriving stock (Eq, Generic)
    deriving anyclass (ToJSON, FromJSON)

instance Widget (Place Folded) where
    shown page = Some (Foldable' (folding page.unfolded "it"))

newtype Foldable' = Foldable' Folding
    deriving (Eq)

instance Widget Foldable' where
    shown (Foldable' it) = Some (List (Words "folded" : [Words "all of it" | it.isOpen]))
    actions (Foldable' it) = it.unfold <> action "pick" [follow "log"]

data Menu = Menu [Text] (Place Bool) (Place Text)
    deriving (Eq)

instance Widget Menu where
    shown (Menu names _ picked) = Some (List ([Card name picked | name <- names], Words ("floating " <> Widget.now picked)))
    actions (Menu _ isOpen _) = action "close" [isOpen $= False]

data Talk = Talk {said, coming :: [Text], draft :: Text, minute :: Int}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Talk) where
    shown talk = Some (Log mempty mempty (map markdown (Widget.now talk.said), Writing talk))
    actions talk = action "tick" [talk.coming $= ["a minute later"]] <> action "say" [write] <> action "visit" [follow "home", onto "two"]

newtype Writing = Writing (Place Talk)
    deriving (Eq)

instance Widget Writing where
    shown (Writing talk) = logRow "You" (Just (Clock (TimeOfDay 14 (30 + Widget.now talk.minute) 0))) (Editable talk.draft)
    actions (Writing talk) = action "send" [asked (talk.said $~ (<> [Widget.now talk.draft])), talk.draft $= ""]

data Sentence = Sentence {isTrue :: Bool, after :: Text}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Sentence) where
    shown it = Some [Some (Flow (Words "It is", Checkbox it.isTrue, Words "so")), markdown (Widget.now it.after)]

data Login = Login {user, password :: Text}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Login) where
    shown login = Some (List (Words "who", Editable login.user, Secret login.password))

-- | What was said on a branch, once that is known.
data Branch = Branch {told :: [Text], draft :: Text}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Branch) where
    shown branch = Some (Log mempty mempty (map Message (Widget.now branch.told), Editable branch.draft))
    actions _ = mconcat [action called [follow ("branch:" <> branch)] | (called, branch) <- [("short", "short"), ("longer", "long"), ("few", "few")]] <> action "none" [follow "branch:none", write]

-- | A branch of a log that forks, by its name.
data Limb = Limb {called :: Text, entries :: [Text], draft :: Text}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Limb) where
    shown limb = Some Log{answers = mempty, lanes = lanes (Widget.now limb.called) tree, parts = (map Remark (Widget.now limb.entries), logRow (Words "ann") Nothing (Editable limb.draft))}
      where
        tree = Widget.Branch "limb:main" [("m 3", Widget.Branch "limb:early" []), ("m 5", Widget.Branch "limb:late" [])]

-- | A log of what one button does, and what comes after that.
newtype Doors = Doors {isOpen :: Bool}
    deriving (Eq, Generic)
    deriving anyclass (ToJSON, FromJSON)

instance Widget (Place Doors) where
    shown doors
        | Widget.now doors.isOpen = Some (Row (Share 1 nothing, Share 4 (Some (List [Words "come in"])), Share 1 nothing))
        | otherwise = Some (Row (Share 1 nothing, Share 4 (Some (Column (Share 1 (Log mempty mempty (Words "a door", Flow [Button "Open" [doors.isOpen $= True]])), Share 2 nothing))), Share 1 nothing))
      where
        nothing = [] :: [Words]
    actions doors = if Widget.now doors.isOpen then mempty else action "send" [doors.isOpen $= True]

newtype Remark = Remark Text
    deriving (Eq)

instance Widget Remark where
    shown (Remark text) = logRow (Words "ann") Nothing (Words text)
    name (Remark text) = Just text

newtype Message = Message Text
    deriving (Eq)

instance Widget Message where
    shown (Message text) = Some (Words text)
    name (Message text) = Just text

tests :: FilePath -> Tasty.TestTree
tests fonts =
    Tasty.testGroup
        "App"
        [ HUnit.testCase "a key does what it is bound to, to what the cursor is on" $ running \say seen -> do
            mapM_ (say . press) ['j', 'p']
            seen (== ["one", "two", "picked two"])
        , HUnit.testCase "a page that is gone to takes the place of the one before, and h, l and q don't leave it" $ running \say seen -> do
            mapM_ (say . press) ['j', 'o']
            seen (== ["inside", "outside", "picked"])
            mapM_ (say . press) ['h', 'q', 'j', 'p']
            seen (== ["inside", "outside", "picked outside"])
        , HUnit.testCase "back in time is a step at a time, over pages and all, and on again the same way" $ running \say seen -> do
            mapM_ (say . press) ['j', 'p', 'o', 'j', 'p']
            seen (== ["inside", "outside", "picked outside"])
            mapM_ say [back, back, back]
            seen (== ["one", "two", "picked two"])
            mapM_ say [back, press 'p']
            seen (== ["one", "two", "picked two"])
            mapM_ say [back, back]
            say (press 'p')
            seen (== ["one", "two", "picked one"])
            mapM_ say [back, back, back, on, press 'p']
            seen (== ["one", "two", "picked one"])
        , HUnit.testCase "holding back runs to the first step and stays there, and on to the last" $ running \say seen -> do
            mapM_ (say . press) ['j', 'p', 'o', 'j', 'p']
            seen (elem "picked outside")
            mapM_ say (replicate 20 back)
            seen (== ["one", "two", "picked"])
            mapM_ say (replicate 20 on)
            seen (== ["inside", "outside", "picked outside"])
        , HUnit.testCase "H goes back to before the page was gone to, and L on to where the next one was" $ running \say seen -> do
            mapM_ (say . press) ['j', 'p', 'o', 'j', 'p', ' ', 'l', 'k']
            seen (elem "14:30")
            say (press 'H')
            seen (== ["inside", "outside", "picked outside"])
            say (press 'H')
            seen (== ["one", "two", "picked two"])
            -- there is none before it
            say (press 'H')
            say (press 'L')
            seen (== ["inside", "outside", "picked"])
            say on
            mapM_ (say . press) ['L', 'L']
            seen (elem "14:30")
            mapM_ say [press 'H', back, back, press 'p']
            seen (== ["inside", "outside", "picked inside"])
        , HUnit.testCase "a click is where the cursor stays, though what it was on last time comes only then" $ withSystemTempDirectory "states" \directory -> do
            isThere <- newTVarIO True
            let late = pages (\link -> if link == "late" then Just Page{start = Board ["one"] "", world = \here -> atomically (readTVar isThere >>= check) >> here.change (\now -> now.names $= ["one", "two"])} else Nothing) <> startAt "late"
                onLate test = windowedWith late directory \say saw -> test say \right -> saw \now -> if right (textsOf now) then Just () else Nothing
            onLate \say seen -> do
                seen (== ["one", "two", "picked"])
                mapM_ (say . press) ['j', 'p']
                seen (== ["one", "two", "picked two"])
            atomically (writeTVar isThere False)
            onLate \say seen -> do
                seen (elem "one")
                say (Native.Clicked 30 12)
                atomically (writeTVar isThere True)
                seen (elem "two")
                say (press 'p')
                seen (elem "picked one")
        , HUnit.testCase "a page that one opens again is as it was left, with the cursor too" $ running \say seen -> do
            mapM_ (say . press) ['o', 'j', 'p', ' ', 'l']
            seen (elem "14:30")
            mapM_ (say . press) [' ', 'v', 'o', 'p']
            seen (== ["inside", "outside", "picked inside"])
        , HUnit.testCase "a letter that was typed is a step, and z takes back all that was typed at once" $ running \say seen -> do
            mapM_ say [press ' ', press 'l', press 'i', Typed "a", Typed "b", Typed "c"]
            seen (elem "abc")
            say back
            seen (elem "ab")
            mapM_ say [on, Native.Pressed Press KEsc [], press 'A', Typed "d", Native.Pressed Press KEsc [], press 'k', press 'z']
            seen (elem "abc")
            say (press 'z')
            seen (\now -> notElem "abc" now && elem "You" now)
            mapM_ say [press 'Z', press 'Z']
            seen (elem "abcd")
        , HUnit.testCase "what was sent stays sent: back brings the words again, and on doesn't send them twice" $ running \say seen -> do
            mapM_ say [press ' ', press 'l', press 'i', Typed "to be", Native.Pressed Press KEsc [], Native.Pressed Press KEnter []]
            seen (== ["to be", "You", "14:30"])
            say back
            seen (== ["to be", "You", "14:30", "to be"])
            say on
            seen (== ["to be", "You", "14:30"])
        , HUnit.testCase "what the world told a page is no step" $ running \say seen -> do
            mapM_ (say . press) [' ', 'l', ' ', 't']
            seen (elem "a minute later")
            mapM_ say [press 'k', back, back]
            seen (elem "a minute later")
        , HUnit.testCase "what a page is at goes on while one is elsewhere, and begins once" $ running \say seen -> do
            mapM_ (say . press) [' ', 'n']
            seen (elem "begun once")
            mapM_ (say . press) [' ', 'l']
            seen (elem "14:30")
            mapM_ (say . press) [' ', 'n']
            seen (elem "begun once, and done")
        , HUnit.testCase "a page that is only passed on the way back begins nothing" $ withSystemTempDirectory "states" \directory -> do
            count <- newTVarIO (0 :: Int)
            let slow = pages \link -> if link == "slow" then Just Page{start = Sentence False "slow", world = \_ -> atomically (modifyTVar' count (+ 1))} else Nothing
                in' = windowedWith slow directory
                begun times = timeout 5_000_000 (atomically (readTVar count >>= check . (== times))) >>= (@?= Just ())
                shows' text now = if text `elem` textsOf now then Just () else Nothing
            in' \say saw -> do
                mapM_ (say . press) [' ', 'n']
                saw (shows' "slow")
                begun 1
                mapM_ (say . press) [' ', 'l']
                saw (shows' "14:30")
            in' \say saw -> do
                saw (shows' "14:30")
                mapM_ say [back, back, press 'p']
                saw (shows' "picked one")
                threadDelay 500_000
                begun 1
                mapM_ say [back, on]
                saw (shows' "picked one")
        , HUnit.testCase "a window is again where it was left, with what was typed and all its steps, when it is closed and when it was killed" $ withSystemTempDirectory "states" \directory -> do
            inWindow directory \say seen -> do
                mapM_ say [press 'j', press 'p', press ' ', press 'l', press 'i', Typed "to b"]
                seen (elem "to b")
            inWindow directory \say seen -> do
                seen (elem "to b")
                say (Typed "e")
                seen (elem "to be")
            inWindow directory \say seen -> do
                mapM_ say (back : replicate 3 back)
                seen (== ["one", "two", "picked two"])
            inWindow directory \say seen -> do
                seen (== ["one", "two", "picked two"])
                mapM_ say (replicate 9 on)
                seen (elem "to be")
        , HUnit.testCase "a second window begins at the first page, and has the past of the first" $ withSystemTempDirectory "states" \directory ->
            inWindow directory \say seen -> do
                mapM_ (say . press) ['j', 'o', 'p']
                seen (== ["inside", "outside", "picked inside"])
                threadDelay 1_500_000
                inWindow directory \say' seen' -> do
                    seen' (== ["one", "two", "picked"])
                    say' back
                    seen' (== ["inside", "outside", "picked inside"])
                    say' back
                    seen' (== ["inside", "outside", "picked"])
                seen (elem "picked inside")
        , HUnit.testCase "it has what the first went back to, while a page of that is busy" $ withSystemTempDirectory "states" \directory -> do
            let busy = pages \link -> if link == "slow" then Just Page{start = Sentence False "slow", world = \here -> forever (here.change (\now -> now.after $~ (<> ".")) >> threadDelay 100_000)} else Nothing
                shows' texts now = if textsOf now == texts then Just () else Nothing
            windowedWith busy directory \say saw -> do
                mapM_ (say . press) [' ', 'n']
                saw (\now -> if any ("slow." `Text.isInfixOf`) (textsOf now) then Just () else Nothing)
                mapM_ say [back, press 'j', press 'p']
                saw (shows' ["one", "two", "picked two"])
                say back
                saw (shows' ["one", "two", "picked"])
                threadDelay 2_500_000
                inWindow directory \_ seen' -> seen' (== ["one", "two", "picked"])
        , HUnit.testCase "a step after going back leaves what came after as a branch of its own" $ withSystemTempDirectory "states" \directory -> do
            inWindow directory \say seen -> do
                mapM_ say [press 'j', press 'p', back, back, press 'p']
                seen (== ["one", "two", "picked one"])
            branches <- Kushim.withLedger (directory </> "ledger.db") (`Kushim.transact` Kushim.marks)
            length [() | mark <- Map.keys branches, "/steps/" `Text.isInfixOf` mark.name] @?= 1
        , HUnit.testCase "a window of another version, which can't be read, is passed over and stays" $ withSystemTempDirectory "states" \directory -> do
            inWindow directory \say seen -> mapM_ (say . press) ['j', 'p'] >> seen (elem "picked two")
            let ledgerOf :: (Kushim.Ledger -> IO a) -> IO a
                ledgerOf = Kushim.withLedger (directory </> "ledger.db")
                other = Mark "3000/now"
            ledgerOf \ledger -> void (Kushim.transact ledger (Kushim.extend other Kushim.Event{kind = "now", header = mempty, body = "a later version"}))
            inWindow directory \_ seen -> seen (elem "picked two")
            ledgerOf (\ledger -> Kushim.transact ledger (Kushim.lookup other)) >>= (@?= True) . isJust
        , HUnit.testCase "what a page can't make sense of any more is begun anew" $ withSystemTempDirectory "states" \directory -> do
            inWindow directory \say seen -> mapM_ (say . press) ['p', ' ', 'l'] >> seen (elem "14:30")
            windowedWith (pages (\link -> if link == "home" then Just Page{start = Sentence False "other", world = mempty} else Nothing)) directory \say saw -> do
                saw \now -> if "14:30" `elem` textsOf now then Just () else Nothing
                mapM_ say (replicate 9 back)
                saw \now -> if "other" `elem` textsOf now then Just () else Nothing
        , HUnit.testCase "a new window that begins with writing takes the first keys as text" $ withSystemTempDirectory "states" \directory ->
            windowedWith (writing <> startAt "branch:few") directory \say saw -> do
                mapM_ (say . press) ['h', 'i']
                saw \now -> if "hi" `elem` textsOf now then Just () else Nothing
        , HUnit.testCase "l goes into what the cursor is on" $ running \say seen -> do
            mapM_ (say . press) ['j', 'l']
            seen (elem "inside")
        , HUnit.testCase "what two branches share stays where it is, whatever comes after it" $ withSystemTempDirectory "states" \directory -> windowed directory \say saw -> do
            let there text = round @_ @Int . maximum . downOf text
                goes link texts away height = do
                    mapM_ say link
                    after <- saw \now -> if all (`elem` textsOf now) texts && all (`notElem` textsOf now) away then Just now else Nothing
                    (there "shared 20" after, glasses after) @?= (height, 1)
                    pure after
            mapM_ (say . press) [' ', '1']
            _ <- saw \now -> if "other 30" `elem` textsOf now then Just () else Nothing
            mapM_ (say . press) (replicate 34 'k')
            height <- saw \now -> if "shared 16" `elem` textsOf now then Just (there "shared 20" now) else Nothing
            short <- goes (map press [' ', '2']) ["short 1", "short 3"] [] height
            there "short 1" short - height @?= height - there "shared 19" short
            _ <- goes [back] ["other 1"] [] height
            _ <- goes (map press [' ', '3']) ["long 1"] ["long 20"] height
            void (goes [back] ["other 1"] [] height)
        , HUnit.testCase "Enter does what a page says wherever the cursor is, from the start" $ withSystemTempDirectory "states" \directory -> windowedWith (startAt "doors" <> pages (\link -> if link == "doors" then Just Page{start = Doors False, world = mempty} else Nothing)) directory \say seen -> do
            _ <- seen (placeIn "a door")
            say (Native.Pressed Press KEnter [])
            void (seen (placeIn "come in"))
        , HUnit.testCase "l and h go across to the lanes of a log at the nearest split above, at the same height, and back" $ withSystemTempDirectory "states" \directory -> windowedWith limbs directory \say saw -> do
            start <- saw \now -> placeIn "m 3" now <* placeIn "m 6" now
            let on' letter text away = do
                    say (press letter)
                    now <- saw \now -> if cursorOn now == [text | text /= ""] && all (`notElem` textsOf now) away then Just now else Nothing
                    placeIn "m 3" now @?= Just start
            mapM_ (say . press) (replicate 3 'k')
            on' 'k' "m 6" ["late 1"]
            on' 'l' "late 1" ["m 6"]
            on' 'l' "early 3" ["m 4", "late 1"]
            -- to where it came from
            on' 'h' "late 1" ["early 1"]
            on' 'h' "m 6" ["late 1"]
            say (press 'k')
            on' 'k' "m 4" []
            on' 'l' "early 1" ["m 4"]
            on' 'h' "m 4" ["early 1"]
            on' 'k' "m 3" []
            on' 'l' "m 3" ["m 4"]
            on' 'h' "m 3" ["early 1"]
            -- from the text of a row it is to that text
            mapM_ say [Native.Pressed Press (KChar 'k') [MCtrl], press 'l']
            let level = saw \now -> listToMaybe [glass.left | pane <- Map.elems now.panes, Glass (glass : _) <- Map.elems pane.items, glass.left > 0]
            inner <- level
            on' 'l' "m 3" ["m 4"]
            level >>= (@?= inner)
            -- back it is from the first part of the row
            say (press 'h')
            on' 'h' "" ["early 1"]
            say (Native.Pressed Press (KChar 'j') [MCtrl])
            -- nothing parts from it so far up
            say (press 'k')
            on' 'l' "m 2" ["early 1"]
        , HUnit.testCase "a lane that there is room for is seen beside the page's, from where they part, and only what they share goes over" $ withSystemTempDirectory "states" \directory -> windowedWith limbs directory \say saw -> do
            say (Sized 1800 400)
            _ <- saw (placeIn "m 9")
            mapM_ (say . press) (replicate 4 'k')
            before <- saw \now -> if cursorOn now == ["m 6"] then sequence (Map.fromList [(text, placeIn text now) | text <- ["m 1", "m 5", "m 6", "late 1"]]) else Nothing
            let left' text places = fst (places Map.! text)
                down text places = snd (places Map.! text)
            (down "late 1" before, left' "late 1" before > left' "m 6" before) @?= (down "m 6" before, True)
            -- the mark in the margin is in parts, so that the part beside what they share stays with that
            feet <- saw \now -> Just [round (place.top + place.height) | pane <- Map.elems now.panes, Fill inPane _ <- Map.elems pane.items, let place = Scene.inWindow pane inPane, place.width == 1]
            HUnit.assertBool ("no part ends where they part: " <> show feet) (down "m 6" before `elem` feet)
            say (press 'l')
            after <- saw \now -> if cursorOn now == ["late 1"] then sequence (Map.fromList [(text, placeIn text now) | text <- Map.keys before]) else Nothing
            (Map.restrictKeys after (Set.fromList ["m 6", "late 1"]), Map.map snd after) @?= (Map.restrictKeys before (Set.fromList ["m 6", "late 1"]), Map.map snd before)
            left' "m 5" after @?= left' "late 1" before
            -- a click goes over, too
            let (across, level) = after Map.! "m 6"
            say (Native.Clicked (fromIntegral across + 5) (fromIntegral level + 5))
            let there cursor = saw \now -> if cursorOn now == [cursor] then sequence (Map.fromList [(text, placeIn text now) | text <- Map.keys before]) else Nothing
            there "m 6" >>= (@?= before)
            say back
            there "late 1" >>= (@?= after)
            -- the wheel over it scrolls the page
            say (Native.Wheel (fromIntegral across + 5) (fromIntegral level + 5) (-18))
            scrolled <- saw \now -> placeIn "m 5" now >>= \place -> if place == after Map.! "m 5" then Nothing else (place,) <$> placeIn "m 6" now
            snd (snd scrolled) - snd (after Map.! "m 6") @?= snd (fst scrolled) - snd (after Map.! "m 5")
        , HUnit.testCase "nor on the way through time, when one of them has more by now" $ withSystemTempDirectory "states" \directory -> do
            count <- newTVarIO (5 :: Int)
            let growing = pages \link -> if link == "branch:other" then Just Page{start = Branch [] "", world = \here -> whenever (readTVar count) \many -> here.change (\now -> now.told $= ["shared " <> Text.show number | number <- [1 .. 20 :: Int]] <> ["other " <> Text.show number | number <- [1 .. many]])} else Nothing
                there = round @_ @Int . maximum . downOf "shared 20"
                with texts away now = if all (`elem` textsOf now) texts && all (`notElem` textsOf now) away then Just (there now) else Nothing
            windowedWith growing directory \say saw -> do
                mapM_ (say . press) [' ', '1']
                before <- saw (with ["other 5"] [])
                mapM_ (say . press) (replicate 6 'k' <> [' ', '2'])
                saw (with ["short 3"] ["other 1"]) >>= (@?= before)
                say back
                _ <- saw (with ["other 5"] [])
                atomically (writeTVar count 7)
                after <- saw (with ["other 7"] [])
                after == before @?= False
                say on
                saw (with ["short 3"] ["other 1"]) >>= (@?= after)
                say back
                saw (with ["other 5"] ["short 1"]) >>= (@?= after)
                say on
                _ <- saw (with ["short 3"] ["other 1"])
                atomically (writeTVar count 8)
                threadDelay 300_000
                say back
                saw (with ["other 7"] ["short 1", "other 8"]) >>= (@?= after)
        , HUnit.testCase "nor on the way back to one that was all in sight and has a line more by now" $ withSystemTempDirectory "states" \directory -> do
            count <- newTVarIO (6 :: Int)
            let growing = pages \link -> if link == "branch:few" then Just Page{start = Branch [] "", world = \here -> whenever (readTVar count) \many -> here.change (\now -> now.told $= ["shared " <> Text.show number | number <- [1 .. 5 :: Int]] <> ["few " <> Text.show number | number <- [1 .. many]])} else Nothing
                there = round @_ @Int . maximum . downOf "shared 5"
            windowedWith growing directory \say saw -> do
                mapM_ (say . press) [' ', '1', ' ', '4']
                before <- saw \now -> if "few 6" `elem` textsOf now then Just (there now) else Nothing
                mapM_ (say . press) (replicate 8 'k' <> [' ', '5'])
                saw (\now -> if "few 1" `notElem` textsOf now && "shared 5" `elem` textsOf now then Just (there now) else Nothing) >>= (@?= before)
                atomically (writeTVar count 7)
                threadDelay 300_000
                say back
                saw (\now -> if "few 6" `elem` textsOf now then Just (there now) else Nothing) >>= (@?= before)
        , HUnit.testCase "nor does it move where all of it is in sight, and one begins to type at the end" $ withSystemTempDirectory "states" \directory -> windowed directory \say saw -> do
            let there = round @_ @Int . maximum . downOf "shared 5"
            mapM_ (say . press) [' ', '1', ' ', '4']
            height <- saw \now -> if "few 6" `elem` textsOf now then Just (there now) else Nothing
            mapM_ (say . press) [' ', '5']
            _ <- saw \now -> if "few 6" `notElem` textsOf now && "shared 5" `elem` textsOf now then Just () else Nothing
            mapM_ (say . press) ['x', 'y']
            after <- saw \now -> if "xy" `elem` textsOf now then Just (there now) else Nothing
            after @?= height
        , HUnit.testCase "what is over the page is by what the cursor is on, or beside what else is over it, and has the cursor until it is closed" $ running' \say seen -> do
            mapM_ (say . press) ['p', ' ', 'm']
            seen \now -> case windows now of
                [(place, from)] -> (glasses now, shades now) == (1, 1) && place.top + from.top + from.height < place.top
                _ -> False
            mapM_ (say . press) ['j', ' ', 'b']
            seen \now -> case windows now of
                [(one, _), (other, from)] -> (glasses now, shades now) == (1, 2) && other.top == one.top && other.left > one.left + one.width && other.left < one.left + one.width + 10 && from.left < 0 && from.top > 0
                _ -> False
            say (press 'q')
            seen (\now -> length (windows now) == 1 && glasses now == 1)
            say (press 'p')
            seen (elem "floating four" . textsOf)
            mapM_ (say . press) ['q', 'j', 'p']
            seen (\now -> null (windows now) && elem "picked two" (textsOf now))
        , HUnit.testCase "what can be done is listed on ?, with its keys, and on Enter where that is more than one thing" $ running \say seen -> do
            let list = ["open", "l o <Right>", "pick", "p", "failing", "<Spc>f", "folded", "<Spc>6", "log", "<Spc>l", "long", "<Spc>g", "menu", "<Spc>m", "more", "<Spc>b", "other", "<Spc>1", "sentence", "<Spc>s", "slow", "<Spc>n", "web", "<Spc>w", "back", "<C-h>", "forward", "<C-l>", "last page", "H", "next page", "L", "redo", "Z", "undo", "z"]
            mapM_ (say . press) ['j', '?']
            seen (== ["one", "two", "picked"] <> list)
            say (press 'q')
            seen (== ["one", "two", "picked"])
            say (Native.Pressed Press KEnter [])
            seen (== ["one", "two", "picked"] <> list)
            say (press 'j')
            say (Native.Pressed Press KEnter [])
            seen (== ["one", "two", "picked two"])
            mapM_ (say . press) ['o', '?']
            seen (elem "back")
            mapM_ (say . press) ['q', ' ', 'l', 'i', 'x']
            say (Native.Pressed Press KEsc [])
            say (press '?')
            seen (elem "tick")
        , HUnit.testCase "a key can put the cursor on a thing of the page that it goes to, or in the text there" $ running \say seen -> do
            mapM_ (say . press) [' ', 'l', ' ', 'y', 'x']
            seen (elem "x")
            say (Native.Pressed Press KEsc [])
            mapM_ (say . press) [' ', 'v', 'p']
            seen (== ["one", "two", "picked two"])
        , HUnit.testCase "a list that is closed takes no key after that" $ running \say seen -> do
            mapM_ (say . press) ['j', '?', 'q', 'o']
            seen (== ["inside", "outside", "picked"])
        , HUnit.testCase "by the lowest row, what floats is over it, and covers none of it" $ running' \say seen -> do
            mapM_ (say . press) [' ', 'l']
            seen (notElem "one" . textsOf)
            mapM_ (say . press) [' ', 'm']
            seen \now -> case windows now of
                [(place, from)] -> glasses now == 1 && from.top >= place.height
                _ -> False
        , HUnit.testCase "a click beside what floats closes it, with the cursor where it was clicked" $ running' \say seen -> do
            mapM_ (say . press) [' ', 'm']
            seen ((== 1) . length . windows)
            say (Native.Clicked 300 30)
            seen (null . windows)
            say (press 'p')
            seen (elem "picked two" . textsOf)
        , HUnit.testCase "a click on a link follows it, and one on a thing among words does what Enter does" $ running' \say seen -> do
            mapM_ (say . press) [' ', 's']
            seen (elem "☐" . textsOf')
            mapM_ say [Native.Clicked 43 15, Native.Tapped 43 15]
            seen (elem "☑" . textsOf')
            say (Native.Pressed Press KEnter [])
            seen (elem "☐" . textsOf')
            say (Native.Tapped 20 35)
            seen (elem "inside" . textsOf)
        , HUnit.testCase "an address that is no page's is for the desktop, and it is said if that can't open it" $ running' \say seen -> do
            mapM_ (say . press) [' ', 'w']
            seen (elem "nothing follows https://example.org" . textsOf)
        , HUnit.testCase "it is dark while the desktop is, if it follows that" $ do
            looks <- looksOf (config <> drying 2 <> followDesktop)
            looks @?= [look{dries = 2} | look <- [light fonts, dark fonts, light fonts]]
            always <- looksOf (config <> drying 2)
            always @?= replicate 3 (light fonts){dries = 2}
        , HUnit.testCase "what is typed under a log stays while the log goes on, until it is sent" $ running \say seen -> do
            mapM_ (say . press) [' ', 'l']
            seen (elem "14:30")
            mapM_ say [press 'i', Typed "to be"]
            seen (elem "to be")
            mapM_ say [Typed " sent", Native.Pressed Press KEsc [], press ' ', press 't', press 'A', Typed "!"]
            seen (== ["a minute later", "You", "14:31", "to be sent!"])
            say (Native.Pressed Press KEnter [])
            seen (== ["a minute later", "to be sent!", "You", "14:31"])
        , HUnit.testCase "what is pasted is typed, lines and all, wherever the cursor was" $ running \say seen -> do
            mapM_ (say . press) [' ', 'l']
            seen (elem "14:30")
            mapM_ say [Pasted "one\r\ntwo", Typed "!"]
            seen (\now -> all (`elem` now) ["one", "two!"])
        , HUnit.testCase "a secret can be pasted, shows as dots, is copied as dots, and is in no step and no file" $ withSystemTempDirectory "states" \directory -> do
            copied <- newTVarIO []
            windowedWith' (\text -> atomically (modifyTVar' copied (text :))) (pages \link -> if link == "home" then Just Page{start = Login "" "", world = mempty} else Nothing) directory \say saw -> do
                let seen texts = saw \now -> if textsOf now == texts then Just () else Nothing
                mapM_ say [Pasted "the-key", Typed "s", Native.Pressed Press KEsc [], press 'c', press 'C', Native.Pressed Press (KChar 'j') [MCtrl], press 'c', Native.Pressed Press (KChar 'k') [MCtrl], press 'k', press 'i', Typed "the user"]
                seen ["who", "the user", "••••••••"]
                threadDelay 1_500_000
                mapM_ say (replicate 30 back)
                seen ["who", "••••••••"]
            readTVarIO copied >>= HUnit.assertBool "it copied something else than dots" . (\texts -> not (null texts) && all (Text.all (`elem` ("•\n" :: String))) texts)
            files <- listDirectory directory >>= filterM doesFileExist . map (directory </>) >>= traverse ByteString.readFile
            map (\text -> any (text `ByteString.isInfixOf`) files) ["the user", "the-key"] @?= [True, False]
        , HUnit.testCase "Enter unfolds what is folded, whatever else can be done with it" $ running \say seen -> do
            mapM_ (say . press) [' ', '6']
            seen (== ["folded"])
            say (Native.Pressed Press KEnter [])
            seen (== ["folded", "all of it"])
            say (Native.Pressed Press KEnter [])
            seen (== ["folded"])
        , HUnit.testCase "what goes wrong is said until the next key" $ running' \say seen -> do
            mapM_ (say . press) [' ', 'f']
            seen (\now -> elem "out of reach" (textsOf now) && length (windows now) == 1)
            say (press 'j')
            seen (notElem "out of reach" . textsOf)
        ]
  where
    press character = Native.Pressed Press (KChar character) []
    (back, on) = (Native.Pressed Press (KChar 'h') [MCtrl], Native.Pressed Press (KChar 'l') [MCtrl])
    config =
        defaultHekhal
            <> pages (`Map.lookup` addresses)
            <> pages (fmap branch . Text.stripPrefix "branch:")
            <> pages (\link -> board . (: ["outside"]) <$> (if Text.isPrefixOf "card:" link then Just "inside" else Nothing))
            <> startAt "home"
            <> App.window Page{start = Floats False False "", world = mempty}
            <> mconcat [key keys name | (keys, name) <- [("p", "pick"), ("o", "open"), ("<Spc>m", "menu"), ("<Spc>b", "more"), ("<Spc>t", "tick"), ("<Spc>y", "say"), ("<Spc>v", "visit"), ("<Spc>n", "slow")]]
            <> mconcat [key keys name | (keys, name) <- [("<Spc>l", "log"), ("<Spc>s", "sentence"), ("<Spc>w", "web"), ("<Spc>f", "failing"), ("<Spc>g", "long"), ("<Spc>1", "other"), ("<Spc>2", "short"), ("<Spc>3", "longer"), ("<Spc>4", "few"), ("<Spc>5", "none"), ("<Spc>6", "folded")]]
    addresses =
        Map.fromList
            [ ("home", board ["one", "two"])
            , ("log", Page{start = Talk [] [] "" 0, world = clock})
            , ("sentence", Page{start = Sentence False "[a link](card:there)", world = mempty})
            , ("slow", Page{start = Sentence False "", world = \here -> forM_ ["begun once", ", and done"] \more -> here.change (\now -> now.after $~ (<> more)) >> threadDelay 100_000})
            , ("folded", Page{start = Folded mempty, world = mempty})
            , ("failing", Page{start = Sentence False "", world = \_ -> fail "out of reach"})
            ]
    board names = Page{start = Board names "", world = mempty}
    limbs = startAt "limb:main" <> pages \link -> Map.lookup link (Map.fromList [("limb:" <> name, Page{start = Limb ("limb:" <> name) [] "", world = \here -> threadDelay 50_000 >> here.change (\now -> now.entries $= ["m " <> Text.show number | number <- [1 .. shared]] <> [own <> " " <> Text.show number | number <- [from .. to]])}) | (name, own, shared, from, to) <- [("main", "m", 9 :: Int, 1 :: Int, 0 :: Int), ("late", "late", 5, 1, 2), ("early", "early", 3, 1, 3)]])
    -- the texts that the glass is on
    cursorOn now = filter (/= "ann") [Text.strip (foldMap (.text) runs) | pane <- Map.elems now.panes, Glass (glass : _) <- Map.elems pane.items, Line{runs, place} <- Map.elems pane.items, abs (place.top - glass.top) < 6, place.left < glass.left + glass.width]
    placeIn :: Text -> Scene -> Maybe (Int, Int)
    placeIn text now = listToMaybe [(round place.left, round place.top) | pane <- Map.elems now.panes, Line{runs, place = inPane} <- Map.elems pane.items, Text.strip (foldMap (.text) runs) == text, let place = Scene.inWindow pane inPane]
    branch name = Page{start = Branch [] "", world = \here -> threadDelay 50_000 >> here.change (\now -> now.told $= [one <> " " <> Text.show number | (one, count) <- [("shared", if name `elem` ["few", "none"] then 5 else 20), (name, fromMaybe 30 (lookup name [("short", 3), ("long", 40), ("few", 6), ("none", 0)]))], number <- [1 .. count :: Int]])}
    downOf text now = [(Scene.inWindow pane place).top | pane <- above now, Line{runs, place} <- Map.elems pane.items, Text.strip (foldMap (.text) runs) == text]
    clock talk = forever do
        coming <- atomically (talk.state >>= \now -> now.coming <$ check (not (null now.coming)))
        talk.change \here -> (here.said $~ (<> coming)) <> (here.coming $= []) <> (here.minute $~ (+ 1))
    windows now = [(pane.frame.place, from) | pane <- Map.elems now.panes, Floating _ (Just from) <- Map.elems pane.items]
    shades now = length [() | pane <- Map.elems now.panes, Trace _ <- Map.elems pane.items]
    glasses now = length [() | pane <- Map.elems now.panes, Glass _ <- Map.elems pane.items]
    -- the test says what the window does, and waits for the texts, or the scene, that it is to show
    running = running' . onTexts
    running' test = withSystemTempDirectory "states" (`windowOn` test)
    inWindow directory = windowOn directory . onTexts
    onTexts test say seen = test say (seen . (. textsOf))
    windowOn directory test = windowed directory \say saw -> test say \right -> saw \now -> if right now then Just () else Nothing
    windowed = windowedWith mempty
    windowedWith :: Config -> FilePath -> ((Input -> IO ()) -> (forall a. (Scene -> Maybe a) -> IO a) -> IO ()) -> IO ()
    windowedWith = windowedWith' (\_ -> pure ())
    windowedWith' :: (Text -> IO ()) -> Config -> FilePath -> ((Input -> IO ()) -> (forall a. (Scene -> Maybe a) -> IO a) -> IO ()) -> IO ()
    windowedWith' copy others directory test = do
        (telling, showing) <- (,) <$> newTQueueIO <*> newTVarIO (Scene Map.empty Nothing)
        let native =
                Window
                    { next = Just . pure <$> atomically (readTQueue telling)
                    , wake = atomically (writeTQueue telling (Focused True))
                    , present = \screen -> evaluate (Text.length (Text.concat (textsOf screen.scene))) >> atomically (writeTVar showing screen.scene)
                    , copy
                    , browse = \_ -> pure False
                    }
        withAsync (withWindow directory \keeper -> runApp keeper (light fonts) (config <> others) native) \_ -> do
            let say = atomically . writeTQueue telling
                saw :: (Scene -> Maybe a) -> IO a
                saw what = atomically (readTVar showing >>= maybe retry pure . what)
            -- a key goes to the page that is shown when it is pressed
            done <- timeout 10_000_000 (say (Sized 600 400) >> saw (\now -> if null (textsOf now) then Nothing else Just ()) >> test say saw)
            unless (done == Just ()) (readTVarIO showing >>= (@?= ["what was awaited"]) . (\now -> textsOf now <> ["on"] <> cursorOn now <> [Text.show [(k, i) | (k, pane) <- Map.toList now.panes, (_, i@(Glass _)) <- Map.toList pane.items]]))
    -- how it looks at first, on a dark desktop, and on a light one
    looksOf config' = do
        (turns, looks) <- (,) <$> newTVarIO [[Sized 600 400], [Dark True], [Dark False]] <*> newTVarIO []
        let native =
                Window
                    { next = atomically (stateTVar turns (\left -> (listToMaybe left, drop 1 left)))
                    , wake = pure ()
                    , present = \screen -> atomically (modifyTVar' looks (<> [screen.look]))
                    , copy = \_ -> pure ()
                    , browse = \_ -> pure False
                    }
        timeout 10_000_000 (runApp forgetful (light fonts) config' native) >>= (@?= Just ())
        readTVarIO looks
    textsOf :: Scene -> [Text]
    textsOf now = [text | pane <- above now, (_, Line{runs}) <- written pane, let text = Text.strip (foldMap (.text) runs), not (Text.null text)]
    textsOf' now = [Text.strip run.text | pane <- above now, (_, Line{runs}) <- written pane, run <- runs]
    above now = Map.elems now.panes
