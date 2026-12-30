-- | Tests of a session's page in a window, for which the test is both the session and who types.
module ConversationSpec (tests) where

import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM
import Control.Exception (evaluate)
import Data.List (isSubsequenceOf)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Dub.Key (Key (..), Modifier (..))
import Hekhal.App (defaultHekhal, pages, runApp, startAt)
import Hekhal.Internal.Look (light)
import Hekhal.Internal.Native (Input (Pressed, Typed), Phase (Press), Screen (..), Window (..))
import Hekhal.Internal.Native qualified as Native
import Hekhal.Internal.Steps (forgetful)
import Hekhal.Replumb (conversation, replumb)
import Hekhal.Replumb.Talk (Talk (..))
import Hekhal.Scene (Frame (..), Item (..), Pane (..), Rectangle (..), Run (text), Scene (..), inWindow, written)
import Replumb.Wire (Candidate (..), Completions (..), Description (..), Display (Plain), Ending (..), Reply (..), Request (..))
import System.Timeout (timeout)
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: FilePath -> Tasty.TestTree
tests fonts =
    Tasty.testGroup
        "Conversation"
        [ HUnit.testCase "a statement is run, and what comes of it is under it" $ running \say reply asked seen -> do
            run say "1 + 1"
            asked (Run 0 "1 + 1")
            reply (Printed 0 "so far\n")
            seen (has ["1 + 1", "so far", "~"])
            reply (Ended 0 Ending{directory = "/tmp", result = Right (Just (Plain "2"))})
            seen (has ["1 + 1", "so far", "2", "/tmp"])
        , HUnit.testCase "a failure is said, and nothing of what shows nothing" $ running \say reply asked seen -> do
            run say "f"
            asked (Run 0 "f")
            reply (Ended 0 Ending{directory = "/", result = Left "not in scope"})
            seen (has ["f", "error: not in scope", "/"])
            run say "pure ()"
            asked (Run 1 "pure ()")
            reply (Ended 1 Ending{directory = "/there", result = Right Nothing})
            seen (has ["f", "error: not in scope", "pure ()", "/there"])
        , HUnit.testCase "Control and c stops the last statement that runs" $ running \say reply asked _ -> do
            mapM_ (run say) ["one", "two", "three"]
            mapM_ asked [Run 0 "one", Run 1 "two", Run 2 "three"]
            reply (Ended 2 Ending{directory = "/", result = Right Nothing})
            run say "four"
            asked (Run 3 "four")
            say (Pressed Press (KChar 'c') [MCtrl])
            asked (Stop 3)
        , HUnit.testCase "Tab puts in the ways that the session has to go on, one after another" $ running \say reply asked seen -> do
            mapM_ say [Typed "map fo", tab]
            asked (Complete "map fo")
            reply (Completed "map fo" (names 2 ["fold", "for", "forM"]))
            asked (Describe "fold")
            let below now = [place.top | (text, _) <- listed now, text == "forM", (_, place) <- listed now]
            seen (\now -> has ["map fold"] now && map fst (listed now) == ["fold", "for", "forM"] && all (< 380) (below now))
            say tab
            asked (Describe "for")
            reply (Described "for" (Just Description{signature = "a -> a", documentation = Just "all of for"}))
            seen (\now -> has ["map for"] now && has ["all of for"] now)
            mapM_ say [backTab, backTab]
            mapM_ asked [Describe "fold", Describe "forM"]
            reply (Described "forM" Nothing)
            seen (\now -> has ["map forM"] now && not (has ["all of for"] now))
            mapM_ say [tab, Typed "!"]
            asked (Describe "fold")
            seen (\now -> has ["map fold!"] now && null (listed now))
            mapM_ say [Pressed Press KEsc [], press 'A', Typed " mapA", tab]
            asked (Complete "map fold! mapA")
            reply (Completed "map fold! mapA" (names 4 ["mapAccumL"]))
            seen (\now -> has ["map fold! mapAccumL"] now && null (listed now))
        , HUnit.testCase "half a row at an end of the ways says that there are more, and the wheel chooses none" $ running \say reply asked seen -> do
            mapM_ say [Typed "ro", tab]
            asked (Complete "ro")
            reply (Completed "ro" (names 2 rows))
            let first now = [row.top - around.top | (around, row) <- take 1 (windows now)]
                final now = [around.top + around.height - row.top - row.height | (around, row) <- take 1 (reverse (windows now))]
                windows now = [(pane.frame.place, inWindow pane place) | pane <- floating now, (_, Line{place}) <- written pane]
            seen (\now -> any (> 0) (first now) && any (< -1) (final now))
            say (Native.Wheel 160 200 100000)
            seen (\now -> has ["row99"] now && not (has ["row12"] now) && has ["row10"] now)
            say tab
            seen (\now -> length (filter (== "row11") (textsOf now)) == 2)
            mapM_ say [backTab, backTab]
            seen (\now -> any (< -1) (first now) && any (> 0) (final now))
        , HUnit.testCase "what a way is stands on the side where there is room" $ running \say reply asked seen -> do
            mapM_ say [Typed (Text.replicate 40 "x" <> " fo"), tab]
            asked (Complete (Text.replicate 40 "x" <> " fo"))
            reply (Completed (Text.replicate 40 "x" <> " fo") (names 2 ["fold", "for"]))
            asked (Describe "fold")
            reply (Described "fold" (Just Description{signature = "a", documentation = Just "more of it than there is room for to the right of the ways to go on"}))
            seen \now -> case map (.frame.place) (floating now) of
                [list, about] -> about.left >= 0 && about.left + about.width < list.left && list.left > 300
                _ -> False
        ]
  where
    press character = Pressed Press (KChar character) []
    tab = Pressed Press KTab []
    backTab = Pressed Press KBackTab []
    run say statement = mapM_ say [Typed statement, Pressed Press KEnter []]
    rows = map (("row" <>) . Text.show) [10 .. 99 :: Int]
    names replacing labels = Completions{replacing, candidates = [Candidate{label, replacement = label, isName = not ("row" `Text.isPrefixOf` label)} | label <- labels]}
    has texts now = texts `isSubsequenceOf` textsOf now
    listed now = [(text, pane.frame.place) | pane <- floating now, (_, Line{runs}) <- written pane, let text = Text.strip (foldMap (.text) runs)]
    floating now = [pane | pane <- Map.elems now.panes, Floating _ (Just _) <- Map.elems pane.items]
    running test = do
        (inputs, requests, replies, scene) <- (,,,) <$> newTQueueIO <*> newTQueueIO <*> newTQueueIO <*> newTVarIO (Scene Map.empty Nothing)
        let native =
                Window
                    { next = Just . pure <$> atomically (readTQueue inputs)
                    , wake = atomically (writeTQueue inputs (Native.Focused True))
                    , present = \screen -> evaluate (Text.length (Text.concat (textsOf screen.scene))) >> atomically (writeTVar scene screen.scene)
                    , copy = \_ -> pure ()
                    , browse = \_ -> pure False
                    }
            talk = Talk{ask = atomically . writeTQueue requests, answers = Just <$> readTQueue replies}
            say = atomically . writeTQueue inputs
            seen right = timeout 5_000_000 (atomically (readTVar scene >>= check . right)) >>= maybe (readTVarIO scene >>= (@?= ["what was awaited"]) . textsOf) pure
        withAsync (runApp forgetful (light fonts) (defaultHekhal <> replumb <> pages (const (Just (conversation (\action -> action talk)))) <> startAt "session") native) \_ -> do
            say (Native.Sized 600 400)
            seen (elem "~" . textsOf)
            say (press 'i')
            test say (atomically . writeTQueue replies) (\request -> timeout 5_000_000 (atomically (readTQueue requests)) >>= (@?= Just request)) seen

textsOf :: Scene -> [Text]
textsOf now = [text | pane <- Map.elems now.panes, (_, Line{runs}) <- written pane, let text = Text.strip (foldMap (.text) runs), not (Text.null text)]
