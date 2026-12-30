-- | Tests of Replumb's values as views, laid out.
module ShownSpec (tests) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Hekhal.Internal.Body qualified as Body
import Hekhal.Internal.Reading (Whole (..), nothing, reading, scene, showing, sized)
import Hekhal.Internal.Shape (Fonts)
import Hekhal.Replumb.Shown (display)
import Hekhal.Scene (Ink (..), Item (..), Lead (..), Run (..), Scene (..), Style (..), written)
import Replumb.Wire (Display (..), Entry (..))
import Replumb.Wire qualified as Wire
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Fonts -> Tasty.TestTree
tests fonts =
    Tasty.testGroup
        "Shown"
        [ HUnit.testCase "text is itself, with a program's colours" $ do
            texts (Plain "a *b*\n  c\n") @?= ["a *b*", "  c"]
            [(run.text, run.style.ink, run.style.ground) | run <- runsOf (Plain "\ESC[31mred\ESC[0m \ESC[7mback\ESC[0m")] @?= [("red", Indexed 1, Nothing), (" ", Foreground, Nothing), ("back", Background, Just Foreground)]
        , HUnit.testCase "paths are links to the files" $
            [(run.text, run.lead) | run <- runsOf (Grid "/tmp" [Entry "a b" Wire.Directory True, Entry "c" Wire.Regular False])] @?= [("a b/", Just (To "file:/tmp/a%20b")), (" ", Nothing), ("c", Just (To "file:/tmp/c"))]
        , HUnit.testCase "a table has the rows it has, and its cells are what they are" $
            texts (Table [[Plain "x | y", Prose "*z*"], [Haskell "f x", Plain ""]]) @?= ["x | y", "z", "f x", ""]
        , HUnit.testCase "nothing shows nothing" $
            map (maybe True (const False) . display) [Plain " \n", Stack [], Stack [Plain "", Table []], Grid "/" []] @?= replicate 4 True
        ]
  where
    -- the cursor is on the first of them, in colours of its own
    linesOf value = drop 1 [runs | Just some <- [display (Stack [Plain "first", value])], pane <- Map.elems (scene (showing nothing{body = Body.body some} (sized 400 400 (reading fonts 16)))).panes, (_, Line{runs}) <- written pane]
    texts = map (Text.dropWhileEnd (== '\n') . foldMap (.text)) . linesOf
    runsOf value = [run{text = text'} | runs <- linesOf value, run <- runs, let text' = Text.dropWhileEnd (== '\n') run.text, not (Text.null text')]
