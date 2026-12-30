-- | Tests of native windows on a desktop with no screen, in which this program starts itself again: the `hekhal-test-desktop` that the dev shell has. The tests look at the pixels with grim, type with wtype and read as a screen reader does. The fonts are the directory `$HEKHAL_FONTS`.
module Main (main) where

import Control.Concurrent (forkIO)
import Control.Exception (IOException, catch)
import Control.Monad (forever, unless, void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text qualified as Text
import Dub.Key (Key (..), Modifier (..))
import Hekhal.Internal.Heard (Unit (..), heardIn)
import Hekhal.Internal.Look (Color (..), Look (..), dark)
import Hekhal.Internal.Native (Input (..), Leaf (..), Phase (..), Plane (..), Screen (..), present, run)
import Hekhal.Native qualified as Native
import Hekhal.Scene
import PoolSpec qualified
import System.Environment (getArgs, getEnv, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (BufferMode (..), Handle, hClose, hGetLine, hPutStrLn, hSetBuffering, stdout)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Process (executeFile)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), callProcess, proc, readProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

main :: IO ()
main =
    ((,) <$> getArgs <*> lookupEnv "HEKHAL_TEST_DESKTOP") >>= \case
        (["--window"], _) -> program
        (arguments, Nothing) -> getExecutablePath >>= \self -> executeFile "hekhal-test-desktop" True (self : arguments) Nothing
        _ -> Tasty.defaultMain (Tasty.testGroup "native" [PoolSpec.tests, tests])

tests :: Tasty.TestTree
tests =
    -- one at a time, as they share the keyboard
    Tasty.dependentTestGroup
        "window"
        Tasty.AllFinish
        [ HUnit.testCase "draws what changes" $ withWindow \window -> do
            draw window "shown"
            first <- screenshotWith yellow 30 130
            pixel first 500 500 @?= black
            HUnit.assertBool "no letters are drawn" (inked first 20 20 400 40)
            HUnit.assertBool "letters are drawn beyond their line" (not (inked first 20 60 400 100))
            draw window "without its bar"
            second <- screenshotWith black 30 130
            HUnit.assertBool "the line that stays isn't drawn" (inked second 20 20 400 40)
        , HUnit.testCase "ink is there while it is wet, too" $ withWindow \window -> do
            draw window "before the ink"
            draw window "wet ink"
            let isThere = (\image -> inked image 20 220 400 240) <$> screenshot
            inkCame <- soon (let go = isThere >>= \there -> unless there go in go)
            HUnit.assertBool "none is written" (isJust inkCame)
            -- by then it is all written, and it takes long to dry
            callProcess "sleep" ["1.5"]
            isThere >>= HUnit.assertBool "there is none"
        , HUnit.testCase "a line that is scrolled out of its pane isn't there while another's ink is wet" $ withWindow \window -> do
            draw window "scrolled, before the ink"
            draw window "scrolled, wet ink"
            let inkIn (top, bottom) = (\image -> inked image 20 top 400 bottom) <$> screenshot
            inkCame <- soon (let go = inkIn (220, 240) >>= \there -> unless there go in go)
            (inkCame,) <$> inkIn (20, 50) >>= (@?= (Just (), False))
        , HUnit.testCase "a pane is drawn within its place, scrolled" $ withWindow \window -> do
            draw window "scrolled"
            image <- screenshotWith yellow 110 105
            map (uncurry (pixel image)) [(110, 90), (110, 125), (160, 105)] @?= [black, black, black]
        , HUnit.testCase "a sheet shades what is right above its edge" $ withWindow \window -> do
            draw window "under a sheet"
            image <- screenshotWith yellow 30 750
            map (uncurry (pixel image)) [(300, 575), (300, 602)] @?= [yellow, black]
            HUnit.assertBool "there is no shadow" (pixel image 300 599 /= yellow)
        , HUnit.testCase "a rule is one pixel wide wherever it is" $ withWindow \window -> do
            draw window "ruled"
            image <- screenshotWith yellow 10 10
            length (filter (== yellow) [pixel image 10 y | y <- [0 .. 50]]) @?= 2
        , HUnit.testCase "glass is lit from above, its corners are round, and lines flow together" $ withWindow \window -> do
            draw window "glass"
            image <- screenshotWith yellow 300 300
            let bright (Color red green blue) = sum (map fromIntegral [red, green, blue]) :: Int
            HUnit.assertBool ("the light isn't above: " <> show [pixel image 60 y | y <- [18 .. 40]]) (maximum [bright (pixel image 60 y) | y <- [19 .. 21]] > bright (pixel image 60 35))
            pixel image 14 18 @?= black
            -- in the corner between the first line and the longer second
            HUnit.assertBool "the lines don't flow together" (pixel image 126 39 /= black)
            pixel image 130 30 @?= black
            HUnit.assertBool "what is near in a line is apart" (pixel image 75 70 /= black)
            pixel image 250 70 @?= black
        , HUnit.testCase "glass that moves is between where it was and where it goes, and then there" $ withWindow \window -> do
            draw window "glass"
            _ <- screenshotWith yellow 300 300
            draw window "glass below"
            image <- soon (let go = screenshot >>= \now -> if pixel now 60 30 == black && pixel now 60 430 /= black then pure now else go in go)
            HUnit.assertBool "it isn't there" (isJust image)
        , HUnit.testCase "keys are keys, and text while text is typed" $ withWindow \window -> do
            draw window "shown"
            press ["jG", "-M", "ctrl", "d", "-m", "ctrl", "-k", "Escape"]
            pressed <- expecting window 4 \line -> "Pressed Press" `isPrefixOf` line && not ("KModifier" `isInfixOf` line)
            pressed @?= map show [Pressed Press (KChar 'j') [], Pressed Press (KChar 'G') [], Pressed Press (KChar 'd') [MCtrl], Pressed Press KEsc []]
            draw window "typing"
            press ["né"]
            typed <- expecting window 2 (\line -> any (`isPrefixOf` line) ["Typed", "Pressed Press (KChar"])
            typed @?= map show [Typed "n", Typed "é"]
        , HUnit.testCase "Ctrl+V gives what another program copied" $ withWindow \window -> do
            draw window "typing"
            withCreateProcess (proc "wl-copy" ["--foreground", "né\nzwei"]) \_ _ _ _ -> do
                press ["-M", "ctrl", "v", "-m", "ctrl"]
                pasted <- expecting window 1 ("Pasted" `isPrefixOf`)
                pasted @?= [show (Pasted "né\nzwei")]
        , HUnit.testCase "drawing only what changed draws the same as drawing all" $ do
            let resting = soon (let go before = callProcess "sleep" ["0.3"] >> screenshot >>= \now -> if now.pixels == before.pixels then pure now else go now in screenshot >>= go) >>= maybe (HUnit.assertFailure "it doesn't come to rest") pure
                -- what is on the screen may be older than what the program has said
                until' holds = soon (let go = screenshot >>= \now -> unless (holds now) go in go)
            allAtOnce <- withWindow \window -> draw window "glass below" >> until' (\now -> pixel now 60 430 /= black) >> resting
            isSame <- withWindow \window -> do
                for_ ["shown", "under a sheet", "glass", "without its bar"] \name -> draw window name >> resting
                draw window "glass below"
                until' (\now -> now.pixels == allAtOnce.pixels)
            HUnit.assertBool "the pixels aren't the same" (isJust isSame)
        , HUnit.testCase "another program clicks what has a name, and puts a text in the one to edit" $ withWindow \window -> do
            draw window "asked"
            _ <- readProcess "hekhal-test-reader" ["click", "Leave it"] ""
            clicked <- expecting window 2 (\line -> any (`isPrefixOf` line) ["Clicked", "Tapped"])
            map (takeWhile (/= ' ')) clicked @?= ["Clicked", "Tapped"]
            _ <- readProcess "hekhal-test-reader" ["fill", "nine sacks"] ""
            filled <- expecting window 1 ("Filled" `isPrefixOf`)
            HUnit.assertBool (show filled) (all ("nine sacks" `isInfixOf`) filled)
        , HUnit.testCase "a screen reader reads the lines and the caret" $ withWindow \window -> do
            draw window "shown"
            heard <- readProcess "hekhal-test-reader" [] ""
            HUnit.assertBool heard ("'main' 'Prose drawn by hekhal.\\nin two lines' caret 6" `isInfixOf` heard)
        , HUnit.testCase "closes when its program ends" $ withWindow \window -> do
            draw window "shown"
            hClose window.commands
            soon (waitForProcess window.process) >>= (@?= Just ExitSuccess)
        ]
  where
    -- the desktop has a keyboard only while wtype runs, and the window has to notice it first
    press keys = callProcess "wtype" (["-s", "300"] <> keys)

data Window = Window {commands :: Handle, said :: Handle, process :: ProcessHandle}

-- | This program again, as 'program'.
withWindow :: (Window -> IO result) -> IO result
withWindow action = do
    self <- getExecutablePath
    withCreateProcess (proc self ["--window"]){std_in = CreatePipe, std_out = CreatePipe} \commands said _ process -> case (commands, said) of
        (Just commands', Just said') -> do
            hSetBuffering commands' LineBuffering
            let window = Window{commands = commands', said = said', process}
            -- its first frame in the size that the desktop gives it is stretched, and the next one isn't
            _ <- expecting window 1 (== show (Sized 1280 800))
            callProcess "sleep" ["0.3"]
            action window
        _ -> HUnit.assertFailure "the window has no pipes"

-- | A program in a window over the whole screen, which shows the scene that each line it reads names, and says what it has drawn and what is typed.
program :: IO ()
program = do
    fonts <- getEnv "HEKHAL_FONTS"
    hSetBuffering stdout LineBuffering
    Native.withWindow \window ->
        run
            window{present = \screen -> window.present screen >> putStrLn ("drew " <> Text.unpack screen.title)}
            (\post -> "nothing" <$ forkIO (forever (getLine >>= post . Just) `catch` \(_ :: IOException) -> post Nothing))
            (\input shown -> case input of Left command -> pure command; Right typed -> Just shown <$ print typed)
            (\shown -> Screen{look = (dark fonts){dries = 30}, title = Text.pack shown, scene = named shown, leaf = Leaf 0 (Map.fromList [(0, if "wet ink" `isSuffixOf` shown then 2 else 1) | "ink" `isSuffixOf` shown]) True (Plane "" Map.empty), typing = shown == "typing", heard = heardIn [Unit Nothing [[0], [1, 2]] | shown == "asked"] <$> (named shown).panes})

-- | Waits until the window is to draw it, which it does soon after.
draw :: Window -> String -> IO ()
draw window name = hPutStrLn window.commands name >> void (expecting window 1 (== "drew " <> name))

-- | What happens at all, however slowly the processor draws while others keep it busy.
soon :: IO result -> IO (Maybe result)
soon = timeout 60_000_000

-- | So many of the lines that are wanted, with those between them left out.
expecting :: Window -> Int -> (String -> Bool) -> IO [String]
expecting window count wanted = soon (go count) >>= maybe (HUnit.assertFailure "the window didn't say it") pure
  where
    go 0 = pure []
    go left' = hGetLine window.said >>= \line -> if wanted line then (line :) <$> go (left' - 1) else go left'

named :: String -> Scene
named = \case
    "nothing" -> Scene Map.empty Nothing
    "without its bar" -> Scene (Map.singleton 0 (main' (Map.delete 1 items))) Nothing
    "before the ink" -> Scene (Map.singleton 0 (main' (Map.delete 0 items))) Nothing
    "wet ink" -> Scene (Map.singleton 0 (main' items)) Nothing
    "scrolled, before the ink" -> Scene (Map.singleton 0 (scrolled (Map.delete 0 items))) Nothing
    "scrolled, wet ink" -> Scene (Map.singleton 0 (scrolled items)) Nothing
    "scrolled" -> Scene (Map.singleton 0 (Pane (Frame "pane" (Rectangle 100 100 50 50) 20) (Map.singleton 0 (Fill (Rectangle 0 0 200 40) Accent)))) Nothing
    "under a sheet" -> Scene (Map.fromList [(0, Pane (Frame "log" (Rectangle 0 500 1280 100) 0) (Map.singleton 0 (Fill (Rectangle 0 0 1280 200) Accent))), (1, Pane (Frame "sheet" (Rectangle 0 600 1280 200) 0) (Map.fromList [(0, Shadow (Rectangle 0 0 1280 0) 1), (1, Fill (Rectangle 20 140 20 20) Accent)]))]) Nothing
    "ruled" -> Scene (Map.singleton 0 (Pane (Frame "rules" (Rectangle 0 0 100 100) 0) (Map.fromList (zip [0 ..] [Fill (Rectangle 0 top 50 1) Accent | top <- [10.5, 31.5]])))) Nothing
    "asked" -> Scene (Map.singleton 0 (main' (Map.fromList [(0, clicked 0 (Just Acts) "Leave it"), (1, line 100 "seven sacks"), (2, Slot (Rectangle 0 100 700 24))]))) Nothing
    "glass" -> glass 0
    "glass below" -> glass 400
    _ -> Scene (Map.singleton 0 (main' items)) (Just (Caret 0 2 6))
  where
    glass down = Scene (Map.singleton 0 (Pane (Frame "main" (Rectangle 20 20 700 600) 0) (Map.fromList [(0, Glass [Rectangle 0 down 100 20, Rectangle 0 (down + 20) 200 20, Rectangle 0 (down + 40) 50 20, Rectangle 60 (down + 40) 40 20, Rectangle 260 (down + 40) 50 20]), (1, Fill (Rectangle 270 270 20 20) Accent)]))) Nothing
    main' = Pane (Frame "main" (Rectangle 20 20 700 600) 0)
    scrolled = Pane (Frame "end" (Rectangle 20 200 700 400) 180)
    items = Map.fromList [(2, line 0 "Prose drawn by hekhal.\n"), (0, line 200 "in two lines"), (1, Fill (Rectangle 0 100 100 20) Accent)]
    line top = clicked top Nothing
    clicked top lead text = Line (Rectangle 0 top 700 24) (top + 18) 0 [Run 0 style text lead]
    style = Style{face = Prose, size = 18, weight = Regular, italic = False, underline = False, struck = False, wet = False, ink = Foreground, ground = Nothing}

yellow, black :: Color
yellow = Color 238 221 51
black = Color 0 0 0

-- | The screen as a binary PPM: its width and its pixels.
data Image = Image {width :: Int, pixels :: ByteString}

screenshot :: IO Image
screenshot = withSystemTempDirectory "hekhal-screen" \directory -> do
    let path = directory </> "screen.ppm"
    callProcess "grim" ["-t", "ppm", path]
    contents <- ByteString.readFile path
    case Char8.lines (ByteString.take 32 contents) of
        "P6" : size : _ | Just (width, _) <- Char8.readInt size -> pure Image{width, pixels = ByteString.drop (length ("P6\n" :: String) + ByteString.length size + length ("\n255\n" :: String)) contents}
        _ -> HUnit.assertFailure "the screenshot isn't a PPM"

-- | The screen once a pixel of it has the color: the compositor shows a frame some time after it gets it.
screenshotWith :: Color -> Int -> Int -> IO Image
screenshotWith color x y = soon go >>= maybe (HUnit.assertFailure ("no " <> show color <> " at " <> show (x, y))) pure
  where
    go = screenshot >>= \image -> if pixel image x y == color then pure image else go

pixel :: Image -> Int -> Int -> Color
pixel image x y = Color (channel 0) (channel 1) (channel 2)
  where
    channel at = ByteString.index image.pixels (3 * (y * image.width + x) + at)

-- | Whether anything but the background is between two corners.
inked :: Image -> Int -> Int -> Int -> Int -> Bool
inked image left top right bottom = or [pixel image x y /= black | y <- [top .. bottom - 1], x <- [left .. right - 1]]
