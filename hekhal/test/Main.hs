{-# LANGUAGE MultiWayIf #-}

-- | hekhal's properties: layouts, a window's keys, the shell in a REPL with no terminal, programs on terminals, and the server.
module Main (main) where

import Control.Concurrent (forkIO, getNumCapabilities, killThread, myThreadId, setNumCapabilities, threadCapability, threadDelay)
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar, withMVar)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVar)
import Control.Concurrent.STM qualified as STM
import Control.Exception (ErrorCall (..), IOException, SomeException, evaluate, finally, try)
import Control.Monad (filterM, foldM, forM, forever, unless, void, when, zipWithM_, (>=>))
import Data.Binary qualified as Binary
import Data.ByteString (ByteString)
import Data.Char (isDigit)
import Data.Dynamic (fromDynamic, toDyn)
import Data.Either (isLeft)
import Data.Foldable (toList, traverse_)
import Data.Functor ((<&>))
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.List (findIndex, intercalate, nub)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time qualified as Time
import Data.Word (Word32)
import Dub.Key (Key (..), Modifier (..))
import GHC.Records (HasField (..))
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import Hekhal.Foreground qualified as Foreground
import Hekhal.Internal.Client qualified as Client
import Hekhal.Internal.Message qualified as Message
import Hekhal.Internal.Server qualified as Server
import Hekhal.Internal.Terminal.Link (Command (..), Incoming (..), Link (..), withTTY)
import Hekhal.Internal.Terminal.Window (environmentOfWindow)
import Hekhal.Internal.Wire qualified as Wire
import Lens.Micro (set, (^.))
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as SocketBytes
import System.Directory qualified as Directory
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (IOMode (WriteMode), hFlush, hPutStr, hPutStrLn, stdout, withFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Mem (getAllocationCounter, performMajorGC)
import System.Mem.StableName (makeStableName)
import System.Posix.Files qualified as Files
import System.Posix.IO (closeFd, dup, dupTo, stdInput, stdOutput)
import System.Posix.IO.ByteString qualified as PosixBytes
import System.Posix.Process (getProcessID)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Posix.Terminal (openPseudoTerminal)
import System.Posix.Types (CPid (..))
import System.Process qualified as Process
import System.Timeout (timeout)
import Test.QuickCheck
import Test.Tasty (TestTree, defaultMain, localOption, testGroup)
import Test.Tasty.QuickCheck (QuickCheckTests (..), testProperty)

import Data.ByteString qualified as ByteString
import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Map.Strict qualified as Map
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Hekhal.Cell
import Hekhal.Environment qualified as Environment
import Hekhal.Floating (FloatingWindow (..), drawFloating)
import Hekhal.History qualified as History
import Hekhal.Internal.Clipboard qualified as Clipboard
import Hekhal.Internal.Config qualified as Config
import Hekhal.Internal.Draw (Shade (..))
import Hekhal.Internal.Highlight (Syntax (..), Token (..), highlight)
import Hekhal.Internal.Layout.Justify (justify)
import Hekhal.Internal.Markdown (Emphasis (..))
import Hekhal.Internal.Render (LaidLine (..), laidAt)
import Hekhal.Internal.Shell.Cells qualified as Cells
import Hekhal.Internal.Terminal.Input (Phase (..), Report (..), parse)
import Hekhal.Internal.Terminal.Stream qualified as Stream
import Hekhal.Keys qualified as Keys
import Hekhal.Layout.Wrap (wrap)
import Hekhal.Miller qualified as Miller
import Hekhal.Minibuffer qualified as Minibuffer
import Hekhal.Monad qualified as Monad
import Hekhal.Page qualified as Page
import Hekhal.Prompt qualified as Prompt
import Hekhal.Shell qualified as Shell
import Hekhal.Shell.Pages qualified as Modes
import Hekhal.Statement qualified as Statement
import Hekhal.StatusLine qualified as StatusLine
import Hekhal.Terminal qualified as Terminal
import Hekhal.Terminal.Graphics qualified as Graphics
import Hekhal.Terminal.Screen (Colors (..), Glyph (..), Screen (..), compose, select, transition)
import Hekhal.Terminal.Widget
import Hekhal.Text hiding (cursorOf, editing)
import Hekhal.View (Color (..), CursorLook (..), CursorShape (..), Layer (..), Picture (..), Pixels (..), Placement (..), Rectangle (..), Span (..), Style (..), View (..), plainStyle, thinCursor)
import Hekhal.Window (Window)
import Hekhal.Window qualified as Window
import Replumb.Code qualified as Code
import Replumb.Complete qualified as Complete
import Replumb.Completion (initials)
import Replumb.Diff qualified as Diff
import Replumb.Display qualified as Display
import Replumb.Files qualified as ReplumbFiles
import Replumb.Generation (Generation (..), searchIndexFile)
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.REPL.Statement (ExecResult (..))
import Replumb.Scope qualified as Scope
import System.Environment (getArgs, getEnvironment, getExecutablePath, lookupEnv, setEnv, unsetEnv)

newtype Prose = Prose Text
    deriving (Show)

instance Arbitrary Prose where
    arbitrary = Prose . Text.concat <$> listOf1 piece
      where
        piece = oneof [word, spaces, locator]
        word = Text.pack <$> listOf1 (elements ("abcdefghijklmnopqrstuvwxyzABC-—.,:\t\r\ESC\NUL\DEL\x200b\x0301" :: String))
        spaces = (`Text.replicate` " ") <$> choose (1, 4)
        locator = elements ["日本語テキストの長い単語", "👍🏽👍🏽👍🏽", "/srv/git/alice/hekhal.git/objects/pack", "https://example.org/a/b?c=d&e=f", "camelCaseIdentifierThatIsLong", "extraordinarilylongunbreakablewordwithoutanymarks"]

transparent :: Layout -> Positive Int -> Prose -> Property
transparent layout (Positive wanted) (Prose line) =
    counterexample ("width " <> show width) $
        counterexample "columns are not increasing" (increasing shown)
            .&&. counterexample "a column that isn't a space is missing" (all (\k -> k `elem` shown || Text.index line k == ' ') [0 .. Text.length line - 1])
            .&&. counterexample ("added " <> show added) (all (`elem` ("- " :: String)) added)
            .&&. counterexample ("row widths " <> show (map rowWidth rows)) (all ((<= width) . rowWidth) rows)
  where
    width = 5 + wanted `mod` 100
    rows = layout width line
    shown = mapMaybe (.column) (concat rows)
    increasing ks = and (zipWith (<) ks (drop 1 ks))
    added = [c.character | c <- concat rows, c.column == Nothing]

shownCharactersAreTheLines :: Layout -> Positive Int -> Prose -> Property
shownCharactersAreTheLines layout (Positive wanted) (Prose line) =
    Text.filter (/= ' ') (Text.pack [c.character | c <- concat rows, c.column /= Nothing]) === Text.filter (/= ' ') line
  where
    rows = layout (5 + wanted `mod` 100) line

data Scene = Scene {tree :: Widget, cursor :: Window}

scene :: Widget -> Focus -> Scene
scene tree focus = Scene tree (Window.window focus)

instance HasField "focus" Scene Focus where
    getField s = s.cursor.focus

instance HasField "mode" Scene Mode where
    getField s = s.cursor.mode

instance HasField "register" Scene Register where
    getField s = s.cursor.register

instance HasField "extending" Scene Bool where
    getField s = s.cursor.extending

instance HasField "notice" Scene Text where
    getField s = s.cursor.notice

instance HasField "widgetAnchor" Scene (Maybe Path) where
    getField s = s.cursor.widgetAnchor

onCursor :: (Window -> Window) -> Scene -> Scene
onCursor f s = Scene s.tree (f s.cursor)

focusedOn :: Focus -> Scene -> Scene
focusedOn focus = onCursor (\w -> w{Window.focus = focus})

handleKey :: Int -> Int -> Key -> [Modifier] -> Scene -> (Scene, Maybe Text)
handleKey width height key modifiers s = let (moved, submitted) = Window.handleKey s.tree width height key modifiers s.cursor in (Scene s.tree moved, submitted)

handleRepeat :: Int -> Int -> Key -> [Modifier] -> Scene -> (Scene, Maybe Text)
handleRepeat width height key modifiers s = let (moved, submitted) = Window.handleRepeat s.tree width height key modifiers s.cursor in (Scene s.tree moved, submitted)

frame :: Int -> Int -> Scene -> Window.Frame
frame width height s = Window.frame s.tree width height s.cursor

drawWindow :: Int -> Int -> Scene -> ([[Span]], [(Path, Rectangle)])
drawWindow width height s = Window.drawWindow s.tree width height s.cursor

reveal :: Int -> Int -> Scene -> Scene
reveal width height s = onCursor (Window.reveal s.tree width height) s

scroll :: Int -> Int -> Int -> Scene -> Scene
scroll width height rows s = onCursor (Window.scroll s.tree width height rows) s

handleRelease :: Key -> [Modifier] -> Scene -> Scene
handleRelease key modifiers = onCursor (Window.handleRelease key modifiers)

coveredLeaves :: Scene -> [Path]
coveredLeaves s = Window.coveredLeaves s.tree s.cursor

windowScroll :: Int -> Int -> Scene -> Maybe (Int, Int, Int)
windowScroll width height s = Window.windowScroll s.tree width height s.cursor

unfocused :: Bool -> Scene -> Scene
unfocused focused = onCursor (Window.unfocused focused)

modeName :: Scene -> Text
modeName s = Window.modeName s.cursor

cellsScene :: Cells.Cells -> Scene
cellsScene cells = Scene (Cells.tree cells) (Cells.window cells)

leafAt :: Path -> Scene -> Maybe Cursored
leafAt path s = Window.textAt s.tree path s.cursor

withState :: Path -> (TextState -> TextState) -> Scene -> Scene
withState path f s = onCursor (\w -> w{Window.texts = Map.insert path (f (maybe (error "no text there") (.state) (Window.textAt s.tree path w))) w.texts}) s

selecting :: Path -> Selection -> Scene -> Scene
selecting path selection = withState path (\st -> st{selection = selection})

firstText :: Path
firstText = [Coordinates (Number 0) 0]

pressKey :: Key -> [Modifier] -> Scene -> (Scene, Maybe Text)
pressKey = handleKey 80 24

typed :: String -> Scene -> Scene
typed text w = case text of
    '~' : c : rest -> typed rest (fst (pressKey (KChar c) [MAlt] w))
    c : rest -> typed rest (fst (pressKey (KChar c) [] w))
    [] -> w

editorWindow :: Scene
editorWindow = onCursor (\w -> w{Window.mode = Insert}) (scene (stack False [Leaf (textWidget Justified False "hello there"), Leaf (textWidget Wrapped True "")]) (InText [Coordinates (Number 1) 0]))

submitsWhatWasTyped :: Property
submitsWhatWasTyped = snd (pressKey KEnter [] (typed "hi there" editorWindow)) === Just "hi there"

movingOffTheTopOfTheEditorGoesToTheText :: Property
movingOffTheTopOfTheEditorGoesToTheText = (fst (pressKey (KChar 'k') [] (fst (pressKey KEsc [] editorWindow)))).focus === InText [Coordinates (Number 0) 0]

-- | Runs the properties; with `--server`, the server of the tests' own program, which `windowsAreSessionsOfOneProcessWithTheirOwnDirectories` starts.
main :: IO ()
main =
    getArgs >>= \case
        "--server" : _ -> Environment.run (Just directoryApp)
        _ -> lookupEnv "HEKHAL_TESTS_PART" >>= maybe runParts (runProperties . read)

processes :: Int
processes = 8

-- | Runs the properties in several processes, for their time and memory: the sessions that the properties make stay in the heap. What each says is shown whole, once it ends.
runParts :: IO ()
runParts = do
    executable <- getExecutablePath
    arguments <- getArgs
    environment <- getEnvironment
    showing <- newMVar ()
    codes <- Async.forConcurrently [0 .. processes - 1] \part ->
        Process.withCreateProcess (Process.proc executable arguments){Process.env = Just (("HEKHAL_TESTS_PART", show part) : environment), Process.std_out = Process.CreatePipe} \_ output _ process -> do
            said <- foldMap ByteString.hGetContents output
            withMVar showing \() -> ByteString.putStr said
            Process.waitForProcess process
    unless (all (== ExitSuccess) codes) exitFailure

inplacePackageDatabase :: IO ()
inplacePackageDatabase = do
    versions <- Directory.doesDirectoryExist "dist-newstyle/packagedb" >>= \exists -> if exists then Directory.listDirectory "dist-newstyle/packagedb" else pure []
    found <- filterM Directory.doesDirectoryExist ("dist/package.conf.inplace" : map ("dist-newstyle/packagedb" </>) versions)
    absolute <- traverse Directory.makeAbsolute found
    existing <- lookupEnv "GHC_PACKAGE_PATH"
    setEnv "GHC_PACKAGE_PATH" (intercalate ":" (absolute <> [fromMaybe "" existing]))

runProperties :: Int -> IO ()
runProperties part = do
    inplacePackageDatabase
    -- some change what the whole process has
    setEnv "TASTY_NUM_THREADS" "1"
    defaultMain . testGroup "hekhal" . map snd . filter ((== part) . (`mod` processes) . fst) . zip [0 ..] $
        [ named "transparent justify" (transparent justify)
        , named "transparent wrap" (transparent wrap)
        , named "shownCharactersAreTheLines justify" (shownCharactersAreTheLines justify)
        , named "shownCharactersAreTheLines wrap" (shownCharactersAreTheLines wrap)
        , named "submitsWhatWasTyped" (submitsWhatWasTyped)
        , named "movingOffTheTopOfTheEditorGoesToTheText" (movingOffTheTopOfTheEditorGoesToTheText)
        , named "downMovesByRowsOfAWrappedLine" (downMovesByRowsOfAWrappedLine)
        , namedWith 1 "aLongHistoryKeepsNoLayoutOfWhatIsNotShown" aLongHistoryKeepsNoLayoutOfWhatIsNotShown
        , named "motionsSelectObjects" (motionsSelectObjects)
        , named "cuttingAndPasting" (cuttingAndPasting)
        , named "insertingFromEitherEndAndMatchingBracketMotion" (insertingFromEitherEndAndMatchingBracketMotion)
        , named "alternativesAndModes" (alternativesAndModes)
        , named "selectionCoversJustifiedSpaces" (selectionCoversJustifiedSpaces)
        , named "collapsedTextEndsInAnEllipsis" (collapsedTextEndsInAnEllipsis)
        , named "enterInATextMovesDown" (enterInATextMovesDown)
        , named "aCollapsedTextIsOneStop" (aCollapsedTextIsOneStop)
        , named "aFloatScrollsToTheChosenRow" (aFloatScrollsToTheChosenRow)
        , named "aFloatsScrollAndCursorAreIndependent" (aFloatsScrollAndCursorAreIndependent)
        , named "onlyTheFocusedSurfaceDrawsItsCursor" (once onlyTheFocusedSurfaceDrawsItsCursor)
        , named "scrollingKeysScrollAndKeepTheCursorInView" (scrollingKeysScrollAndKeepTheCursorInView)
        , named "deleteIsX" (deleteIsX)
        , named "terminalInputIsParsed" (terminalInputIsParsed)
        , named "incompleteInputWaits" (incompleteInputWaits)
        , named "screenOnlyChanges" (screenOnlyChanges)
        , named "picturesAreEncoded" (picturesAreEncoded)
        , named "once clipboardGoesToAProgram" (once clipboardGoesToAProgram)
        , named "once clipboardIsTheDesktops" (once clipboardIsTheDesktops)
        , namedWith 2000 "terminalShowsTheScreen" terminalShowsTheScreen
        , named "holdingSelects" (holdingSelects)
        , named "markdownMarksAreGone" (markdownMarksAreGone)
        , named "haskellTokensAreTold" (haskellTokensAreTold)
        , named "statementsHaveNoMarks" (statementsHaveNoMarks)
        , named "aStatementsTimeIsFlushRight" (aStatementsTimeIsFlushRight)
        , named "openStatementsArePadded" (openStatementsArePadded)
        , named "aStatementIsPaddedWhenAnyPartIsOpenAndOnlyThen" aStatementIsPaddedWhenAnyPartIsOpenAndOnlyThen
        , named "anAutomaticallyOpenOutputLeavesTheCommandCollapsed" anAutomaticallyOpenOutputLeavesTheCommandCollapsed
        , named "aStatementsOutputsOpenOneByOneAndAllAtOnce" aStatementsOutputsOpenOneByOneAndAllAtOnce
        , named "eachOutputHasItsOwnDefault" eachOutputHasItsOwnDefault
        , named "aRunningStatementSpinsInItsStamp" (aRunningStatementSpinsInItsStamp)
        , named "anOutputLeavesTwoColumnsAtItsRight" anOutputLeavesTwoColumnsAtItsRight
        , named "once runningStatementsAreAboveFinishedOnes" (once runningStatementsAreAboveFinishedOnes)
        , named "once theCursorStaysOnItsCellWhenItsStatementFinishes" (once theCursorStaysOnItsCellWhenItsStatementFinishes)
        , named "once theInfoOfACandidateKeepsItsLines" (once theInfoOfACandidateKeepsItsLines)
        , named "aCollapsedOutputShowsItsSummary" aCollapsedOutputShowsItsSummary
        , named "selectingAStatementSelectsItsGutter" (selectingAStatementSelectsItsGutter)
        , named "selectionsAreDrawnByOneRuleWhateverIsSelected" selectionsAreDrawnByOneRuleWhateverIsSelected
        , named "highlightingKeepsEveryCharacter" (highlightingKeepsEveryCharacter)
        , named "theMinibufferHighlightsWhatIsTyped" (theMinibufferHighlightsWhatIsTyped)
        , named "once historyHighlightsItsCommands" (once historyHighlightsItsCommands)
        , named "textFlowsAroundTheStamp" (textFlowsAroundTheStamp)
        , named "once textFlowsAroundTheStampAt52Wrapped" (once (textFlowsAroundTheStampAt 52 Wrapped))
        , named "selectingByRowsStaysInTheText" (selectingByRowsStaysInTheText)
        , named "wordsGoOnIntoTheNextText" (wordsGoOnIntoTheNextText)
        , named "aMotionWithNowhereToGoStaysAsABar" (aMotionWithNowhereToGoStaysAsABar)
        , named "theGapsOfASelectionAcrossWidgetsAreSelected" (theGapsOfASelectionAcrossWidgetsAreSelected)
        , named "movingBetweenWidgetsKeepsTheDepth" (movingBetweenWidgetsKeepsTheDepth)
        , named "aGutterIsSelectedWithTheWholeCellAndNotWithAnOutput" (aGutterIsSelectedWithTheWholeCellAndNotWithAnOutput)
        , named "selectingAcrossMarkdownBlocks" (selectingAcrossMarkdownBlocks)
        , named "selectingByRowsNeverLeavesEarly" (selectingByRowsNeverLeavesEarly)
        , named "selectingExtendsFromTheColumnOfTheRightEnd" (selectingExtendsFromTheColumnOfTheRightEnd)
        , named "selectionsStraddleWidgets" (selectionsStraddleWidgets)
        , named "widgetsAreSelectedLikeText" (widgetsAreSelectedLikeText)
        , named "movingByRowsKeepsTheColumn" (movingByRowsKeepsTheColumn)
        , namedWith 3000 "movingByRowsRemembersTheColumn" movingByRowsRemembersTheColumn
        , named "theCursorStopsOnAPicture" theCursorStopsOnAPicture
        , named "picturesShowWhereTheyAreNotCovered" picturesShowWhereTheyAreNotCovered
        , named "scrollingPushesTheCursorAlongInATallText" scrollingPushesTheCursorAlongInATallText
        , named "scrollingGoesOnPastAWholeTallWidget" scrollingGoesOnPastAWholeTallWidget
        , named "aSelectedPictureHasABarInTheGutter" aSelectedPictureHasABarInTheGutter
        , named "everyTextTakesTheSameVerbs" everyTextTakesTheSameVerbs
        , named "environmentRunsTheApp" (once environmentRunsTheApp)
        , named "once environmentReportsTheBuildAsNotices" (once environmentReportsTheBuildAsNotices)
        , named "once aWindowStartedAfterTheBuildShowsNoBuildNotice" (once aWindowStartedAfterTheBuildShowsNoBuildNotice)
        , named "environmentShowsWhyTheRCModuleCouldNotBeBuilt" (once environmentShowsWhyTheRCModuleCouldNotBeBuilt)
        , named "aServerGivesEachClientASessionOfItsOwn" (once aServerGivesEachClientASessionOfItsOwn)
        , named "aSupersededServerReturnsOnceItsLastWindowCloses" (once aSupersededServerReturnsOnceItsLastWindowCloses)
        , named "aServerIsNotRetiredByTheOneItSupersedes" (once aServerIsNotRetiredByTheOneItSupersedes)
        , named "clientsKnowWhenTheServerGoes" (once clientsKnowWhenTheServerGoes)
        , named "eachBuildsServerHasASocketOfItsOwn" (once eachBuildsServerHasASocketOfItsOwn)
        , named "aTerminalTakenAgainAfterItWasGivenBackHearsItsKeys" (once aTerminalTakenAgainAfterItWasGivenBackHearsItsKeys)
        , named "windowsAreSessionsOfOneProcessWithTheirOwnDirectories" (once windowsAreSessionsOfOneProcessWithTheirOwnDirectories)
        , named "aWindowRunsProgramsOnItsClientsPathWhateverTheServersIs" (once aWindowRunsProgramsOnItsClientsPathWhateverTheServersIs)
        , named "aServerLoadsTheRCModuleOfItsFlagAndAWindowsProgramsKeepTheirOwnConfigurationHome" (once aServerLoadsTheRCModuleOfItsFlagAndAWindowsProgramsKeepTheirOwnConfigurationHome)
        , named "aServerThatJustStartedLoadsTheRCModuleOfItsOwnEnvironment" (once aServerThatJustStartedLoadsTheRCModuleOfItsOwnEnvironment)
        , named "aClientGivesUpOnAServerThatSaysNothing" (once aClientGivesUpOnAServerThatSaysNothing)
        , named "aFrameThatIsTooLargeOrNotAMessageIsAnIOError" (once aFrameThatIsTooLargeOrNotAMessageIsAnIOError)
        , named "aServerKeepsRelayingAfterAnUnexpectedHandedBack" (once aServerKeepsRelayingAfterAnUnexpectedHandedBack)
        , named "historySurvivesARestart" (once historySurvivesARestart)
        , named "picturesTakeTheirRows" (picturesTakeTheirRows)
        , named "copyingAWholeWidget" (copyingAWholeWidget)
        , named "renderNodesAreKeptUntilTheirContentChanges" (renderNodesAreKeptUntilTheirContentChanges)
        , named "selectionsCanBeInvisible" (selectionsCanBeInvisible)
        , named "anUnfocusedSelectionKeepsTheTextsLook" (anUnfocusedSelectionKeepsTheTextsLook)
        , named "aDimmedTextDimsItsMarkerAndHeading" aDimmedTextDimsItsMarkerAndHeading
        , named "insertingAroundTheSelection" (insertingAroundTheSelection)
        , named "modeIsOneCharacter" (modeIsOneCharacter)
        , named "undoIsNotYet" (undoIsNotYet)
        , named "initialsOfNames" (initialsOfNames)
        , named "once logStaysResponsive" (once logStaysResponsive)
        , named "aViewportIsASliceOfTheFullLayout" aViewportIsASliceOfTheFullLayout
        , named "withMaxSuccess 300 measuredHeightsStayTheRightOnes" (withMaxSuccess 300 measuredHeightsStayTheRightOnes)
        , named "once hundredCellsMoveAndDrawQuickly" (once (cellsMoveAndDrawQuickly 100))
        , named "once tenThousandCellsMoveAndDrawQuickly" (once (cellsMoveAndDrawQuickly 10_000))
        , named "withMaxSuccess 100 selectionsFollowTheirRowsWhenRowsMove" (withMaxSuccess 100 selectionsFollowTheirRowsWhenRowsMove)
        , named "once aTextKeepsItsSelectionClampedWhileItsRowIsThere" (once aTextKeepsItsSelectionClampedWhileItsRowIsThere)
        , named "withMaxSuccess 200 cellsShowWhatTheyAreAfterAnyKeys" (withMaxSuccess 200 cellsShowWhatTheyAreAfterAnyKeys)
        , named "minibufferTypesAndCompletes" (minibufferTypesAndCompletes)
        , named "minibufferErasesByWordsAndKeepsItsParenthesis" minibufferErasesByWordsAndKeepsItsParenthesis
        , named "minibufferHasAHistory" (minibufferHasAHistory)
        , named "deletingTheOpeningParenthesisCloses" (deletingTheOpeningParenthesisCloses)
        , named "upFromTheMessageSelectsTheLog" (upFromTheMessageSelectsTheLog)
        , named "once (largeParagraphIsLaidOutInTime justify)" (once (largeParagraphIsLaidOutInTime justify))
        , named "withMaxSuccess 500 anyKeysAtAnySizeDrawWithoutFailing" (withMaxSuccess 500 anyKeysAtAnySizeDrawWithoutFailing)
        , named "once aProgramTakesTheClientsTerminalThroughTheServer" (once aProgramTakesTheClientsTerminalThroughTheServer)
        , named "once environmentReloadsTheRCModuleWhenItsFileChanges" (once environmentReloadsTheRCModuleWhenItsFileChanges)
        , named "once environmentReadsTheRCModuleOnceItsWriterHasClosedIt" (once environmentReadsTheRCModuleOnceItsWriterHasClosedIt)
        , named "minibufferOpensInInsertMode" minibufferOpensInInsertMode
        , named "haskellLinesAfterANewlineAreIndentedByADrawnSpace" haskellLinesAfterANewlineAreIndentedByADrawnSpace
        , named "arrowKeysMoveTheCursorWhileInserting" arrowKeysMoveTheCursorWhileInserting
        , named "once aMarkdownValueIsSetFlushToBothEdges" (once aMarkdownValueIsSetFlushToBothEdges)
        , named "once historyShowsTheStatementsRunAsCells" (once historyShowsTheStatementsRunAsCells)
        , named "once enterTogglesACellOpenOrCollapsed" (once enterTogglesACellOpenOrCollapsed)
        , named "once cellsRunAgainAndEditedCommandsRunAsNewCells" (once cellsRunAgainAndEditedCommandsRunAsNewCells)
        , named "millerWidthsAreThreeSeventhsFocusedAndTwoSeventhsOthers" millerWidthsAreThreeSeventhsFocusedAndTwoSeventhsOthers
        , named "once chdirMovesTheWorkingDirectoryInMillerColumns" (once chdirMovesTheWorkingDirectoryInMillerColumns)
        , named "once chdirColumnsStayOpenWhileStatementsRun" (once chdirColumnsStayOpenWhileStatementsRun)
        , named "once chdirListsPathsLikeLs" (once chdirListsPathsLikeLs)
        , named "once chdirPreviewsGoAsDeepAsTheScreenShows" (once chdirPreviewsGoAsDeepAsTheScreenShows)
        , named "once tabListsPathsAsLsDoes" (once tabListsPathsAsLsDoes)
        , named "once lsSetsPathsInColumnsOfWidgetsThatEnterBrowses" (once lsSetsPathsInColumnsOfWidgetsThatEnterBrowses)
        , named "once anEmptyHistoryShowsNothingSelected" (once anEmptyHistoryShowsNothingSelected)
        , named "once statementsShowTablesAlignedAndDiffsColoured" (once statementsShowTablesAlignedAndDiffsColoured)
        , named "once statementsHighlightHaskellAlsoInTheCellsOfAColumn" (once statementsHighlightHaskellAlsoInTheCellsOfAColumn)
        , named "once theWheelPushesTheCursorAlong" (once theWheelPushesTheCursorAlong)
        , named "once theWheelScrollsByLessThanACell" (once theWheelScrollsByLessThanACell)
        , named "once thePageScrollsUnderTheMinibuffer" (once thePageScrollsUnderTheMinibuffer)
        , named "once aPagePastItsEndStaysWhereItIs" (once aPagePastItsEndStaysWhereItIs)
        , named "once scrollingAwayFromAProgramStopsTypingToIt" (once scrollingAwayFromAProgramStopsTypingToIt)
        , named "once theWheelGoesToAProgramOnTheAlternateScreen" (once theWheelGoesToAProgramOnTheAlternateScreen)
        , named "once theWheelsBytesScrollPastTheEnd" (once theWheelsBytesScrollPastTheEnd)
        , named "scrollingKeepsTheCursorInSight" scrollingKeepsTheCursorInSight
        , named "scrollingEndsWithTheLastLineAtTheTop" scrollingEndsWithTheLastLineAtTheTop
        , named "aPageThatShrinksIsNotPastItsEnd" aPageThatShrinksIsNotPastItsEnd
        , named "scrollingAwayFromADraftLeavesItToGoBackTo" scrollingAwayFromADraftLeavesItToGoBackTo
        , named "scrollingExtendsASelection" scrollingExtendsASelection
        , named "once statementsRunAtOnceAndTabCompletesWhileOneRuns" (once statementsRunAtOnceAndTabCompletesWhileOneRuns)
        , named "once aKeyTypedOnTheTerminalReachesTheLink" (once aKeyTypedOnTheTerminalReachesTheLink)
        , named "once aRunningStatementShowsWhatItPrintsInItsCell" (once aRunningStatementShowsWhatItPrintsInItsCell)
        , named "once aStatementsOutputIsOneBlockAndEachValueIsItsOwn" (once aStatementsOutputIsOneBlockAndEachValueIsItsOwn)
        , named "once outputNoStatementOwnsIsACellOfItsOwn" (once outputNoStatementOwnsIsACellOfItsOwn)
        , named "once aProgramsRowAsWideAsItsTerminalIsOneRowOfItsCell" (once aProgramsRowAsWideAsItsTerminalIsOneRowOfItsCell)
        , named "once printedProgressOverwritesItselfAndEndsWithoutABlankLine" (once printedProgressOverwritesItselfAndEndsWithoutABlankLine)
        , named "once printedColoursAreDrawn" (once printedColoursAreDrawn)
        , named "once aStatementThatPrintsNothingHasNoOutputWidget" (once aStatementThatPrintsNothingHasNoOutputWidget)
        , named "once aCharacterSplitBetweenTwoChunksOfOutputIsOneCharacter" (once aCharacterSplitBetweenTwoChunksOfOutputIsOneCharacter)
        , named "aStreamIsWhatATerminalWithNoScreenShows" aStreamIsWhatATerminalWithNoScreenShows
        , named "aStreamKeepsTheFirstAndLastLinesOfWhatItIsWritten" aStreamKeepsTheFirstAndLastLinesOfWhatItIsWritten
        , named "aNameTooLongForTheStatusLineIsCutWithAnEllipsis" aNameTooLongForTheStatusLineIsCutWithAnEllipsis
        , named "once aStatementThatPrintsALotEndsAndShowsItsStart" (once aStatementThatPrintsALotEndsAndShowsItsStart)
        , named "once aStatementPrintsOnWhileTheWindowDraws" (once aStatementPrintsOnWhileTheWindowDraws)
        , named "once aStatementStoppedWhilePrintingLeavesTheOthersTheirOutput" (once aStatementStoppedWhilePrintingLeavesTheOthersTheirOutput)
        , named "once aStatementOfAnotherWindowIsNotACellOfThisOne" (once aStatementOfAnotherWindowIsNotACellOfThisOne)
        , named "once theMinibufferRecallsWhatAnotherWindowRan" (once theMinibufferRecallsWhatAnotherWindowRan)
        , named "once theSpinnerOfARunningStatementTurns" (once theSpinnerOfARunningStatementTurns)
        , named "once theHistoryViewIsAPageOfItsOwn" (once theHistoryViewIsAPageOfItsOwn)
        , named "once selectingTheOutputOfACellCopiesIt" (once selectingTheOutputOfACellCopiesIt)
        , named "once anAppCanAddAMode" (once anAppCanAddAMode)
        , named "once theMinibufferSeesReplumbAndTakesImportsAndBindings" (once theMinibufferSeesReplumbAndTakesImportsAndBindings)
        , named "once tabCompletesModulesInImportsAndPaths" (once tabCompletesModulesInImportsAndPaths)
        , named "once tabCompletesFromTheDirectoryTheREPLIsIn" (once tabCompletesFromTheDirectoryTheREPLIsIn)
        , named "once tabCompletesGlobArguments" (once tabCompletesGlobArguments)
        , named "once tabCompletesModuleNamesInStrings" (once tabCompletesModuleNamesInStrings)
        , named "once tabCompletesQuotedNamesAndTheEmptyList" (once tabCompletesQuotedNamesAndTheEmptyList)
        , named "once aHaskellResultHasEachLineAtTheSameColumn" (once aHaskellResultHasEachLineAtTheSameColumn)
        , named "once aProgramOnTheTerminalRedrawsItsCellInPlace" (once aProgramOnTheTerminalRedrawsItsCellInPlace)
        , named "once aProgramOnTheTerminalHasColours" (once aProgramOnTheTerminalHasColours)
        , named "once aTerminalCellIsShownSelectedLikeAnyWidget" (once aTerminalCellIsShownSelectedLikeAnyWidget)
        , named "once aTerminalIsDrawnFocusedOrNotLikeAnyWidget" (once aTerminalIsDrawnFocusedOrNotLikeAnyWidget)
        , named "once aRunningTerminalIsCollapsedLikeAnyOutput" (once aRunningTerminalIsCollapsedLikeAnyOutput)
        , named "once everyProgramOfAStatementShowsInItsCell" (once everyProgramOfAStatementShowsInItsCell)
        , named "once anAlternateScreenProgramLeavesNoOutputRow" (once anAlternateScreenProgramLeavesNoOutputRow)
        , named "once aTerminalStatementEndsWhateverItPrints" (once aTerminalStatementEndsWhateverItPrints)
        , named "once outputOfOnlyBlankLinesShowsNoOutputRow" (once outputOfOnlyBlankLinesShowsNoOutputRow)
        , named "once runningACommandReopensTheMinibuffer" (once runningACommandReopensTheMinibuffer)
        , named "once enteringACellWithARunningTerminalSelectsLikeAnyCell" (once enteringACellWithARunningTerminalSelectsLikeAnyCell)
        , named "once aRunningCellIsOpenWithPaddingUntilItIsCollapsed" (once aRunningCellIsOpenWithPaddingUntilItIsCollapsed)
        , named "once typedKeysGoToTheProgramOnTheTerminalUntilTheLeaveKey" (once typedKeysGoToTheProgramOnTheTerminalUntilTheLeaveKey)
        , named "once aTerminalWidgetIsSelectedAsAWholeOrEnteredLikeAText" (once aTerminalWidgetIsSelectedAsAWholeOrEnteredLikeAText)
        , named "once controlCInterruptsTheProgramNotTheShell" (once controlCInterruptsTheProgramNotTheShell)
        , named "once controlCAfterLeavingTheCellStillInterruptsTheProgram" (once controlCAfterLeavingTheCellStillInterruptsTheProgram)
        , named "once controlCOnASelectedTerminalCellStopsTheCommand" (once controlCOnASelectedTerminalCellStopsTheCommand)
        , named "once controlCNeverEndsTheShell" (once controlCNeverEndsTheShell)
        , named "once controlCOnACellThatIsNotRunningDoesNothing" (once controlCOnACellThatIsNotRunningDoesNothing)
        , named "theLatestCommandsAreOpenUntilPushedOut" theLatestCommandsAreOpenUntilPushedOut
        , named "aCommandOpenedOrCollapsedByHandKeepsThatWhenPushedOut" aCommandOpenedOrCollapsedByHandKeepsThatWhenPushedOut
        , named "once movingUpFromTheFirstCellEntersTheMinibufferAndDownLeavesIt" (once movingUpFromTheFirstCellEntersTheMinibufferAndDownLeavesIt)
        , named "once movingUpWithinTheCellsOrTypingToAProgramDoesNotEnterTheMinibuffer" (once movingUpWithinTheCellsOrTypingToAProgramDoesNotEnterTheMinibuffer)
        , named "once closingTheWindowStopsWhatRunsInIt" (once closingTheWindowStopsWhatRunsInIt)
        , named "once overlappingCommandsKeepTheirOwnOutput" (once overlappingCommandsKeepTheirOwnOutput)
        , named "once aProgramOnTheAlternateScreenHasTheWholeWindow" (once aProgramOnTheAlternateScreenHasTheWholeWindow)
        , named "once theCursorOfAProgramOnTheTerminalIsTheProgramsOwn" (once theCursorOfAProgramOnTheTerminalIsTheProgramsOwn)
        , named "once aFinishedProgramKeepsLittleMoreThanItsText" (once aFinishedProgramKeepsLittleMoreThanItsText)
        , named "once anHourOfARunningStatementThatIsNotDrawnKeepsNothing" (once anHourOfARunningStatementThatIsNotDrawnKeepsNothing)
        , named "once aProgramOnTheAlternateScreenIsPassedThroughToTheTerminal" (once aProgramOnTheAlternateScreenIsPassedThroughToTheTerminal)
        , named "once theTerminalIsToldTheShapeOfTheCursor" (once theTerminalIsToldTheShapeOfTheCursor)
        , named "once theProgramOnTheTerminalIsToldTheSizeOfTheWindow" (once theProgramOnTheTerminalIsToldTheSizeOfTheWindow)
        , named "once aFinishedTerminalOpensAndCollapsesLikeAnyOutput" (once aFinishedTerminalOpensAndCollapsesLikeAnyOutput)
        , named "once aFinishedTerminalIsTextToMoveInAndCopyFrom" (once aFinishedTerminalIsTextToMoveInAndCopyFrom)
        , named "once anOpenRunningTerminalShowsAllItsRows" (once anOpenRunningTerminalShowsAllItsRows)
        , named "keysAreWrittenAsInVi" keysAreWrittenAsInVi
        , named "keysAreShownAsTheyAreWritten" keysAreShownAsTheyAreWritten
        , named "malformedKeysAreAnErrorThatSaysWhatIsWrong" malformedKeysAreAnErrorThatSaysWhatIsWrong
        , named "once shiftedKeysWithoutAShiftedMeaningActUnshifted" (once shiftedKeysWithoutAShiftedMeaningActUnshifted)
        , named "once aModalPageHearsShift" (once aModalPageHearsShift)
        , named "once aBindingTakesTheKeysOfItsModeOnly" (once aBindingTakesTheKeysOfItsModeOnly)
        , named "once aBindingOfTheUserReplacesOneOfTheDefaults" (once aBindingOfTheUserReplacesOneOfTheDefaults)
        , named "once theStatusLineShowsSpaceAsSpc" (once theStatusLineShowsSpaceAsSpc)
        , named "once aBindingCanAddAPageToTheShell" (once aBindingCanAddAPageToTheShell)
        , named "once aBindingCanGiveEveryPageAnEvent" (once aBindingCanGiveEveryPageAnEvent)
        , named "once aGenerationBuiltForTheModuleReplacesTheOnesBeforeInTheStore" (once aGenerationBuiltForTheModuleReplacesTheOnesBeforeInTheStore)
        , named "once anRCModuleWithoutMainBindsNothing" (once anRCModuleWithoutMainBindsNothing)
        , named "once theGenerationAProgramBuildsForNixHasItsSearchIndexAndOneBuiltAsTheFileChangesDoesNot" (once theGenerationAProgramBuildsForNixHasItsSearchIndexAndOneBuiltAsTheFileChangesDoesNot)
        , named "once theGenerationTheEnvironmentNamesIsLoadedOnlyForTheModuleItWasBuiltFrom" (once theGenerationTheEnvironmentNamesIsLoadedOnlyForTheModuleItWasBuiltFrom)
        ]

largeParagraphIsLaidOutInTime :: Layout -> Property
largeParagraphIsLaidOutInTime layout = ioProperty do
    let line = Text.unwords (take 10000 (cycle ["the", "quick", "brown", "fox", "jumps", "over", "lazy", "dog's", "extraordinarily", "/usr/lib/x"]))
    done <- timeout 10_000_000 (evaluate (length (layout 80 line)))
    pure (counterexample "took over ten seconds" (done /= Nothing))

data Keys = Keys Int Focus [(Key, [Modifier])] Int Int
    deriving (Show)

instance Arbitrary Keys where
    arbitrary = Keys <$> choose (0, length fuzzedWindows - 1) <*> focus <*> listOf key' <*> size <*> size
      where
        coordinates = Coordinates . Number <$> choose (-2, 6) <*> choose (-2, 4)
        focus = oneof [OnWidget <$> listOf coordinates, InText <$> listOf coordinates]
        size = frequency [(3, choose (0, 4)), (6, choose (5, 120)), (1, choose (121, 400))]
        key' =
            frequency
                [ (10, (\c -> (KChar c, [])) <$> elements ("hjklwebWEgG0^$fFtT;:iaIAoO123 x-" :: String))
                , (3, (\c -> (KChar c, [MAlt])) <$> elements ("hjklwebWE$0" :: String))
                , (3, (\k -> (k, [])) <$> elements [KEsc, KEnter, KBS, KLeft, KRight, KUp, KDown])
                , (3, (\c -> (KChar c, [MCtrl])) <$> elements ("jk" :: String))
                , (1, pure (KEnter, [MAlt]))
                , (2, pure (KEnter, []))
                ]

decorated :: [(Flow, Maybe Text, Collapse, Text)]
decorated =
    [ (Markdown, Just "babab", Whole, "# Title\n\nSome **bold** and *emphasised* and `code` text, snake_case, **unclosed\n\n```haskell\nlet x = 1\n```\n\n- item one\n- item two")
    , (Markdown, Nothing, Whole, "")
    , (Justified, Nothing, Collapsed, "a tool call\nwith a second line\nand a third")
    , (Wrapped, Just "tool", Collapsed, Text.replicate 30 "long line of output ")
    , (Justified, Just "", Expanded, "x")
    ]

fuzzedWindows :: [Scene]
fuzzedWindows =
    [ fuzzedWindow
    , scene (Branch (Grid (positional [[row] | row <- sampleRows 30]) True False)) (OnWidget [Coordinates (Number 3) 0])
    , scene (Branch (Grid (positional [[row] | row <- sampleRows 30]) True True)) (InText [Coordinates (Number 3) 0, Coordinates (Number 1) 0])
    , scene (stack True [Leaf (textWidget Wrapped False "only")]) (OnWidget [Coordinates (Number 0) 0])
    , scene (stack True []) (OnWidget [Coordinates (Number 0) 0])
    , scene (Branch (Grid (positional []) False False)) (OnWidget [])
    , scene (Branch (Grid (positional [[]]) False False)) (OnWidget [])
    , scene (Leaf (textWidget Wrapped True "")) (InText [])
    ]

spacedLog :: [Widget] -> Widget
spacedLog leaves = Branch (Grid (positional [[leaf] | leaf <- leaves]) True True)

fuzzedWindow :: Scene
fuzzedWindow =
    scene
        ( stack
            False
            [ spacedLog ([Leaf (set collapseL collapse (textWidget flow False t){marker = Just '→', heading, stamp = "12:34", dimmed = collapse /= Whole}) | (flow, heading, collapse, t) <- decorated] <> [Leaf (textWidget Justified False t) | t <- ["", "one", "two words\n\nafter an empty line", Text.replicate 40 "long words in a row ", "/a/path/that/has/no/spaces/at/all/but/is/long", "tab\there\rcarriage \ESC[31mred\ESC[0m \x200b zero\x200bwidth", "日本語のテキスト and emoji 👍🏽 é́ combining", Text.replicate 30 "漢字 "]])
            , Branch (Grid (positional [[Leaf (textWidget Wrapped False "left\ncolumn"), Leaf (textWidget Wrapped False "right")]]) False False)
            , Leaf (textWidget Wrapped True "")
            ]
        )
        (InText [Coordinates (Number 2) 0])

anyKeysAtAnySizeDrawWithoutFailing :: Keys -> Property
anyKeysAtAnySizeDrawWithoutFailing (Keys which focus keys width height) = ioProperty do
    let start = focusedOn focus (fuzzedWindows !! which)
        step w (k, modifiers) = scroll width height 3 (reveal width height (fst (handleKey width height k modifiers w)))
        windows = scanl step start keys
        shown w = length (show (drawWindow width height w)) + length (show (windowScroll width height w))
    outcome <- try (evaluate (sum (map shown windows)))
    pure case outcome of
        Left failure -> counterexample (show (failure :: SomeException)) False
        Right _ -> property True

oneLong :: Scene
oneLong = scene (stack False [Leaf (textWidget Wrapped False (Text.unwords (replicate 12 "word")))]) (InText [Coordinates (Number 0) 0])

textWindow :: Bool -> Text -> (Int, Int) -> Scene
textWindow editable text (start, end) = selecting firstText (Selection start end) (scene (stack False [Leaf (textWidget Wrapped editable text)]) (InText firstText))

after :: Scene -> String -> (Text, (Text, Int))
after start keys = case leafAt [Coordinates (Number 0) 0] (typed keys start) of
    Just t -> (contents t.widget, (selectionContents t, t.state.selection.start))
    _ -> error "the text is gone"

selectedFrom :: Text -> (Int, Int) -> String -> (Text, Int)
selectedFrom text from keys = snd (after (textWindow False text from) keys)

quick, lines3 :: Text
quick = "the quick brown fox"
lines3 = "the quick brown\nfox jumps over\n\nlast"

motionCases :: [(Text, (Int, Int), String, (Text, Int))]
motionCases =
    [ (quick, (0, 1), "w", ("he ", 1))
    , (quick, (0, 1), "ww", ("quick ", 4))
    , (quick, (0, 1), "www", ("brown ", 10))
    , (quick, (0, 1), "wwww", ("fox", 16))
    , (quick, (0, 1), "wwwww", ("fox", 16))
    , (quick, (0, 1), "2w", ("he quick ", 1))
    , (quick, (4, 5), "w", ("uick ", 5))
    , (quick, (4, 9), "w", (" ", 9))
    , (quick, (4, 15), "w", (" ", 15))
    , (quick, (3, 4), "w", ("quick ", 4))
    , (quick, (4, 5), "W", ("the ", 0))
    , (quick, (8, 9), "W", ("quic", 4))
    , (quick, (4, 9), "W", ("the ", 0))
    , (quick, (0, 3), "W", ("the", 0))
    , (quick, (10, 11), "W", ("quick ", 4))
    , (quick, (4, 5), "0", ("the ", 0))
    , (quick, (0, 1), "0", ("t", 0))
    , (quick, (0, 1), "e", ("he", 1))
    , (quick, (4, 6), "e", ("ick", 6))
    , (quick, (4, 10), "w", ("brown ", 10))
    , (quick, (4, 5), "l", ("u", 5))
    , (quick, (4, 10), "~w", ("", 10))
    , (quick, (16, 19), "~w", ("", 19))
    , (quick, (0, 4), "~W", ("", 0))
    , (quick, (19, 19), "~w", ("", 19))
    , (quick, (0, 1), "fz", ("", 1))
    , (quick, (3, 4), "Fz", ("", 3))
    , (quick, (4, 6), "tk", ("ic", 6))
    , (quick, (4, 6), "tktk", ("", 8))
    , (quick, (4, 10), "e", ("brown", 10))
    , (quick, (5, 6), "w", ("ick ", 6))
    , (quick, (5, 6), "wW", ("qu", 4))
    , (quick, (4, 5), "Ww", ("quick ", 4))
    , (quick, (5, 6), "W", ("q", 4))
    , (quick, (0, 1), "ee", (" quick", 3))
    , (quick, (4, 5), "e", ("uick", 5))
    , (quick, (4, 9), "e", (" brown", 9))
    , (quick, (10, 11), "E", (" ", 9))
    , (quick, (4, 5), "E", (" ", 3))
    , (quick, (0, 1), "E", ("t", 0))
    , (quick, (4, 9), "~e", ("", 9))
    , (quick, (4, 5), "~E", (" q", 3))
    , (quick, (4, 5), "l", ("u", 5))
    , (quick, (4, 5), "h", (" ", 3))
    , (quick, (0, 1), "h", ("t", 0))
    , (quick, (18, 19), "l", ("x", 18))
    , (quick, (0, 1), "2l", ("he", 1))
    , (quick, (0, 1), "fq", ("he q", 1))
    , (quick, (0, 1), "tq", ("he ", 1))
    , (quick, (0, 1), "fx", ("he quick brown fox", 1))
    , (quick, (3, 4), "tq", ("", 4))
    , (quick, (16, 17), "Fe", ("e quick brown ", 2))
    , (quick, (16, 17), "Te", (" quick brown ", 3))
    , (lines3, (10, 11), "w", ("rown\n", 11))
    , (lines3, (12, 13), "l", ("w", 13))
    , (lines3, (14, 15), "l", ("n", 14))
    , (lines3, (4, 5), "$", ("uick brown", 5))
    , (lines3, (20, 21), "^", ("fox ", 16))
    , (lines3, (20, 21), "0", ("fox ", 16))
    , (lines3, (4, 5), "j", ("j", 20))
    , (lines3, (4, 9), "j", ("s", 24))
    , (lines3, (4, 10), "j", (" ", 25))
    , (lines3, (20, 21), "k", ("q", 4))
    , (lines3, (20, 21), "j", ("", 31))
    , (lines3, (20, 21), "jj", ("t", 35))
    , (quick, (4, 9), "~l", ("q", 4))
    , (quick, (4, 9), "~h", ("k", 8))
    , (quick, (4, 5), "~w", ("quick ", 4))
    , (quick, (4, 9), "~w", ("quick ", 4))
    , (quick, (4, 19), "~w", ("quick ", 4))
    , (quick, (8, 9), "~W", ("quick", 4))
    , (quick, (4, 9), "~W", ("", 4))
    , (quick, (4, 9), "~fo", ("quick bro", 4))
    , (quick, (4, 19), "~Fo", ("ox", 17))
    , (lines3, (4, 9), "~j", ("j", 20))
    , (lines3, (20, 25), "~k", ("k", 8))
    , ("a-b-c-d", (0, 1), "f-", ("-", 1))
    , ("a-b-c-d", (0, 1), "f-;", ("b-", 2))
    , ("a-b-c-d", (0, 1), "f-;:", ("-", 1))
    , ("a-b-c-d", (0, 1), "f-;;", ("c-", 4))
    , ("a-b-c-d", (6, 7), "F-;", ("-c", 3))
    , ("a-b-c-d", (0, 1), "f-~;", ("", 2))
    , ("a-b-c-d", (0, 1), "f-;~:", ("-", 3))
    , (quick, (0, 1), "w.", ("quick ", 4))
    , (quick, (0, 1), "2w.", ("brown fox", 10))
    , (quick, (0, 1), "w.;", ("quick ", 4))
    , (quick, (4, 9), ",", ("k", 8))
    , (quick, (4, 9), "~,", ("q", 4))
    , (quick, (4, 5), ",", ("q", 4))
    , (quick, (4, 9), "dl", ("quick ", 4))
    , (quick, (4, 9), "dh", (" quick", 3))
    , (quick, (4, 9), "d~h", ("quic", 4))
    , (quick, (4, 9), "d~l", ("uick", 5))
    , (quick, (4, 5), "dw", ("quick ", 4))
    , (quick, (4, 9), "dw", ("quick ", 4))
    , (quick, (4, 9), "dww", ("quick brown ", 4))
    , (quick, (4, 19), "d~w", ("brown fox", 10))
    , (quick, (4, 9), "d~w", (" ", 9))
    , (quick, (8, 9), "dW", ("quick", 4))
    , (quick, (4, 9), "dW", ("the quick", 0))
    , (quick, (4, 9), "dfo", ("quick bro", 4))
    , (quick, (4, 9), "dto", ("quick br", 4))
    , (quick, (4, 19), "d~fo", ("wn fox", 13))
    , (quick, (4, 19), "d~Fo", ("quick brown f", 4))
    , (quick, (8, 15), "dFe", ("e quick brown", 2))
    , (lines3, (4, 9), "dj", ("quick brown\nfox jumps", 4))
    , (lines3, (20, 25), "dk", ("quick brown\nfox jumps", 4))
    ]

motionsSelectObjects :: Property
motionsSelectObjects = counterexample (unlines wrong) (null wrong)
  where
    wrong = [show text <> " from " <> show from <> ", " <> keys <> ": " <> show (selectedFrom text from keys) <> " but " <> show expected | (text, from, keys, expected) <- motionCases, selectedFrom text from keys /= expected]

alternativesAndModes :: Property
alternativesAndModes = counterexample (unlines wrong) (null wrong)
  where
    editable = textWindow True "hello world" (0, 1)
    three = textWindow True "one\ntwo\nthree" (0, 1)
    escapedAfter w keys = after (fst (pressKey KEsc [] (typed keys w))) ""
    three' = scene (stack True [Leaf (textWidget Wrapped False "a"), Leaf (textWidget Wrapped False "b"), Leaf (textWidget Wrapped False "c")]) (OnWidget [Coordinates (Number 1) 0])
    inText = focusedOn (InText [Coordinates (Number 1) 0]) three'
    wrong =
        ["sJ: " <> show got | let got = escapedAfter editable "sJ", got /= ("Jello world", ("J", 0))]
            <> ["jSX: " <> show got | let got = escapedAfter three "jSX", got /= ("one\nX\nthree", ("X", 4))]
            <> ["widgets: " <> show got | let got = (focusOf (typed "G" three'), focusOf (typed "gg" three'), focusOf (typed "G" inText), focusOf (typed "gg" inText)), got /= (OnWidget [Coordinates (Number 2) 0], OnWidget [Coordinates (Number 0) 0], InText [Coordinates (Number 2) 0], InText [Coordinates (Number 0) 0])]
    focusOf w = w.focus

marked :: Scene -> Text
marked w = case leafAt [Coordinates (Number 0) 0] w of
    Just t | t.state.selection.start == t.state.selection.end -> Text.take t.state.selection.start (contents t.widget) <> "|" <> Text.drop t.state.selection.start (contents t.widget)
    Just t -> Text.take t.state.selection.start (contents t.widget) <> "[" <> selectionContents t <> "]" <> Text.drop t.state.selection.end (contents t.widget)
    _ -> error "the text is gone"

insertingFromEitherEndAndMatchingBracketMotion :: Property
insertingFromEitherEndAndMatchingBracketMotion = counterexample (unlines wrong) (null wrong)
  where
    cases =
        [ ("quick", (0, 5), "i", "|quick")
        , ("quick", (0, 5), "~i", "quic|k")
        , ("quick", (0, 5), "a", "quick|")
        , ("quick", (0, 5), "~a", "q|uick")
        , ("quick", (2, 2), "~i", "qu|ick")
        , ("quick", (2, 2), "~a", "qu|ick")
        , ("(qui(ck))", (3, 4), "%", "(qui[(ck))]")
        , ("x(ab)c", (1, 2), "%", "x([ab)]c")
        , ("x(ab)c", (1, 2), "~%", "x[(ab)]c")
        , ("x(ab)c", (4, 5), "%", "x[(ab)]c")
        , ("a[b{c}d]e", (4, 5), "%", "a[b{c[}]d]e")
        , ("abc", (1, 2), "%", "a[b]c")
        ]
    wrong = [show text <> " " <> show from <> " " <> keys <> ": " <> show got <> " but " <> show expected | (text, from, keys, expected) <- cases, let got = marked (typed keys (textWindow True text from)), got /= expected]

cuttingAndPasting :: Property
cuttingAndPasting = counterexample (unlines wrong) (null wrong)
  where
    hello = textWindow True "hello world" (0, 5)
    three = textWindow True "one\ntwo\nthree" (0, 1)
    cases =
        [ (hello, "x", (" world", (" ", 0)))
        , (hello, "xv", (" helloworld", ("hello", 1)))
        , (hello, "xV", ("hello world", ("hello", 0)))
        , (hello, "cv", ("hellohello world", ("hello", 5)))
        , (hello, "cV", ("hellohello world", ("hello", 0)))
        , (three, "X", ("two\nthree", ("t", 0)))
        , (three, "J", ("one two\nthree", (" ", 3)))
        , (three, "JJ", ("one two three", (" ", 7)))
        , (textWindow True "a\n   b\n\nc" (0, 1), "JJ", ("a b\nc", ("", 3)))
        , (hello, "x.", ("world", ("w", 0)))
        , (three, "Xv", ("two\none\nthree", ("one", 4)))
        , (three, "XV", ("one\ntwo\nthree", ("one", 0)))
        , (three, "Cv", ("one\none\ntwo\nthree", ("one", 4)))
        , (three, "jjX", ("one\ntwo", ("t", 4)))
        ]
    wrong = [keys <> ": " <> show (after start keys) <> " but " <> show expected | (start, keys, expected) <- cases, after start keys /= expected]

insertingAroundTheSelection :: Property
insertingAroundTheSelection = counterexample (unlines wrong) (null wrong)
  where
    hello = textWindow True "hello world" (0, 1)
    word = textWindow True "hello world" (0, 5)
    escaped w keys = after (fst (pressKey KEsc [] (typed keys w))) ""
    cases =
        [ (hello, "iX", ("Xhello world", ("X", 0)))
        , (hello, "aXY", ("hXYello world", ("Y", 2)))
        , (word, "iX", ("Xhello world", ("X", 0)))
        , (word, "aXY", ("helloXY world", ("Y", 6)))
        , (hello, "oZ", ("hello world\nZ", ("Z", 12)))
        ]
    wrong = [keys <> ": " <> show (escaped start keys) <> " but " <> show expected | (start, keys, expected) <- cases, escaped start keys /= expected]

modeIsOneCharacter :: Property
modeIsOneCharacter = (modeName editorWindow, modeName (fst (pressKey KEsc [] editorWindow))) === ("I", "N")

undoIsNotYet :: Property
undoIsNotYet = (fst (pressKey (KChar 'z') [] oneLong)).notice === "undo: not yet"

upFromTheMessageSelectsTheLog :: Property
upFromTheMessageSelectsTheLog = (fst (pressKey (KChar 'k') [] (focusedOn (OnWidget [Coordinates (Number 1) 0]) editorWindow))).focus === OnWidget [Coordinates (Number 0) 0]

downMovesByRowsOfAWrappedLine :: Property
downMovesByRowsOfAWrappedLine = (w'.focus, selectionOf w' > 0) === (InText [Coordinates (Number 0) 0], True)
  where
    w' = fst (handleKey 24 10 (KChar 'j') [] oneLong)
    selectionOf w = case leafAt [Coordinates (Number 0) 0] w of
        Just t -> t.state.selection.start
        _ -> 0

haskellLinesAfterANewlineAreIndentedByADrawnSpace :: Property
haskellLinesAfterANewlineAreIndentedByADrawnSpace = (rows, contents widget, length (Text.lines source)) === (["(foo", " bar", " baz qux", "  zed"], source, 3)
  where
    source = "(foo\nbar\nbaz qux zed"
    widget = textWidget Haskell True source
    rows = [Text.pack (map (.character) row) | line <- laidAt widget.look 8 0, row <- line.displayRows]

minibufferOpensInInsertMode :: Property
minibufferOpensInInsertMode = (Minibuffer.modeName (Minibuffer.open []), Minibuffer.typed (typedKey (Minibuffer.open []))) === ("I", "(x")
  where
    typedKey minibuffer = case Minibuffer.press 80 24 (KChar 'x') [] minibuffer of
        Minibuffer.Editing edited -> edited
        _ -> minibuffer

arrowKeysMoveTheCursorWhileInserting :: Property
arrowKeysMoveTheCursorWhileInserting = (map (typedAfter (Minibuffer.open [])) minibufferCases, map (insertedAfter . concat) windowCases) === (["(aXb", "(aXbY", "(aQXb", "(aXbZ"], ["one\nXtwo\nthree", "one\ntwoY\nthree", "one\ntwo\nthreeZ", "Wone\ntwo\nthree", "one\ntwo\nVthree"])
  where
    minibufferCases =
        [ text "ab" <> [KLeft] <> text "X"
        , text "ab" <> [KLeft] <> text "X" <> [KRight] <> text "Y"
        , text "ab" <> [KLeft] <> text "X" <> [KHome, KRight] <> text "Q"
        , text "ab" <> [KLeft] <> text "X" <> [KEnd] <> text "Z"
        ]
    windowCases =
        [ [text "i", [KDown], text "X"]
        , [text "A", [KDown], text "Y"]
        , [text "i", [KDown, KDown, KEnd], text "Z"]
        , [text "i", [KDown, KHome, KUp], text "W"]
        , [text "A", [KDown, KDown, KHome], text "V"]
        ]
    text = map KChar
    typedAfter start keys = Minibuffer.typed (foldl pressed start keys)
    pressed minibuffer key = case Minibuffer.press 80 24 key [] minibuffer of
        Minibuffer.Editing edited -> edited
        _ -> minibuffer
    insertedAfter keys = case leafAt [Coordinates (Number 0) 0] (foldl (\w key -> fst (pressKey key [] w)) (textWindow True "one\ntwo\nthree" (0, 1)) keys) of
        Just t -> contents t.widget
        _ -> error "the text is gone"

initialsOfNames :: Property
initialsOfNames = map initials ["putStrLn", "snake_case_name", "mapM_", "foldr", "openAgent"] === ["pSL", "scn", "mM", "f", "oA"]

minibufferTypesAndCompletes :: Property
minibufferTypesAndCompletes = counterexample (show observed) (observed == expected)
  where
    pressAll :: Minibuffer.Minibuffer -> String -> Minibuffer.Outcome
    pressAll start keys = foldl (\acc c -> case acc of Minibuffer.Editing b -> Minibuffer.press 80 24 (KChar c) [] b; other -> other) (Minibuffer.Editing start) keys
    editing = \case
        Minibuffer.Editing b -> b
        _ -> error "not editing"
    submitted keys = case pressAll (Minibuffer.open []) keys of
        Minibuffer.Submitted text -> Just text
        _ -> Nothing
    escaped = editing (Minibuffer.press 80 24 KEsc [] (editing (pressAll (Minibuffer.open []) "ab")))
    cancelled = case Minibuffer.press 80 24 (KChar 'c') [MCtrl] (Minibuffer.open []) of
        Minibuffer.Cancelled -> True
        _ -> False
    lined = Minibuffer.typed (editing (Minibuffer.press 80 24 KEnter [] (editing (pressAll (Minibuffer.open []) "a"))))
    wanted = case Minibuffer.press 80 24 KTab [] (editing (pressAll (Minibuffer.open []) "ps")) of
        Minibuffer.WantsCompletions before _ -> before
        _ -> "nothing wanted"
    candidates = [Minibuffer.Candidate "putStr " "putStr" (pure Nothing) Nothing, Minibuffer.Candidate "putStrLn " "putStrLn" (pure Nothing) Nothing]
    box = editing (pressAll (Minibuffer.open []) "x <- ps")
    listed = Minibuffer.offer (Minibuffer.Offered 2 candidates) box
    next = editing (Minibuffer.press 80 24 KTab [] listed)
    previous = editing (Minibuffer.press 80 24 KBackTab [] next)
    accepted = editing (Minibuffer.press 80 24 KEnter [] next)
    single = Minibuffer.offer (Minibuffer.Offered 2 (take 1 candidates)) box
    none = Minibuffer.offer (Minibuffer.Offered 2 []) box
    observed =
        ( (Minibuffer.typed (Minibuffer.open []), Minibuffer.typed (editing (pressAll (Minibuffer.open []) "psl")))
        , (submitted "foo)", submitted "f (g x))", submitted "f (g x)", submitted "\"a)\")", submitted "f (g x ) )", submitted "[sh'|mpv --no-video a|])")
        , (Minibuffer.modeName (Minibuffer.open []), Minibuffer.modeName escaped, Minibuffer.typed escaped, cancelled, lined)
        , (wanted, Minibuffer.typed listed, Minibuffer.typed next, Minibuffer.typed previous, Minibuffer.typed single, Minibuffer.typed none)
        , (Minibuffer.typed accepted, fmap (const ()) (Minibuffer.completionFloat 80 80 24 accepted))
        , (fmap (const ()) (Minibuffer.completionFloat 80 80 24 listed), fmap (const ()) (Minibuffer.completionFloat 80 80 24 single))
        )
    expected =
        ( ("(", "(psl")
        , (Just "(foo)", Just "(f (g x))", Nothing, Just "(\"a)\")", Just "(f (g x))", Just "([sh'|mpv --no-video a|])")
        , ("I", "N", "(ab", True, "(a\n")
        , ("(ps", "(x <- putStr ", "(x <- putStrLn ", "(x <- putStr ", "(x <- putStr ", "(x <- ps")
        , ("(x <- putStrLn ", Nothing)
        , (Just (), Nothing)
        )

minibufferErasesByWordsAndKeepsItsParenthesis :: Property
minibufferErasesByWordsAndKeepsItsParenthesis =
    conjoin
        [ counterexample (show keys) (fmap Minibuffer.typed (foldM pressing (Minibuffer.open []) (map plain start <> keys)) === expected)
        | (start, keys, expected) <-
            [ ("ls \"foo.bar baz", [word], Just "(ls \"foo.bar ")
            , ("ls \"foo.bar baz", [word, word, word], Just "(ls \"foo")
            , ("foo  ", [(KBS, [MCtrl])], Just "(")
            , ("foo", [word, word], Nothing)
            , ("foo bar", [(KChar 'u', [MCtrl]), plain 'x'], Just "(x")
            , ("foo bar", [(KLeft, []), (KLeft, []), (KLeft, []), (KChar 'u', [MCtrl]), plain 'x'], Just "(xbar")
            , ("bar", [(KHome, []), plain 'x'], Just "(xbar")
            , ("b", [(KLeft, []), (KLeft, []), plain 'x'], Just "(xb")
            ]
        ]
  where
    plain c = (KChar c, [])
    word = (KChar 'w', [MCtrl])
    pressing minibuffer (key, modifiers) = case Minibuffer.press 80 24 key modifiers minibuffer of
        Minibuffer.Editing edited -> Just edited
        _ -> Nothing

sampleRows :: Int -> [Widget]
sampleRows n = map row [1 .. n]
  where
    text flow collapse t = set collapseL collapse (textWidget flow False t)
    output i = Text.unlines [Text.pack ("output " <> show i <> " line " <> show j <> " " <> replicate (j * 7) 'x') | j <- [1 .. 1 + i `mod` 5]]
    row i = case i `mod` 5 of
        0 -> Leaf (text Wrapped Collapsed (output i)){marker = Just '·', stamp = "12:34"}
        1 -> Leaf (text Markdown Whole ("# Heading " <> Text.pack (show i) <> "\n\n" <> output i))
        2 -> Branch (Grid (positional [[Leaf (text Haskell Whole (Text.pack ("(command " <> show i <> ")"))){gutter = 0, stamp = "  3 ms  12:34 •"}], [Leaf (text Wrapped Whole (output i)){gutter = 2, marker = Just '├'}], [Leaf (text Wrapped Whole "last"){gutter = 2, marker = Just '└'}]]) False False)
        3 -> Branch (Grid (positional [[Leaf (text Wrapped Collapsed (output i)), Leaf (text Justified Whole (output (i + 1)))]]) False False)
        _ -> Leaf (text Justified Whole (output i)){heading = Just "heading"}

referenceHeight :: Int -> Widget -> Int
referenceHeight width = \case
    Leaf t -> headingRows t + sum [length l.displayRows | l <- laidFor (layoutWidth width t) t]
    Branch grid ->
        let rows = map (.widgets) grid.rows
            tall ws = maximum (0 : [referenceHeight w child | (i, child) <- zip [0 ..] ws, let w = width `div` length ws + (if i < width `mod` length ws then 1 else 0)])
            stackedWidget = \case
                Leaf t -> t.collapse == Collapsed
                Branch inner -> case map (.widgets) inner.rows of
                    (Leaf t : _) : _ -> t.collapse == Collapsed
                    _ -> False
            stackedRow ws = not (null ws) && all stackedWidget ws
            gap i ws = if grid.spaced && not ((i == 0 || stackedRow (rows !! (i - 1))) && stackedRow ws) then 1 else 0
         in sum [gap i ws + tall ws | (i, ws) <- zip [0 ..] rows] + (if grid.spaced && not (null rows) && not (stackedRow (last rows)) then 1 else 0)

aViewportIsASliceOfTheFullLayout :: Positive Int -> Positive Int -> NonNegative Int -> Bool -> Int -> Property
aViewportIsASliceOfTheFullLayout (Positive wide) (Positive tall) (NonNegative far) spaced focused =
    counterexample
        ("width " <> show width <> ", height " <> show height <> ", scroll " <> show scrolled <> ", content " <> show content)
        (windowScroll width height viewport === Just (scrolled, height, content) .&&. (frame width height viewport).rows === expectedRows)
  where
    width = 20 + wide `mod` 80
    height = 1 + tall `mod` 30
    rows = positional [[row] | row <- sampleRows 40]
    content = referenceHeight width (Branch (Grid rows False spaced))
    scrolled = far `mod` max 1 (content - height + 1)
    cursor = if even focused then OnWidget [Coordinates (Number (abs focused `mod` 40)) 0] else InText [Coordinates (Number (abs focused `mod` 40)) 0]
    viewport = onCursor (\w -> w{Window.scrollOffsets = scrolledTo.cursor.scrollOffsets}) (scene (Branch (Grid rows True spaced)) cursor)
    scrolledTo = scroll width height scrolled (scene (Branch (Grid rows True spaced)) (OnWidget []))
    whole = scene (Branch (Grid rows False spaced)) cursor
    expectedRows = take height (drop scrolled (frame width (content + 3) whole).rows <> repeat [Span plainStyle (Text.replicate width " ")])

measuredHeightsStayTheRightOnes :: Keys -> Property
measuredHeightsStayTheRightOnes (Keys which focus keys width height) = conjoin (map right (scanl step start keys))
  where
    start = reveal width height (focusedOn focus (fuzzedWindows !! which))
    step w (k, modifiers) = scroll width height 3 (reveal width height (fst (handleKey width height k modifiers w)))
    right w = conjoin [counterexample ("the grid at " <> show path) (heightsAt width grid === heightsAt width (Grid [keyedRow r.key r.widgets | r <- grid.rows] grid.scrolls grid.spaced)) | (path, grid) <- grids [] w.tree]
    grids path = \case
        Leaf _ -> []
        Branch grid -> (path, grid) : concat [grids (path <> [Coordinates r.key j]) child | r <- grid.rows, (j, child) <- zip [0 ..] r.widgets]

finishedCells :: Int -> Int -> Int -> Cells.Cells
finishedCells width height n = foldl' ran Cells.empty [1 .. n]
  where
    ran cells i = Cells.finish width height (i - 1) (fromIntegral i / 100) (outcome i) Nothing (Cells.add width height (Time.LocalTime (Time.fromGregorian 2026 11 25) (Time.TimeOfDay (i `mod` 24) (i `mod` 60) 0)) (Text.pack ("(command " <> show i <> ")")) cells)
    outcome i = case i `mod` 4 of
        0 -> Cells.Succeeded Nothing
        1 -> Cells.Succeeded (Just (Display.Plain (Text.pack ("out" <> show i))))
        2 -> Cells.Succeeded (Just (Display.Plain (Text.unlines [Text.pack ("out" <> show i <> "." <> show j) | j <- [1 .. 1 + i `mod` 9]])))
        _ -> Cells.Failed (Text.pack ("error" <> show i))

manyLineCells :: Int -> Cells.Cells -> Cells.Cells
manyLineCells n cells = foldl' ran cells [Cells.count cells .. Cells.count cells + n - 1]
  where
    ran acc i = Cells.finish 100 200 i 0.01 (Cells.Succeeded (Just (Display.Plain (Text.unlines [Text.pack ("line" <> show j) | j <- [1 .. 9 :: Int]])))) Nothing (Cells.add 100 200 (Time.LocalTime (Time.fromGregorian 2026 11 25) (Time.TimeOfDay 12 (i `mod` 60) 0)) (Text.pack ("(command " <> show i <> ")")) acc)

collapsedCells :: Cells.Cells -> Int
collapsedCells cells = length (filter ("9 lines" `Text.isInfixOf`) (map spansText (frame 100 200 (cellsScene cells)).rows))

pressedCells :: [(Key, [Modifier])] -> Cells.Cells -> Cells.Cells
pressedCells keys cells = foldl' (\acc (key, modifiers) -> fst (Cells.press Window.handleKey 100 200 key modifiers acc)) cells keys

theLatestCommandsAreOpenUntilPushedOut :: Property
theLatestCommandsAreOpenUntilPushedOut = conjoin [counterexample (show n <> " commands") (collapsedCells (manyLineCells n Cells.empty) === max 0 (n - 5)) | n <- [1 .. 8]]

aCommandOpenedOrCollapsedByHandKeepsThatWhenPushedOut :: Property
aCommandOpenedOrCollapsedByHandKeepsThatWhenPushedOut =
    conjoin
        [ counterexample "the oldest, opened by hand while it was pushed out, stays open" (collapsedCells (manyLineCells 2 openedOldest) === 2)
        , counterexample "the newest, collapsed by hand, stays collapsed" (collapsedCells (manyLineCells 1 collapsedNewest) === 2)
        , counterexample "a command that was only left alone collapses" (collapsedCells (manyLineCells 1 (manyLineCells 5 Cells.empty)) === 1)
        ]
  where
    openedOldest = pressedCells [(KChar 'g', []), (KChar 'g', [])] (pressedCells [(KChar 'G', []), (KEnter, [])] (manyLineCells 6 Cells.empty))
    collapsedNewest = pressedCells [(KEnter, [])] (manyLineCells 5 Cells.empty)

movingUpFromTheFirstCellEntersTheMinibufferAndDownLeavesIt :: Property
movingUpFromTheFirstCellEntersTheMinibufferAndDownLeavesIt = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    ran <- shellStatement "(1 + 1)" shell0 >>= awaitingCells 1
    let inMinibuffer shell = fmap snd (Shell.view shellWidth shellHeight shell.model).cursor == Just 0
        press key = shellKeys [pressedKey key []]
    entered <- press (KChar 'k') ran
    left <- press KDown entered
    reentered <- press KUp left
    typedParen <- press (KChar '(') entered
    escaped <- press KEsc reentered
    leftFromNormal <- press (KChar 'j') escaped
    held <- shellKeys [Terminal.KeyRepeat (KChar 'k') []] leftFromNormal
    pure $
        conjoin
            [ counterexample "the minibuffer is closed to begin with" (not (inMinibuffer ran))
            , counterexample (Text.unpack (Text.unlines (shownText entered))) (inMinibuffer entered)
            , counterexample "moving in from below inserts no parenthesis" (not (any (Text.isPrefixOf "(") (take 1 (shownText entered))))
            , counterexample "typing ( opens it with one" (any (Text.isPrefixOf "(") (take 1 (shownText typedParen)))
            , counterexample (Text.unpack (Text.unlines (shownText left))) (not (inMinibuffer left))
            , counterexample "up enters it again" (inMinibuffer reentered)
            , counterexample "normal mode: j leaves it" (inMinibuffer escaped && not (inMinibuffer leftFromNormal))
            , counterexample "a key held down does not enter it" (not (inMinibuffer held))
            ]

movingUpWithinTheCellsOrTypingToAProgramDoesNotEnterTheMinibuffer :: Property
movingUpWithinTheCellsOrTypingToAProgramDoesNotEnterTheMinibuffer = ioProperty $ runningScript ["echo ready", "read line", "echo got:$line"] \command -> withShell (Just Modes.history) \shell0 -> do
    two <- shellStatement "(1 + 1)" shell0 >>= awaitingCells 1 >>= shellStatement "(2 + 2)" >>= awaitingCells 2
    let inMinibuffer shell = any (Text.isPrefixOf "(") (take 1 (shownText shell))
    down <- shellKeys [pressedKey (KChar 'j') []] two
    up <- shellKeys [pressedKey (KChar 'k') []] down
    top <- shellKeys [pressedKey (KChar 'G') [], pressedKey (KChar 'g') [], pressedKey (KChar 'g') []] two
    started <- shellStatement command two >>= awaitingText "ready"
    typedTo <- shellKeys [pressedKey (KChar 'k') [], pressedKey KEnter []] started >>= awaitingText "got:k"
    pure $
        conjoin
            [ counterexample "down and back up stay in the cells" (not (inMinibuffer down) && not (inMinibuffer up))
            , counterexample "gg goes to the first cell, not the minibuffer" (not (inMinibuffer top))
            , counterexample (Text.unpack (Text.unlines (shownText typedTo))) (not (inMinibuffer typedTo))
            ]

cellsMoveAndDrawQuickly :: Int -> Property
cellsMoveAndDrawQuickly count = ioProperty do
    let (width, height) = (100, 40)
        start = finishedCells width height count
        keys = take 100 (cycle [KChar 'j', KChar 'j', KChar 'k', KChar 'w', KEnter, KEnter, KChar 'k'])
        step cells key = fst (Cells.press Window.handleKey width height key [] cells)
        seen cells = length (show (frame width height (cellsScene cells)).rows)
    _ <- evaluate (seen start)
    allocated <- megabytesAllocated (evaluate (sum (map seen (scanl step start keys))))
    pure (counterexample (show allocated <> " MB allocated for 100 keys") (allocatesUnder 1500 allocated))

-- | What an evaluation allocates in this thread: its work, which unlike its time doesn't depend on what else the machine runs.
megabytesAllocated :: IO a -> IO Double
megabytesAllocated action = do
    allowance <- getAllocationCounter
    _ <- action
    left <- getAllocationCounter
    pure (fromIntegral (allowance - left) / 1_000_000)

-- | Whether what an evaluation allocates is less than an optimised build may. One that isn't takes some three times as much.
allocatesUnder :: Double -> Double -> Bool
allocatesUnder limit allocated = allocated < (if optimised then limit else 4 * limit)

-- | Whether this was built with optimisation, as then the library was too.
optimised :: Bool
optimised = False
{-# NOINLINE optimised #-}

{-# RULES "optimised" optimised = True #-}

numberedRows :: [Int] -> Widget
numberedRows order = Branch (Grid [keyedRow (Number i) [Leaf (textWidget Wrapped False (Text.pack ("text of " <> show i <> " with several words in it")))] | i <- order] False False)

selectionsFollowTheirRowsWhenRowsMove :: [Int] -> Property
selectionsFollowTheirRowsWhenRowsMove order = counterexample (show rows) (conjoin [reversedIn later === reversedIn moved, later.focus === moved.focus, selectionIn later === selectionIn moved])
  where
    path = [Coordinates (Number 2) 0]
    rows = nub (map ((`mod` 6) . abs) order <> [2])
    moved = typed "wel" (scene (numberedRows [0 .. 3]) (InText path))
    later = reveal 80 24 (Scene (numberedRows rows) moved.cursor)
    reversedIn s = Text.concat [t.text | row <- fst (drawWindow 80 24 s), t <- row, t.style.reversed]
    selectionIn s = (.state.selection) <$> leafAt path s

aTextKeepsItsSelectionClampedWhileItsRowIsThere :: Property
aTextKeepsItsSelectionClampedWhileItsRowIsThere = conjoin [clamped === Just (Selection 3 3), gone === Just (Selection 0 1), kept === Just (Selection 4 7)]
  where
    path = [Coordinates (Number 0) 0]
    treeOf text = Branch (Grid [keyedRow (Number 0) [Leaf (textWidget Wrapped False text)], keyedRow (Number 1) [Leaf (textWidget Wrapped False "other")]] False False)
    long = Scene (treeOf "one two three") (Window.window (InText path))
    marked' = selecting path (Selection 4 7) long
    selectionIn s = (.state.selection) <$> leafAt path s
    kept = selectionIn marked'
    clamped = selectionIn (Scene (treeOf "one") marked'.cursor)
    without = Scene (Branch (Grid [keyedRow (Number 1) [Leaf (textWidget Wrapped False "other")]] False False)) marked'.cursor
    gone = selectionIn (Scene (treeOf "one two three") (reveal 80 24 without).cursor)

cellsShowWhatTheyAreAfterAnyKeys :: [Int] -> Property
cellsShowWhatTheyAreAfterAnyKeys choices = conjoin [counterexample ("after " <> show key) (shown cells === expected opened) | (key, cells, opened) <- trail]
  where
    count = 12
    (width, height) = (100, 200)
    start = finishedCells width height count
    keyOf choice = [KChar 'j', KChar 'k', KEnter, KChar 'G', KChar 'g'] !! (abs choice `mod` 5)
    trail = drop 1 (scanl step (KEsc, start, []) (map keyOf choices))
    step (_, cells, opened) key = (key, fst (Cells.press Window.handleKey width height key [] cells), toggled cells opened key)
    toggled cells opened key = case ((cellsScene cells).focus, key) of
        (OnWidget (Coordinates (Number index) _ : _), KEnter) -> let k = index + 1 in if k `elem` opened then filter (/= k) opened else k : opened
        _ -> opened
    shown cells = [commandOnly (Text.stripEnd (Text.dropWhile (`elem` ("├└│┌ " :: String)) (Text.concat [t | Span _ t <- row]))) | row <- (frame width height (cellsScene cells)).rows, not (all (\(Span _ t) -> Text.all (== ' ') t) row)]
    commandOnly row = if "(command " `Text.isInfixOf` row then Text.takeWhile (/= ')') (Text.dropWhile (/= '(') row) <> ")" else row
    expected opened = concat [("(command " <> Text.pack (show k) <> ")") : preview ((k > count - 5) /= (k `elem` opened)) k | row <- [0 .. count - 1], let k = count - row]
    preview open k = case k `mod` 4 of
        1 -> ["out" <> Text.pack (show k)]
        2 -> let ls = ["out" <> Text.pack (show k) <> "." <> Text.pack (show j) | j <- [1 .. 1 + k `mod` 9]] in if open || length ls == 1 then ls else [Text.pack (show (length ls)) <> " lines"]
        3 -> ["error" <> Text.pack (show k)]
        _ -> []

logStaysResponsive :: Property
logStaysResponsive = ioProperty do
    let paragraph n = Text.unwords (replicate 80 ("word" <> Text.pack (show n)))
        nodes = [Leaf ((textWidget Markdown False (paragraph n)){marker = Just '\183', stamp = "12:34"}) | n <- [1 .. 300 :: Int]]
        start = scene (spacedLog nodes) (InText [Coordinates (Number 100) 0])
        step w k = let (w', _) = handleKey 100 40 k [] w in reveal 100 40 w'
        keys = take 60 (cycle [KChar 'j', KChar 'k', KChar 'w', KChar 'l'])
    allocated <- megabytesAllocated (evaluate (length (show (drawWindow 100 40 (foldl (\w k -> let w' = step w k in length (show (fst (drawWindow 100 40 w'))) `seq` w') start keys)))))
    pure (counterexample (show allocated <> " MB allocated for 60 keys") (allocatesUnder 4000 allocated))

selectionCoversJustifiedSpaces :: Property
selectionCoversJustifiedSpaces = counterexample (show row) (not (null covered) && all (.style.reversed) covered)
  where
    text = "alpha beta gamma delta epsilon zeta eta theta iota kappa lambda"
    w = selecting firstText (Selection 0 (Text.length text)) (scene (stack False [Leaf (textWidget Justified False text)]) (InText firstText))
    row = drop 1 (concat (take 1 (fst (drawWindow 30 5 w))))
    covered = reverse (dropWhile (not . (.style.reversed)) (reverse (dropWhile (not . (.style.reversed)) row)))

collapsedTextEndsInAnEllipsis :: Property
collapsedTextEndsInAnEllipsis = (endsWith "one line, short", endsWith "two\nlines", endsWith (Text.replicate 40 "long ")) === (False, True, True)
  where
    endsWith text =
        let w = scene (stack False [Leaf (set collapseL Collapsed (textWidget Wrapped False text))]) (OnWidget [Coordinates (Number 0) 0])
            rowText = Text.concat (map (.text) (concat (take 1 (fst (drawWindow 30 5 w)))))
         in "\8230" `Text.isInfixOf` rowText

enterInATextMovesDown :: Property
enterInATextMovesDown = selectionStartOf (fst (pressKey KEnter [] (textWindow False "a\nb" (0, 1)))) === 2
  where
    selectionStartOf w = case leafAt [Coordinates (Number 0) 0] w of
        Just t -> t.state.selection.start
        _ -> -1

aCollapsedTextIsOneStop :: Property
aCollapsedTextIsOneStop = (fst (pressKey (KChar 'j') [] w)).focus === InText [Coordinates (Number 1) 0]
  where
    w = scene (stack True [Leaf (set collapseL Collapsed (textWidget Wrapped False (Text.replicate 40 "long line of words "))), Leaf (textWidget Wrapped False "next")]) (InText [Coordinates (Number 0) 0])

aFloatScrollsToTheChosenRow :: Property
aFloatScrollsToTheChosenRow = counterexample (show shown) ("c25" `Text.isInfixOf` shown)
  where
    labels = ["c" <> Text.pack (show n) | n <- [0 .. 29 :: Int]]
    candidates = [Minibuffer.Candidate l l (pure Nothing) Nothing | l <- labels]
    listed = Minibuffer.offer (Minibuffer.Offered 0 candidates) (Minibuffer.open [])
    chosenAfter k box = iterate (\b -> case Minibuffer.press 80 24 KTab [] b of Minibuffer.Editing e -> e; _ -> b) box !! k
    floating = Minibuffer.completionFloat 40 80 12 (chosenAfter 25 listed)
    shown = maybe "no float" (\f -> Text.concat [s.text | row <- (fst (drawFloating f)).content, s <- row]) floating

aFloatsScrollAndCursorAreIndependent :: Property
aFloatsScrollAndCursorAreIndependent =
    counterexample (show observed) (observed === [("c17", "c25"), ("c17", "c23"), ("c20", "c23"), ("c21", "c23"), ("c0", "c8"), ("c0", "c8")])
  where
    labels = ["c" <> Text.pack (show n) | n <- [0 .. 29 :: Int]]
    candidates = [Minibuffer.Candidate l l (pure Nothing) Nothing | l <- labels]
    listed = Minibuffer.offer (Minibuffer.Offered 0 candidates) (Minibuffer.open [])
    pressedKeys keys box = foldl (\b k -> case Minibuffer.press 80 12 k [] b of Minibuffer.Editing e -> e; _ -> b) box keys
    atTwentyFive = pressedKeys (replicate 25 KTab) listed
    firstShown box = maybe "no float" (\f -> Text.strip (Text.filter (`notElem` ("│█" :: String)) (Text.concat [s.text | s <- (fst (drawFloating f)).content !! 1]))) (Minibuffer.completionFloat 80 80 12 box)
    chosenLabel box = maybe "none" (.label) (Minibuffer.selectedCandidate box)
    state box = (firstShown box, chosenLabel box)
    observed =
        [ state atTwentyFive
        , state (pressedKeys [KBackTab, KBackTab] atTwentyFive)
        , state (Minibuffer.wheel 80 12 3 (pressedKeys [KBackTab, KBackTab] atTwentyFive))
        , state (Minibuffer.wheel 80 12 10 (pressedKeys [KBackTab, KBackTab] atTwentyFive))
        , state (Minibuffer.wheel 80 12 (-100) (pressedKeys [KBackTab, KBackTab] atTwentyFive))
        , state (Minibuffer.wheel 80 12 (-1) (Minibuffer.wheel 80 12 (-100) (pressedKeys [KBackTab, KBackTab] atTwentyFive)))
        ]

onlyTheFocusedSurfaceDrawsItsCursor :: Property
onlyTheFocusedSurfaceDrawsItsCursor = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    shell1 <- shellStatement ("3 + 4") shell0 >>= awaitingCells 1
    let cursors shell = ([r | (r, True) <- rows shell], [r | (r, True) <- shadedRows shell])
        rows = shownRows
        shadedRows shell = [(row, or [style.shaded | Glyph _ style <- glyphs]) | (row, glyphs) <- screenRows shell]
        cellOf = filter ("(3 + 4)" `Text.isPrefixOf`)
    typing <- shellKeys (typedText "(") shell1
    columnsOpen <- shellKeys (leaderKeys 'c') shell1
    columnsAndPrompt <- shellKeys (typedText "(") columnsOpen
    completing <- shellKeys (typedText "(putStr" <> [pressedKey KTab []]) shell1 >>= awaitingText "╭"
    let cursorOf shell = (Shell.view shellWidth shellHeight shell.model).cursor
    pure $
        conjoin
            [ counterexample "the history's cursor is at full strength with nothing else open" (cellOf (fst (cursors shell1)) /= [] && cellOf (snd (cursors shell1)) == [])
            , counterexample ("dimmed under the minibuffer " <> show (cursors typing)) (cellOf (fst (cursors typing)) == [] && cellOf (snd (cursors typing)) /= [])
            , counterexample ("the columns are at full strength, and the history under them is not " <> show (cursors columnsOpen)) (cellOf (fst (cursors columnsOpen)) == [] && fst (cursors columnsOpen) /= [])
            , counterexample "the columns dim under the minibuffer" (fst (cursors columnsAndPrompt) == [] && any (not . ("(3 + 4)" `Text.isPrefixOf`)) (snd (cursors columnsAndPrompt)))
            , counterexample "the minibuffer's cursor shows while it is focused, not while the float has the focus" (isJust (cursorOf typing) && isNothing (cursorOf completing))
            ]

selectionsCanBeInvisible :: Property
selectionsCanBeInvisible = (any (\s -> s.style.reversed || s.style.shaded) (concat (fst (drawWindow 20 4 invisible))), any (\s -> s.style.reversed || s.style.shaded) (concat (fst (drawWindow 20 4 visible)))) === (False, True)
  where
    visible = scene (stack True [Leaf (textWidget Wrapped False "words")]) (OnWidget [Coordinates (Number 0) 0])
    invisible = onCursor (\w -> w{Window.selections = False}) visible

anUnfocusedSelectionKeepsTheTextsLook :: Property
anUnfocusedSelectionKeepsTheTextsLook = any (\s -> s.style.shaded && s.style.dim && not s.style.reversed) (concat (fst (drawWindow 20 4 w))) === True
  where
    w = withState firstText (\st -> st{visited = True}) (scene (stack True [Leaf ((textWidget Wrapped False "words"){dimmed = True}), Leaf (textWidget Wrapped True "")]) (InText [Coordinates (Number 1) 0]))

aDimmedTextDimsItsMarkerAndHeading :: Property
aDimmedTextDimsItsMarkerAndHeading = (shown, all (\s -> s.style.dim) (filter (not . Text.all (== ' ') . (.text)) (concat (fst (drawWindow 20 4 w))))) === (True, True)
  where
    shown = any (\s -> "\9492" `Text.isInfixOf` s.text) (concat (fst (drawWindow 20 4 w))) && any (\s -> "head" `Text.isInfixOf` s.text) (concat (fst (drawWindow 20 4 w)))
    w = scene (stack True [Leaf ((textWidget Wrapped False "words"){dimmed = True, marker = Just '\9492', heading = Just "head", gutter = 2})]) (OnWidget [Coordinates (Number 0) 0])

deletingTheOpeningParenthesisCloses :: Property
deletingTheOpeningParenthesisCloses = (cancelled onlyParenthesis, cancelled afterOneLetter, cancelled afterDeletingTheLetter) === (True, False, False)
  where
    cancelled = \case
        Minibuffer.Cancelled -> True
        _ -> False
    backspaced = Minibuffer.press 80 24 KBS []
    onlyParenthesis = backspaced (Minibuffer.open [])
    editing = \case
        Minibuffer.Editing b -> b
        _ -> error "not editing"
    withLetter = editing (Minibuffer.press 80 24 (KChar 'a') [] (Minibuffer.open []))
    afterOneLetter = Minibuffer.press 80 24 (KChar 'b') [] withLetter
    afterDeletingTheLetter = backspaced withLetter

scrollingKeysScrollAndKeepTheCursorInView :: Property
scrollingKeysScrollAndKeepTheCursorInView = counterexample (show observed) (observed == expected)
  where
    nodes = [Leaf ((textWidget Wrapped False (Text.pack (show n) <> " " <> Text.unwords (replicate 12 "word"))){marker = Just '\183'}) | n <- [1 .. 200 :: Int]]
    start = scene (spacedLog nodes) (InText [Coordinates (Number 0) 0])
    press keys = foldl (\w (k, m) -> fst (handleKey 60 20 k m w)) start keys
    scrollOf' w = fmap (\(top, _, _) -> top) (windowScroll 60 20 w)
    row w = case w.focus of
        InText (Coordinates (Number r) _ : _) -> r
        OnWidget (Coordinates (Number r) _ : _) -> r
        _ -> -1
    ctrl c = (KChar c, [MCtrl])
    observed = [(scrollOf' w, row w) | w <- map press [[ctrl 'e'], [ctrl 'e', ctrl 'y'], [ctrl 'd'], [ctrl 'd', ctrl 'u'], [ctrl 'f'], [(KPageDown, [])], [(KPageDown, []), (KPageUp, [])], [ctrl 'f', ctrl 'b']]]
    expected = [(Just 1, 0), (Just 0, 0), (Just 10, 3), (Just 0, 3), (Just 18, 6), (Just 18, 6), (Just 0, 6), (Just 0, 6)]

deleteIsX :: Property
deleteIsX = after (fst (pressKey KDel [] (textWindow True "hello world" (0, 5)))) "" === (" world", (" ", 0))

terminalInputIsParsed :: Property
terminalInputIsParsed = counterexample (unlines wrong) (null wrong)
  where
    press k m = KeyReport Press k m
    cases :: [(ByteString.ByteString, [Report])]
    cases =
        [ ("a", [press (KChar 'a') []])
        , ("ab", [press (KChar 'a') [], press (KChar 'b') []])
        , ("\r", [press KEnter []])
        , ("\n", [press (KChar 'j') [MCtrl]])
        , ("\t", [press KTab []])
        , ("\DEL", [press KBS []])
        , ("\ETX", [press (KChar 'c') [MCtrl]])
        , ("\ESC[A", [press KUp []])
        , ("\ESC[1;5C", [press KRight [MCtrl]])
        , ("\ESC[3~", [press KDel []])
        , ("\ESC[5~\ESC[6~", [press KPageUp [], press KPageDown []])
        , ("\ESCOA", [press KUp []])
        , ("\ESC[Z", [KeyReport Press KBackTab []])
        , ("\ESCf", [press (KChar 'f') [MAlt]])
        , ("\ESC\r", [press KEnter [MAlt]])
        , ("\195\169", [press (KChar '\233') []])
        , ("\240\159\152\128", [press (KChar '\128512') []])
        , ("\ESC[<65;10;5M", [WheelReport 9 4 3])
        , ("\ESC[<64;1;1M", [WheelReport 0 0 (-3)])
        , ("\ESC[<0;1;1M", [])
        , ("\ESC[97;5u", [press (KChar 'a') [MCtrl]])
        , ("\ESC[97;1:3u", [KeyReport Release (KChar 'a') []])
        , ("\ESC[108;1:2u", [KeyReport Repeat (KChar 'l') []])
        , ("\ESC[97;2;65u", [press (KChar 'A') []])
        , ("\ESC[57441;2u", [press (KModifier MShift) [MShift]])
        , ("\ESC[57441;1:3u", [KeyReport Release (KModifier MShift) []])
        , ("\ESC[27u", [press KEsc []])
        , ("\ESC[13;2u", [press KEnter [MShift]])
        , ("\ESC[13;3u", [press KEnter [MAlt]])
        , ("\ESC[9;2u", [press KBackTab []])
        , ("\ESC[3;1:3~", [KeyReport Release KDel []])
        , ("\ESC[?0u", [KeyboardFlags 0])
        , ("\ESC[?27u", [KeyboardFlags 27])
        , ("\ESC[?2026;2$y", [SynchronizedOutput True])
        , ("\ESC[?2026;0$y", [SynchronizedOutput False])
        , ("\ESC[?62;4;22c", [Attributes [62, 4, 22]])
        , ("\ESC_Gi=31;OK\ESC\\", [GraphicsReply True])
        , ("\ESC_Gi=31;ENOTSUPPORTED:no\ESC\\", [GraphicsReply False])
        ]
    wrong = [show bytes <> ": " <> show got <> " but " <> show expected | (bytes, expected) <- cases, let got = parse bytes, got /= (expected, "")]

incompleteInputWaits :: Property
incompleteInputWaits = map parse ["\ESC", "\ESC[", "\ESC[1;", "\195", "a\ESC[1", "\ESC_Gi=3"] === [([], "\ESC"), ([], "\ESC["), ([], "\ESC[1;"), ([], "\195"), ([KeyReport Press (KChar 'a') []], "\ESC[1"), ([], "\ESC_Gi=3")]

screenOnlyChanges :: Property
screenOnlyChanges = counterexample (show observed) (observed == expected)
  where
    layer left top text = Layer (Rectangle left top (Text.length text) 1) [[Span plainStyle text]]
    base = compose 10 3 [layer 0 0 "abcdefghij", layer 0 1 "klmnopqrst", layer 0 2 "uvwxyzabcd"]
    changed = compose 10 3 [layer 0 0 "abcdefghij", layer 0 1 "klmnXpqrst", layer 0 2 "uvwxyzabcd"]
    wide = compose 6 1 [Layer (Rectangle 0 0 6 1) [[Span plainStyle "a\26085\26412z"]], layer 1 0 "X"]
    output screen next = maybe "" (LazyByteString.toStrict . toLazyByteString) (transition Palette256 screen Nothing thinCursor next Nothing thinCursor)
    contains needle bytes = needle `ByteString.isInfixOf` bytes
    first = output Nothing base
    repeated = output (Just base) changed
    observed =
        ( contains "\ESC[2J" first
        , contains "abcdefghij" first
        , contains "klmnopqrst" first
        , output (Just base) base
        , contains "\ESC[2;5H" repeated
        , contains "X" repeated
        , contains "abcdef" repeated
        , contains "\ESC[?2026h" repeated
        , contains "\ESC[?2026l" repeated
        , map (.cluster) (wideRow wide)
        )
    wideRow screen = case screen.rows of
        row : _ -> [g | g@Glyph{} <- row]
        [] -> []
    expected =
        ( True
        , True
        , True
        , ""
        , True
        , True
        , False
        , True
        , True
        , ["a", "X", " ", "\26412", "z"]
        )

picturesAreEncoded :: Property
picturesAreEncoded = counterexample (show (kittyChunks, shownAs, pngKeys, sixelText)) (kittyChunks == (10, True, True) && shownAs == (True, True) && pngKeys && sixelOk)
  where
    big = Picture 100 100 (RawPixels (ByteString.replicate 30000 200))
    cells = Rectangle 2 3 10 5
    bytesOf = LazyByteString.toStrict . toLazyByteString
    kittyOut = bytesOf (Graphics.transmit Graphics.Kitty 7 big)
    chunks = ByteString.split 0x1b kittyOut
    kittyChunks = (length [() | c <- chunks, "_G" `ByteString.isPrefixOf` c], "a=t,f=24,s=100,v=100,i=7,q=2" `ByteString.isInfixOf` kittyOut, "m=0;" `ByteString.isInfixOf` kittyOut && length (filter ("m=1;" `ByteString.isInfixOf`) chunks) == 9)
    shownTall = bytesOf (Graphics.put Graphics.Kitty 7 (Placement "tall" cells cells [] (Picture 10 100 (PngFile "x"))))
    shownWide = bytesOf (Graphics.put Graphics.Kitty 7 (Placement "wide" cells cells [] (Picture 400 100 (PngFile "x"))))
    shownAs = ("\ESC[4;3H" `ByteString.isPrefixOf` shownTall && "i=7,p=1,x=0,y=0,w=10,h=100,c=1,r=5," `ByteString.isInfixOf` shownTall, "i=7,p=1,x=0,y=0,w=400,h=100,c=10,r=1," `ByteString.isInfixOf` shownWide)
    pngKeys = "a=t,f=100,i=3,q=2,m=0;eA==" `ByteString.isInfixOf` bytesOf (Graphics.transmit Graphics.Kitty 3 (Picture 1 1 (PngFile "x")))
    small = Picture 2 7 (RawPixels (ByteString.concat (replicate 14 (ByteString.pack [255, 0, 0]))))
    sixelText = decodeUtf8 (bytesOf (Graphics.sixel small))
    sixelOk = ("\ESCPq\"1;1;2;7" `Text.isPrefixOf` sixelText) && ("#48;2;100;0;0" `Text.isInfixOf` sixelText) && ("\ESC\\" `Text.isSuffixOf` sixelText) && Text.count "-" sixelText == 2 && Text.count "$" sixelText == 2 && LazyByteString.null (toLazyByteString (Graphics.sixel (Picture 1 1 (PngFile "x"))))

holdingSelects :: Property
holdingSelects = observed === (True, False, True, True, True)
  where
    start = textWindow False quick (4, 5)
    press w k = fst (pressKey (KChar k) [] w)
    held = press start 'd'
    modeAfter = (.extending)
    observed =
        ( modeAfter held
        , modeAfter (handleRelease (KChar 'd') [] (press held 'l'))
        , modeAfter (handleRelease (KChar 'd') [] held)
        , modeAfter (fst (handleRepeat 80 24 (KChar 'd') [] held))
        , modeAfter (handleRelease (KChar 'x') [] (press held 'l'))
        )

renderNodesAreKeptUntilTheirContentChanges :: Property
renderNodesAreKeptUntilTheirContentChanges = ioProperty do
    let original = textWidget Wrapped True "one two three"
        moved = case leafAt [Coordinates (Number 0) 0] (pressKeys "ll" (scene (stack False [Leaf original]) (InText [Coordinates (Number 0) 0]))) of
            Just t -> t.widget
            _ -> original
        typedInto = case leafAt [Coordinates (Number 0) 0] (pressKeys "iXY" (scene (stack False [Leaf original]) (InText [Coordinates (Number 0) 0]))) of
            Just t -> t.widget
            _ -> original
        same = set collapseL Whole original
        collapsed = set collapseL Collapsed original
        node t = evaluate (look t) >>= makeStableName
        pressKeys keys w = typed keys w
    nodes <- mapM node [original, moved, same, collapsed, typedInto]
    pure
        ( counterexample
            (show (collapsed ^. collapseL == Collapsed, contents typedInto))
            ( case nodes of
                [o, m, s, c, i] -> (o == m, o == s, o /= c, o /= i) == (True, True, True, True) && collapsed ^. collapseL == Collapsed && contents typedInto == "XYone two three"
                _ -> False
            )
        )

markdownMarksAreGone :: Property
markdownMarksAreGone = counterexample (unlines (map show observed)) (observed == expected)
  where
    widget source = textWidget Markdown False source
    shownOf source = foldr (:) [] (shownLines (widget source))
    rowsOf width source = [Text.pack (map (.character) row) | line <- laidAt (widget source).look width 0, row <- line.displayRows]
    emphases source = [line.emphasisAt k | line <- laidAt (widget source).look 40 0, k <- [0 .. 12]]
    observed =
        [ show (shownOf "**bold** and *it* and `code`")
        , show (take 4 (emphases "**bold** and *it*"))
        , show (shownOf "hi <@123> <@!5> <@&9> <#77> <:smile:42> <a:wave:43> done")
        , show (shownOf "`<@1>` stays")
        , show (shownOf "> quoted\n\n- one\n- two\n\n1. first")
        , show (rowsOf 20 "> quoted\n\n- one\n- two\n\n1. first")
        , show (shownOf "| a | bb |\n|---|---|\n| ccc | d |")
        , show (rowsOf 30 "| a | bb |\n|---|---|\n| ccc | d |")
        , show (rowsOf 6 "| alpha beta | x |\n|---|---|\n| gamma | y |")
        , show (shownOf "```\ncode  here\n```")
        ]
    expected =
        [ show ["bold and it and code" :: Text]
        , show [Strong, Strong, Strong, Strong]
        , show ["hi @123 @5 @9 #77 :smile: :wave: done" :: Text]
        , show ["<@1> stays" :: Text]
        , show ["quoted", "", "one", "two", "", "first" :: Text]
        , show ["│ quoted", "", "- one", "- two", "", "1. first" :: Text]
        , show ["a bb", "ccc d" :: Text]
        , show ["a    bb", "ccc  d " :: Text]
        , show ["alp  x", "ha    ", "bet   ", "a     ", "gam  y", "ma    " :: Text]
        , show ["code  here" :: Text]
        ]

haskellTokensAreTold :: Property
haskellTokensAreTold = counterexample (unlines (map show observed)) (observed == expected)
  where
    observed = map (highlight . fst) cases
    expected = map snd cases
    plain = Token Nothing
    cases =
        [ ("if x then 1 else 2.5e-3", [[Token (Just Keyword) "if", plain " x ", Token (Just Keyword) "then", plain " ", Token (Just NumberLiteral) "1", plain " ", Token (Just Keyword) "else", plain " ", Token (Just NumberLiteral) "2.5e-3"]])
        , ("map (+ 0x1F) xs'", [[plain "map (", Token (Just Operator) "+", plain " ", Token (Just NumberLiteral) "0x1F", plain ") xs'"]])
        , ("putStrLn \"a \\\" b\" -- done", [[plain "putStrLn ", Token (Just StringLiteral) "\"a \\\" b\"", plain " ", Token (Just Comment) "-- done"]])
        , ("a --> b", [[plain "a ", Token (Just Operator) "-->", plain " b"]])
        , ("'x' : 'a", [[Token (Just StringLiteral) "'x'", plain " ", Token (Just Operator) ":", plain " 'a"]])
        , ("f {- one\ntwo {- nested -} -} g", [[plain "f ", Token (Just Comment) "{- one"], [Token (Just Comment) "two {- nested -} -}", plain " g"]])
        , ("\"unfinished\nstill", [[Token (Just StringLiteral) "\"unfinished"], [Token (Just StringLiteral) "still"]])
        , ("[sh|ls -la|] x", [[Token (Just StringLiteral) "[sh|ls -la|]", plain " x"]])
        , ("[hs|map (+ 1) xs|] x", [[plain "[hs|map (", Token (Just Operator) "+", plain " ", Token (Just NumberLiteral) "1", plain ") xs|] x"]])
        , ("[text|a #{show 1} b|]", [[Token (Just StringLiteral) "[text|a ", plain "#{show ", Token (Just NumberLiteral) "1", plain "}", Token (Just StringLiteral) " b|]"]])
        ]

statements :: Bool -> Focus -> [[Span]]
statements open = statementsFocused open True

statementsFocused :: Bool -> Bool -> Focus -> [[Span]]
statementsFocused open focused focus = fst (drawWindow 40 12 (unfocused focused (scene root focus)))
  where
    example text = Statement.Statement{Statement.label = Nothing, Statement.started = Just (Time.LocalTime (Time.fromGregorian 2026 11 25) (Time.TimeOfDay 12 34 0)), Statement.command = "(" <> text <> ")", Statement.editable = True, Statement.open = open, Statement.commandOpen = open, Statement.flipped = mempty, Statement.took = Just 3, Statement.spinner = Nothing, Statement.outputs = [Statement.Shown "one", Statement.Shown "two"]}
    root = Branch (Grid (positional [[Statement.widget 40 (example "ls")], [Statement.widget 40 (example "pwd")]]) True True)

spansText :: [Span] -> Text
spansText = Text.concat . map (.text)

statementsHaveNoMarks :: Property
statementsHaveNoMarks = conjoin [counterexample (show open) (not (Text.any (`elem` ("•×▶" :: String)) (Text.concat (map spansText (statements open (OnWidget [Coordinates (Number 0) 0])))))) | open <- [False, True]]

aStatementsTimeIsFlushRight :: Property
aStatementsTimeIsFlushRight = map (\row -> (Text.length (spansText row), "12:34" `Text.isSuffixOf` spansText row)) (take 1 (statements False (OnWidget [Coordinates (Number 0) 0]))) === [(40, True)]

aStatementsOutputsOpenOneByOneAndAllAtOnce :: Property
aStatementsOutputsOpenOneByOneAndAllAtOnce = conjoin [counterexample name (seen === wanted) | (name, seen, wanted) <- cases]
  where
    (width, height) = (100, 60)
    outputOf letter = Display.Plain (Text.unlines [letter <> Text.pack (show n) | n <- [1 .. 9 :: Int]])
    cells = Cells.finish width height 0 0.01 (Cells.Succeeded (Just (Display.Stack [outputOf "a", outputOf "b"]))) Nothing (Cells.add width height (Time.LocalTime (Time.fromGregorian 2026 11 25) (Time.TimeOfDay 12 34 0)) "(x)" Cells.empty)
    press cs (key, modifiers) = fst (Cells.press Window.handleKey width height key modifiers cs)
    inside = (KChar 'k', [MCtrl])
    down = (KChar 'j', [])
    enter = (KEnter, [])
    shownAfter keys = let rows = map spansText (frame width height (cellsScene (foldl press cells keys))).rows in (length (filter ("9 lines" `Text.isInfixOf`) rows), any ("a1" `Text.isInfixOf`) rows, any ("b1" `Text.isInfixOf`) rows)
    cases =
        [ ("open, as the latest command is", shownAfter [], (0, True, True))
        , ("the widget collapses all", shownAfter [enter], (2, False, False))
        , ("the first output collapses alone", shownAfter [inside, down, enter], (1, False, True))
        , ("the second output collapses alone", shownAfter [inside, down, down, enter], (1, True, False))
        , ("the command does not collapse the outputs", shownAfter [inside, enter], (0, True, True))
        , ("the widget opens all again", shownAfter [enter, enter], (0, True, True))
        , ("an output opens alone in a collapsed widget", shownAfter [enter, inside, down, enter], (1, True, False))
        ]

eachOutputHasItsOwnDefault :: Property
eachOutputHasItsOwnDefault = conjoin [counterexample name (states statement === wanted) | (name, statement, wanted) <- cases]
  where
    base = Statement.Statement{Statement.label = Nothing, Statement.started = Nothing, Statement.command = "(x)", Statement.editable = True, Statement.open = False, Statement.commandOpen = False, Statement.flipped = mempty, Statement.took = Nothing, Statement.spinner = Nothing, Statement.outputs = [Statement.Opened (Statement.Shown "a"), Statement.Shown "b"]}
    states statement = zipWith (Statement.opened statement) [0 ..] statement.outputs
    cases =
        [ ("by default", base, [True, False])
        , ("the widget opens all", Statement.toggled Statement.Everything base, [True, True])
        , ("the widget collapses all", Statement.toggled Statement.Everything (Statement.toggled Statement.Everything base), [False, False])
        , ("an output collapses alone", Statement.toggled (Statement.OutputAt 0) base, [False, False])
        , ("an output opens alone", Statement.toggled (Statement.OutputAt 1) base, [True, True])
        ]

openStatementsArePadded :: Property
openStatementsArePadded = (blank <$> take 1 (opened), blank (opened !! 4), any (not . blank) (take 1 (statements False (OnWidget [Coordinates (Number 0) 0]))), any reversedSpan (concat (take 1 opened))) === ([True], True, True, False)
  where
    opened = statements True (OnWidget [Coordinates (Number 0) 0])
    blank = Text.null . Text.strip . spansText
    reversedSpan s = s.style.reversed

paddedStatement :: Bool -> Bool -> [Statement.Output] -> ([[Span]], Bool)
paddedStatement open commandOpen outputs = (rows, Text.null (Text.strip (Text.concat (map spansText (take 1 rows)))))
  where
    rows = fst (drawWindow 40 8 (scene (Branch (Grid (positional [[Statement.widget 40 statement]]) True True)) (OnWidget [Coordinates (Number 0) 0])))
    statement = Statement.Statement{Statement.label = Nothing, Statement.started = Nothing, Statement.command = "(first\nsecond)", Statement.editable = True, Statement.open = open, Statement.commandOpen = commandOpen, Statement.flipped = mempty, Statement.took = Nothing, Statement.spinner = Nothing, Statement.outputs = outputs}

aStatementIsPaddedWhenAnyPartIsOpenAndOnlyThen :: Property
aStatementIsPaddedWhenAnyPartIsOpenAndOnlyThen = conjoin [counterexample name (snd (paddedStatement open commandOpen outputs) === wanted) | (name, open, commandOpen, outputs, wanted) <- cases]
  where
    shown = [Statement.Shown "one"]
    cases =
        [ ("nothing open", False, False, shown, False)
        , ("no outputs", False, False, [], False)
        , ("only the command", False, True, shown, True)
        , ("only the outputs", True, False, shown, True)
        , ("only an output that opens by itself", False, False, [Statement.Opened (Statement.Shown "one")], True)
        , ("everything", True, True, shown, True)
        ]

anAutomaticallyOpenOutputLeavesTheCommandCollapsed :: Property
anAutomaticallyOpenOutputLeavesTheCommandCollapsed = conjoin [counterexample (show rows) (any ("one" `Text.isInfixOf`) rows), counterexample (show rows) (any ("first" `Text.isInfixOf`) rows), counterexample (show rows) (not (any ("second" `Text.isInfixOf`) rows))]
  where
    rows = map spansText (fst (paddedStatement False False [Statement.Opened (Statement.Shown "one")]))

aRunningStatementSpinsInItsStamp :: Property
aRunningStatementSpinsInItsStamp = map (Text.takeEnd 13 . spansText) (take 1 (fst (drawWindow 40 3 (scene (Branch (Grid (positional [[Statement.widget 40 running']]) True True)) (OnWidget []))))) === ["     \10251  12:34"]
  where
    running' = Statement.Statement{Statement.label = Nothing, Statement.started = Just (Time.LocalTime (Time.fromGregorian 2026 11 25) (Time.TimeOfDay 12 34 0)), Statement.command = "(x)", Statement.editable = True, Statement.open = False, Statement.commandOpen = False, Statement.flipped = mempty, Statement.took = Nothing, Statement.spinner = Just "\10251", Statement.outputs = []}

aCollapsedOutputShowsItsSummary :: Property
aCollapsedOutputShowsItsSummary = counterexample (Text.unpack (Text.unlines rows)) (filter (not . Text.null) (map Text.stripEnd (drop 1 rows)) === wanted)
  where
    rows = map spansText (fst (drawWindow 60 12 (scene (Branch (Grid (positional [[Statement.widget 60 collapsed]]) True True)) (OnWidget []))))
    changes = [Diff.FileDiff (Just "a.txt") [Diff.Hunk 1 2 1 3 [Diff.Context "a", Diff.Removed "b", Diff.Added "c", Diff.Added "d"]], Diff.FileDiff (Just "b.txt") [Diff.Hunk 1 1 1 1 [Diff.Removed "x", Diff.Added "y"]]]
    outputs = [Statement.Shown "one\ntwo\nthree\n", Statement.Shown "only\n", Statement.Coded "f x = x", Statement.Written "" "\nfirst line\nsecond line", Statement.Diffed changes, Statement.Tabulated [Wrapped, Wrapped] [["a", "b"], ["c", "d"]], Statement.Headed "Title" (Statement.Shown "one\ntwo")]
    collapsed = Statement.Statement{Statement.label = Nothing, Statement.started = Nothing, Statement.command = "(x)", Statement.editable = True, Statement.open = False, Statement.commandOpen = False, Statement.flipped = mempty, Statement.took = Nothing, Statement.spinner = Nothing, Statement.outputs = outputs}
    wanted = ["\9500 3 lines", "\9500 only", "\9500 f x = x", "\9500 first line", "\9500 Edited 2 files, +3/-2 lines", "\9500 2 rows", "\9492 Title", "  2 lines"]

selectingAStatementSelectsItsGutter :: Property
selectingAStatementSelectsItsGutter = conjoin [counterexample (show focus) (any (\s -> s.style.reversed) (concatMap (take 1) gutters) === gutterReversed) | (focus, gutterReversed) <- [(OnWidget [Coordinates (Number 0) 0], True), (OnWidget [Coordinates (Number 0) 0, Coordinates (Number 1) 0], False), (OnWidget [Coordinates (Number 0) 0, Coordinates (Number 0) 0], False)], let gutters = [row | row <- statements False focus, any (`Text.isPrefixOf` spansText row) ["├", "│", "└"]]]

shadeOfStyle :: Style -> Shade
shadeOfStyle style
    | style.reversed = Reversed
    | style.shaded = Shaded
    | otherwise = Unshaded

selectionsAreDrawnByOneRuleWhateverIsSelected :: Property
selectionsAreDrawnByOneRuleWhateverIsSelected = conjoin [counterexample (name <> ": " <> show (focused, shown)) (shown === wanted) | (name, focus, wantedWhenFocused, wantedWhenNot, at, columns) <- cases, focused <- [True, False], let wanted = replicate (length columns) (if focused then wantedWhenFocused else wantedWhenNot), let shown = map shadeOfStyle (stylesOf focused focus at columns)]
  where
    stylesOf focused focus at columns = case [row | row <- statementsFocused False focused focus, at `Text.isPrefixOf` spansText row] of
        row : _ -> take (length columns) (drop (minimum columns) (concat [replicate (Text.length s.text) s.style | s <- row]))
        [] -> []
    cases =
        [ ("a text's selection", InText [Coordinates (Number 0) 0, Coordinates (Number 0) 0], Reversed, Shaded, "(ls)", [0])
        , ("a widget selected alone: the body", OnWidget [Coordinates (Number 0) 0, Coordinates (Number 1) 0], Reversed, Shaded, "\9500 one", [2, 3, 4])
        , ("a widget selected alone: the gutter mark stays as it is", OnWidget [Coordinates (Number 0) 0, Coordinates (Number 1) 0], Unshaded, Unshaded, "\9500 one", [0, 1])
        , ("a statement selected: the body", OnWidget [Coordinates (Number 0) 0], Reversed, Shaded, "\9500 one", [2, 3, 4])
        , ("a statement selected: the gutter marks", OnWidget [Coordinates (Number 0) 0], Reversed, Shaded, "\9500 one", [0, 1])
        , ("a statement selected: the gutter marks of its last widget", OnWidget [Coordinates (Number 0) 0], Reversed, Shaded, "\9492 two", [0, 1])
        ]

highlightingKeepsEveryCharacter :: Property
highlightingKeepsEveryCharacter = forAll (Text.pack <$> listOf (elements ("ab1_'\"\\-{}[]|$()\n \t.e+0x#" :: String))) \text ->
    Text.intercalate "\n" [Text.concat [token.text | token <- line] | line <- highlight text] === text

theMinibufferHighlightsWhatIsTyped :: Property
theMinibufferHighlightsWhatIsTyped = counterexample (show styled) (styled == expected)
  where
    typedInto = foldl (\acc c -> case acc of Minibuffer.Editing b -> Minibuffer.press 80 24 (KChar c) [] b; other -> other) (Minibuffer.Editing (Minibuffer.open [])) ("if \"a\" then 7 -- c" :: String)
    styled = case typedInto of
        Minibuffer.Editing minibuffer -> [(span'.text, span'.style) | row <- (Minibuffer.inputFrame 80 1 minibuffer).rows, span' <- row, not (Text.all (== ' ') span'.text)]
        _ -> []
    expected =
        [ ("(", plainStyle)
        , ("if", plainStyle{bold = True})
        , ("\"a\"", plainStyle{foreground = Just (Indexed 2)})
        , ("then", plainStyle{bold = True})
        , ("7", plainStyle{foreground = Just (Indexed 5)})
        , ("-- c", plainStyle{foreground = Just (Indexed 3)})
        ]

historyHighlightsItsCommands :: Property
historyHighlightsItsCommands = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    shell1 <- shellStatement ("if True then 1 else 2") shell0 >>= awaitingCells 1
    shell2 <- shellStatement ("0") shell1 >>= awaitingCells 2
    let (row, glyphs) = fromMaybe ("", []) (listToMaybe [(text, row') | (text, row') <- screenRows shell2, "(if" `Text.isPrefixOf` text])
        styleOf word = case drop (Text.length (fst (Text.breakOn word row))) glyphs of
            Glyph _ style : _ -> style
            _ -> plainStyle
    pure (map styleOf ["if", "True", "then", "1"] === [plainStyle{bold = True}, plainStyle, plainStyle{bold = True}, plainStyle{foreground = Just (Indexed 5)}])

copyingAWholeWidget :: Property
copyingAWholeWidget = (copied, shown) === ("**bold** <@1>\n- item", "bold @1\n\nitem")
  where
    source = "**bold** <@1>\n- item"
    w = scene (stack True [Leaf (textWidget Markdown False source)]) (OnWidget [Coordinates (Number 0) 0])
    Register copied _ = (fst (pressKey (KChar 'c') [] w)).register
    shown = case leafAt [Coordinates (Number 0) 0] w of
        Just t -> Text.intercalate "\n" (foldr (:) [] (shownLines t.widget))
        _ -> ""

selectingByRowsStaysInTheText :: Property
selectingByRowsStaysInTheText = (w'.focus, selectedLength > 150) === (InText [Coordinates (Number 0) 0], True)
  where
    paragraph = Text.unwords (replicate 60 "what")
    w = scene (stack True [Leaf (textWidget Justified False paragraph), Leaf (textWidget Wrapped False "next")]) (InText [Coordinates (Number 0) 0])
    w' = typed "djjj" w
    selectedLength = case leafAt [Coordinates (Number 0) 0] w' of
        Just t -> Text.length (selectionContents t)
        _ -> 0

wordsGoOnIntoTheNextText :: Property
wordsGoOnIntoTheNextText = observed === expected
  where
    w = scene (stack True [Leaf (textWidget Wrapped False "one two"), Leaf (textWidget Wrapped False "three four")]) (InText [Coordinates (Number 0) 0])
    state keys = let w' = typed keys w in (w'.focus, case leafAt (focusPath w'.focus) w' of Just t -> selectionContents t; _ -> "")
    observed = [state "ww", state "www", state "wwww", state "wwwww", state "wwwW", state "wwwWW"]
    expected = [(InText [Coordinates (Number 0) 0], "two"), (InText [Coordinates (Number 1) 0], "three "), (InText [Coordinates (Number 1) 0], "four"), (InText [Coordinates (Number 1) 0], "four"), (InText [Coordinates (Number 0) 0], "two"), (InText [Coordinates (Number 0) 0], "one ")]

selectingAcrossMarkdownBlocks :: Property
selectingAcrossMarkdownBlocks = counterexample (show trace) (all (\(focus', _) -> focus' == InText [Coordinates (Number 0) 0]) (take 11 trace) && and (zipWith (<) (map snd (take 11 trace)) (drop 1 (map snd (take 11 trace)))))
  where
    source = "first paragraph that goes on for a bit of text to wrap\n\nsecond paragraph\n\n- item one\n- item two\n\n```\ncode here\nmore code\n```\n\nlast"
    w = scene (stack True [Leaf (textWidget Markdown False source), Leaf (textWidget Wrapped False "next entry")]) (InText [Coordinates (Number 0) 0])
    step state _ = typed "j" state
    states = scanl step (typed "d" w) [1 :: Int .. 12]
    sizeOf s = case leafAt [Coordinates (Number 0) 0] s of
        Just t -> Text.length (selectionContents t)
        _ -> 0
    trace = [(s.focus, sizeOf s) | s <- states]

picturesTakeTheirRows :: Property
picturesTakeTheirRows = (inView, partlyOut, Text.concat shown) === ([("shot.png", 12)], [("shot.png", 12)], "before\n\n\n\nafter")
  where
    source = "before\n\n![a shot](shot.png)\n\nafter"
    w = scene (stack True [Leaf (textWidget Markdown False source)]) (OnWidget [Coordinates (Number 0) 0])
    placed height = [(name, r.height) | (name, r) <- (frame 60 height w).pictures]
    inView = placed 40
    partlyOut = placed 8
    shown = case leafAt [Coordinates (Number 0) 0] w of
        Just t -> [Text.intercalate "\n" (foldr (:) [] (shownLines t.widget))]
        _ -> []

selectingByRowsNeverLeavesEarly :: Property
selectingByRowsNeverLeavesEarly = forAll (elements sources) \source -> forAll (choose (12, 90)) \width -> forAll (elements [False, True]) \withDecoration -> forAll (choose (6, 40)) \height -> forAll (listOf (elements "wlhjk")) \approach -> forAll (elements [False, True]) \fromBelow -> check withDecoration source width height (if fromBelow then 'k' : approach else approach) fromBelow
  where
    prose :: Text
    prose = "one paragraph that goes on for long enough to take several rows of the window it is shown in"
    sources =
        [ [text|
            #{prose}

            #{prose}

            #{prose}
            |]
        , [text|
            #{prose}

            - #{prose}
            - second item
            - third item

            #{prose}
            |]
        , [text|
            > #{prose}

            > second quote line

            #{prose}
            |]
        , [text|
            #{prose}

            ```
            code here

            more code
            ```

            #{prose}
            |]
        , [text|
            # heading

            #{prose}

            1. one
            2. two

            | a | b |
            |---|---|
            | c | d |

            #{prose}
            |]
        , "a\n\nb\n\nc\n\nd\n\ne"
        , [text|
            Found it. Here is what I see, and what I would change, without having touched anything yet:

            1. **Cache refresh** waits for `refreshInterval`, a constant of four minutes, so the spec sleeps through a shortened copy of it: 22 seconds.
            2. **Restart** waits for `restartBackoff` (five seconds) per attempt, and the spec makes four attempts.
            3. **Rollover** fills a real context window before it triggers.

            The smallest change is to make the first two fields of the daemon's config, with the old values as defaults:

            ```haskell
            data Timing = Timing
                { refreshInterval :: NominalDiffTime
                , restartBackoff :: NominalDiffTime
                }

            defaultTiming :: Timing
            defaultTiming = Timing {refreshInterval = 4 * 60, restartBackoff = 5}
            ```

            The specs would then pass `Timing 1 0.1`, which takes the three of them from about 100 seconds to under 10. The rollover spec I would leave alone for now: it needs a smaller fake context, which is a bigger change.
            |]
        , [text|
            what i would change:
            - first thing to change
            - second thing to change
            - third thing to change
            - fourth
            |]
        , [text|
            what i would change
            soft broken line two
            line three goes on a bit
            line four
            line five
            |]
        , [text|
            what i would change:

            1. first
               - nested one
               - nested two
            2. second

            > quoted
            > still quoted

            last words
            |]
        , "what i would change\n\n\n\nthree blank lines above\n\n  indented\n\n\tTabbed code\n\nend"
        ]
    check withDecoration source width height approach fromBelow =
        let entry = (textWidget Markdown False source){marker = if withDecoration then Just '·' else Nothing, stamp = if withDecoration then "12:34" else "", heading = if withDecoration then Just "agent" else Nothing}
            w = scene (stack True [Leaf entry, Leaf (textWidget Wrapped False "next entry")]) (InText [Coordinates (Number (if fromBelow then 1 else 0)) 0])
            states = take 80 (iterate (\s -> fst (handleKey width height (KChar 'j') [] s)) (typed "d" (typed approach w)))
            textOf = leafAt [Coordinates (Number 0) 0]
            original = maybe (textWidget Wrapped False "") (.widget) (textOf w)
            shown = shownLines original
            shownEnd = Text.length (Text.intercalate "\n" (foldr (:) [] shown))
            lastLineRows = rowsOfLine (layoutWidth width original) original (length shown - 1)
            lastRowLength = maybe 0 length (listToMaybe (reverse lastLineRows))
            inside = takeWhile (\s -> s.focus == InText [Coordinates (Number 0) 0]) states
            ends = map (maybe 0 (\t -> t.state.selection.end) . textOf) inside
            approachedOut = case textOf (typed approach w) of
                Nothing -> True
                Just _ -> (typed approach w).focus /= InText [Coordinates (Number 0) 0]
            grew = [i | (i, a', b) <- zip3 [0 :: Int ..] ends (drop 1 ends), b <= a']
            leftFromLastRow = length inside == length states || maybe False (\t -> shownEnd - t.state.selection.end <= lastRowLength) (textOf (last inside))
         in counterexample (show (Text.take 20 source, width, height, withDecoration, approach, grew, shownEnd, take 24 ends, length inside)) (approachedOut || (null grew && leftFromLastRow))

selectingExtendsFromTheColumnOfTheRightEnd :: Property
selectingExtendsFromTheColumnOfTheRightEnd = (afterFirst, afterSecond) === (Just "The rollover spec I would leave alone for now it needs a smaller fake cont", InText [Coordinates (Number 1) 0])
  where
    paragraph = "The rollover spec I would leave alone for now it needs a smaller fake context which is a bigger change"
    w = scene (stack True [Leaf (textWidget Markdown False paragraph), Leaf (textWidget Wrapped False "next entry")]) (InText [Coordinates (Number 1) 0])
    selectedAfter keys = typed keys w
    afterFirst = case leafAt [Coordinates (Number 0) 0] (selectedAfter "kkdj") of
        Just t -> Just (selectionContents t)
        _ -> Nothing
    afterSecond = (selectedAfter "kkdjj").focus

movingByRowsKeepsTheColumn :: Property
movingByRowsKeepsTheColumn = counterexample (unlines wrong) (null wrong)
  where
    code = "data Timing = Timing\n    { refreshInterval :: NominalDiffTime\n    , restartBackoff :: NominalDiffTime\n    }\n\ndefaultTiming :: Timing"
    wrong =
        [ name <> " column " <> show c <> ": down to " <> show (startAfter "j") <> ", wanted " <> show downStart <> "; up to " <> show (startAfter "jk") <> ", wanted " <> show start
        | (name, original) <- [("wrapped", textWidget Wrapped False code), ("markdown", textWidget Markdown False ("```haskell\n" <> code <> "\n```"))]
        , c <- [0 .. 19]
        , let shown = foldr (:) [] (shownLines original)
              firstRow = fromMaybe 0 (findIndex (== "data Timing = Timing") shown)
              offsets = scanl (\o l -> o + Text.length l + 1) 0 shown
              start = offsets !! firstRow + c
              downStart = offsets !! (firstRow + 1) + c
              w = selecting firstText (Selection start (start + 1)) (scene (stack True [Leaf original]) (InText firstText))
              startAfter keys = case leafAt [Coordinates (Number 0) 0] (typed keys w) of
                Just t -> t.state.selection.start
                _ -> -1
        , startAfter "j" /= downStart || startAfter "jk" /= start
        ]

movingByRowsRemembersTheColumn :: Property
movingByRowsRemembersTheColumn = forAll (choose (0, 5)) \row -> forAll (choose (0, 36)) \c -> forAll (listOf (elements "jk")) \keys -> forAll (elements ["", "d"]) \mode -> check row c (take 8 (if mode == "d" then take 1 keys <> filter (`elem` take 1 (keys <> "j")) keys else keys)) mode
  where
    ls = ["data Timing = Timing", "    { refreshInterval :: NominalDiffTime", "    }", "", "defaultTiming :: Timing", "x"]
    offsets = scanl (\o l -> o + Text.length l + 1) 0 ls
    check row c0 keys mode =
        let c = min c0 (max 0 (Text.length (ls !! row) - 1))
            start = offsets !! row + c
            w = selecting firstText (Selection start (min (start + 1) (offsets !! row + Text.length (ls !! row)))) (scene (stack True [Leaf (textWidget Wrapped False (Text.intercalate "\n" ls))]) (InText firstText))
            end = typed (mode <> keys) w
            row' = last steps
            steps = scanl (\r k -> max 0 (min (length ls - 1) (if k == 'j' then r + 1 else r - 1))) row keys
            lineLength' = Text.length (ls !! row')
            col' = if lineLength' == 0 then 0 else min c (lineLength' - 1)
            expected = case (mode, take 1 keys) of
                ("d", "j") -> offsets !! row' + min lineLength' (if Text.null (ls !! row) then 0 else c + 1)
                ("d", "k") -> offsets !! row' + min lineLength' c
                _ -> offsets !! row' + col'
            observed = case leafAt [Coordinates (Number 0) 0] end of
                Just t -> if mode == "d" && take 1 keys == "j" then t.state.selection.end else t.state.selection.start
                _ -> -1
         in counterexample (show (row, c0, keys, mode, steps, observed, expected)) (end.focus /= InText [Coordinates (Number 0) 0] || observed == expected)

emulate :: Screen -> ByteString.ByteString -> [[(Text, Text)]]
emulate before bytes = grid (go (decodeUtf8 bytes) (0, 0) "" (cellsOf before))
  where
    cellsOf screen = [[(case g of Glyph c _ -> c; Covered -> "", case g of Glyph _ s -> sgrOf s; Covered -> "") | g <- row] | row <- screen.rows]
    grid = id
    width = before.width
    go input cursor@(row, col) sgr cells = case Text.uncons input of
        Nothing -> cells
        Just ('\ESC', rest) -> case Text.uncons rest of
            Just ('[', more) ->
                let (params, remainder) = Text.span (\c -> c < '@') more
                 in case Text.uncons remainder of
                        Just ('H', next) -> go next (position params) sgr cells
                        Just ('J', next) | params == "2" -> go next cursor sgr [[(" ", "") | _ <- r] | r <- cells]
                        Just ('m', next) -> go next cursor (normal params) cells
                        Just (_, next) -> go next cursor sgr cells
                        Nothing -> cells
            Just (_, more) -> go more cursor sgr cells
            Nothing -> cells
        Just (c, rest)
            | characterWidth c == 0 -> go rest cursor sgr (modifyCell cells row (col - 1) (\(base, s) -> (Text.snoc base c, s)))
            | col + characterWidth c > width -> go rest cursor sgr cells
            | characterWidth c == 2 -> go rest (row, col + 2) sgr (setCell (setCell (clearHalves cells row col 2) row col (Text.singleton c, sgr)) row (col + 1) ("", ""))
            | otherwise -> go rest (row, col + 1) sgr (setCell (clearHalves cells row col 1) row col (Text.singleton c, sgr))
    position params = case Text.splitOn ";" params of
        [r, c] -> (read (Text.unpack r) - 1, read (Text.unpack c) - 1)
        _ -> (0, 0)
    normal params = case Text.splitOn ";" params of
        "0" : rest -> Text.intercalate ";" rest
        other -> Text.intercalate ";" other
    setCell cells r c cell = modifyCell cells r c (const cell)
    modifyCell cells r c f = [if i == r then [if j == c then f cell else cell | (j, cell) <- zip [0 ..] cellsRow] else cellsRow | (i, cellsRow) <- zip [0 :: Int ..] cells]
    clearHalves cells r c w = foldl (\cs j -> cut cs j) cells [c .. c + w - 1]
      where
        inNew j = j >= c && j < c + w
        cut cs j =
            let rowCells = cs !! r
                coveredHere = fst (rowCells !! j) == ""
                wideHere = j + 1 < length rowCells && fst (rowCells !! (j + 1)) == "" && Text.any ((== 2) . characterWidth) (fst (rowCells !! j))
                left = if coveredHere && j > 0 && not (inNew (j - 1)) then setCell cs r (j - 1) (" ", "") else cs
             in if wideHere && not (inNew (j + 1)) then setCell left r (j + 1) (" ", "") else left

sgrOf :: Style -> Text
sgrOf style = normalise (Text.drop 2 (Text.dropEnd 1 (decodeUtf8 (LazyByteString.toStrict (toLazyByteString (select Palette256 style))))))
  where
    normalise params = case Text.splitOn ";" params of
        "0" : rest -> Text.intercalate ";" rest
        other -> Text.intercalate ";" other

terminalShowsTheScreen :: Property
terminalShowsTheScreen = forAll screens \(first, second, third) -> conjoin [check first second, check second third]
  where
    check before following = case transition Palette256 (Just before) Nothing thinCursor following Nothing thinCursor of
        Nothing -> property (before == following)
        Just out ->
            let bytes = LazyByteString.toStrict (toLazyByteString out)
                shown = emulate before bytes
                wanted = [[(case g of Glyph c _ -> c; Covered -> "", case g of Glyph _ s -> sgrOf s; Covered -> "") | g <- row] | row <- following.rows]
                compact = map (map (\(c, s) -> Text.unpack c <> (if Text.null s then "" else "{" <> Text.unpack s <> "}")))
                glyphsOf rendered = compact [[(case g of Glyph c _ -> c; Covered -> "~", case g of Glyph _ s -> sgrOf s; Covered -> "") | g <- row] | row <- rendered.rows]
             in counterexample (unlines ["before " <> show (glyphsOf before), "after  " <> show (glyphsOf following), "bytes  " <> show bytes, "shown  " <> show (compact shown)]) (shown == wanted)
    screens = (,,) <$> screen <*> screen <*> screen
    screen = do
        layers <- listOf1 layerOf
        pure (compose 9 3 layers)
    layerOf = do
        top <- choose (0, 2)
        left <- choose (0, 6)
        spans <- listOf1 ((\s text -> Span s text) <$> elements [plainStyle, plainStyle{bold = True}, plainStyle{reversed = True}, plainStyle{dim = True, italic = True}] <*> elements ["a", "b", " ", "xy", "\26085", "\26085\26412", "e\769", "h", "i", "hi", "\8230"])
        pure (Layer (Rectangle left top (min 9 (max 1 (sum (map (textWidth . (.text)) spans)))) 1) [spans])

clipboardGoesToAProgram :: Property
clipboardGoesToAProgram = ioProperty $ withSystemTempDirectory "clipboard" \directory -> do
    let received = directory </> "received"
        program = directory </> "taking"
        failing = directory </> "failing"
        text = Text.replicate 5000 "na\239ve \26085\26412 line\n"
    writeFile program ("#!/bin/sh\n# wl-copy refuses to run with a closed standard stream\n[ -e /proc/$$/fd/0 ] && [ -e /proc/$$/fd/1 ] && [ -e /proc/$$/fd/2 ] || exit 9\ncat > " <> received <> "\n")
    writeFile failing "#!/bin/sh\necho 'no display' >&2\nexit 3\n"
    mapM_ (`Files.setFileMode` 0o755) [program, failing]
    environment <- getEnvironment
    worked <- Clipboard.feed environment text (program, [])
    got <- decodeUtf8 <$> ByteString.readFile received
    failed <- Clipboard.feed environment "x" (failing, [])
    pure ((worked, got == text, failed) === (Right (), True, Left "failing failed (3): no display"))

clipboardIsTheDesktops :: Property
clipboardIsTheDesktops = map (fmap (takeFileName . fst) . Clipboard.clipboardOf) [[("WAYLAND_DISPLAY", "wayland-1"), ("DISPLAY", ":0")], [("WAYLAND_DISPLAY", ""), ("DISPLAY", ":0")], []] === [Just "wl-copy", Just "xclip", Nothing]

minibufferHasAHistory :: Property
minibufferHasAHistory = counterexample (unlines (map show observed)) (observed == expected && Minibuffer.modeName (afterKeys start [KUp, KUp, KEsc]) == "N")
  where
    history = ["(foo 1)", "(bar)", "(foo 22 x)"]
    start = Minibuffer.open history
    keyed mb k = case Minibuffer.press 80 24 k [] mb of
        Minibuffer.Editing b -> b
        _ -> mb
    typing :: Minibuffer.Minibuffer -> String -> Minibuffer.Minibuffer
    typing = foldl (\mb c -> keyed mb (KChar c))
    afterKeys :: Minibuffer.Minibuffer -> [Key] -> Minibuffer.Minibuffer
    afterKeys = foldl keyed
    state mb = (Minibuffer.typed mb, Minibuffer.suggestion mb)
    submitted mb = case Minibuffer.press 80 24 (KChar ')') [] mb of
        Minibuffer.Submitted text -> Just text
        _ -> Nothing
    observed =
        [ state start
        , state (typing start "fo")
        , state (typing start "ba")
        , state (typing start "zz")
        , state (typing start "   ")
        , state (keyed (typing start "fo") KRight)
        , (maybe "" id (submitted (keyed (typing start "fo") KRight)), Nothing)
        , state (typing (keyed (typing start "fo") KRight) "x")
        , state (typing (Minibuffer.open ["(foo 1)"]) "foo 1")
        , state (keyed (typing start "fo") KEsc)
        , state (afterKeys (typing start "fo") [KEsc, KChar 'l'])
        , state (afterKeys (typing start "fo") [KEsc, KChar 'k'])
        , state (afterKeys (typing start "fo") [KEsc, KChar 'k', KChar 'k'])
        , state (afterKeys (typing start "") [KEsc, KChar 'l'])
        , state (typing (keyed (typing start "fo") KEsc) "A")
        , state (afterKeys start [KUp])
        , state (afterKeys start [KUp, KUp])
        , state (afterKeys start [KUp, KUp, KUp])
        , state (afterKeys start [KUp, KUp, KUp, KUp])
        , state (afterKeys start [KUp, KUp, KDown])
        , state (afterKeys start [KUp, KDown])
        , state (afterKeys start [KUp, KUp, KEsc])
        , state (typing (afterKeys (typing start "fo") [KUp]) "!")
        , state (afterKeys (typing start "2") [KUp])
        , state (afterKeys (typing start "q") [KUp])
        ]
    expected =
        [ ("(", Nothing)
        , ("(fo", Just "o 1)")
        , ("(ba", Just "r)")
        , ("(zz", Nothing)
        , ("(   ", Nothing)
        , ("(foo 1", Just ")")
        , ("(foo 1)", Nothing)
        , ("(foo 1x", Nothing)
        , ("(foo 1", Just ")")
        , ("(fo", Just "o 1)")
        , ("(foo 1", Just ")")
        , ("(foo 1", Nothing)
        , ("(foo 1k", Nothing)
        , ("(", Nothing)
        , ("(fo", Just "o 1)")
        , ("(foo 1", Nothing)
        , ("(bar", Nothing)
        , ("(foo 22 x", Nothing)
        , ("(foo 22 x", Nothing)
        , ("(foo 1", Nothing)
        , ("(", Nothing)
        , ("(bar", Just ")")
        , ("(foo 1!", Nothing)
        , ("(foo 22 x", Nothing)
        , ("(q", Nothing)
        ]

textFlowsAroundTheStamp :: Property
textFlowsAroundTheStamp = forAll (choose (24, 90)) \width -> forAll (elements [Justified, Wrapped, Markdown]) \flow -> textFlowsAroundTheStampAt width flow

textFlowsAroundTheStampAt :: Int -> Flow -> Property
textFlowsAroundTheStampAt = check
  where
    paragraph = Text.unwords (take 120 (cycle ["a", "bb", "ccc", "dddd", "eeeee", "ffffff", "ggggggg", "hh", "i", "jjjj"]))
    check width flow =
        let widget = (textWidget flow False paragraph){stamp = "12:34", marker = Just '\183'}
            available = layoutWidth width widget
            rows = case laidFor available widget of
                line : _ -> line.displayRows
                [] -> []
            widths = map rowWidth rows
            letters = [c.character | row <- rows, c <- row, c.character /= ' ', c.character /= '-']
            drawn = fst (drawWindow width 40 (scene (stack False [Leaf widget]) (OnWidget [Coordinates (Number 0) 0])))
            drawnText row = Text.concat (map (.text) row)
            firstDrawn = maybe "" drawnText (listToMaybe drawn)
            laterReachRight = or [Text.length (Text.stripEnd (Text.drop (width - widget.margin - 6) (drawnText row))) > 0 | row <- drop 1 drawn]
         in counterexample (show (width, widths, firstDrawn)) $
                and
                    [ listToMaybe widths <= Just (available - 6)
                    , all (<= available) widths
                    , any (> available - 6) (drop 1 widths)
                    , Text.pack letters == Text.filter (\c -> c /= ' ') paragraph
                    , "12:34" `Text.isSuffixOf` Text.stripEnd firstDrawn
                    , laterReachRight
                    ]

selectionsStraddleWidgets :: Property
selectionsStraddleWidgets = counterexample (unlines (map show observed)) (observed == expected)
  where
    leaf editable text = Leaf (textWidget Wrapped editable text)
    markdownLeaf text = Leaf (textWidget Markdown False text)
    three editable = scene (stack True [leaf editable "one two three\nfour five", leaf editable "alpha beta", leaf editable "gamma delta"]) (InText [Coordinates (Number 0) 0])
    textAt w path = case leafAt path w of
        Just t -> (t.state.selection.start, t.state.selection.end)
        _ -> (-1, -1)
    registerAfter keys w = (\(Register r _) -> r) (typed keys w).register
    straddling w = isJust w.cursor.straddle
    gaps w = (w.focus, straddling w, map (textAt w) [[Coordinates (Number 0) 0], [Coordinates (Number 1) 0], [Coordinates (Number 2) 0]])
    escaped w = fst (pressKey KEsc [] w)
    fromLast = focusedOn (InText [Coordinates (Number 2) 0]) (three False)
    markdownWindow = scene (stack True [markdownLeaf "**bold** text and more", leaf False "next"]) (InText [Coordinates (Number 0) 0])
    observed =
        [ show (gaps (typed "djj" (three False)))
        , show (gaps (typed "djjj" (three False)))
        , show (gaps (typed "djjjk" (three False)))
        , show (gaps (typed "djjk" (three False)))
        , show (gaps (typed "djjkk" (three False)))
        , show (registerAfter "djjc" (three False))
        , show (registerAfter "djjjc" (three False))
        , show (registerAfter "dkc" fromLast)
        , show (registerAfter "d$c" markdownWindow)
        , show (registerAfter "c" (onCursor (\w -> w{Window.mode = Normal}) markdownWindow))
        , show (gaps (typed "djjx" (three True)), registerAfter "djjx" (three True))
        , show (map (textAt (typed "djjx" (three True))) [[Coordinates (Number 0) 0], [Coordinates (Number 1) 0]], map (\p -> case leafAt p (typed "djjx" (three True)) of Just t -> contents t.widget; _ -> "?") [[Coordinates (Number 0) 0], [Coordinates (Number 1) 0], [Coordinates (Number 2) 0]])
        , show (gaps (typed "djjl" (three False)))
        , show (gaps (escaped (typed "djj" (three False))), (escaped (typed "djj" (three False))).mode)
        , show (gaps (escaped (escaped (typed "djj" (three False)))))
        , show (gaps (typed "dwww" (scene (stack True [leaf False "one two", leaf False "three four"]) (InText [Coordinates (Number 0) 0]))))
        ]
    expected =
        [ show (InText [Coordinates (Number 1) 0], True, ([(0, 23), (0, 1), (0, 1)] :: [(Int, Int)]))
        , show (InText [Coordinates (Number 2) 0], True, ([(0, 23), (0, 10), (0, 1)] :: [(Int, Int)]))
        , show (InText [Coordinates (Number 1) 0], True, ([(0, 23), (0, 10), (0, 1)] :: [(Int, Int)]))
        , show (InText [Coordinates (Number 0) 0], False, ([(0, 23), (0, 1), (0, 1)] :: [(Int, Int)]))
        , show (InText [Coordinates (Number 0) 0], False, ([(0, 23), (0, 1), (0, 1)] :: [(Int, Int)]))
        , show ("one two three\nfour five\n\na" :: String)
        , show ("one two three\nfour five\n\nalpha beta\n\ng" :: String)
        , show ("alpha beta\n\ng" :: String)
        , show ("**bold** text and more" :: String)
        , show ("b" :: String)
        , show ((InText [Coordinates (Number 0) 0], False, ([(0, 0), (0, 1), (0, 1)] :: [(Int, Int)])), "one two three\nfour five\n\na" :: String)
        , show (([(0, 0), (0, 1)] :: [(Int, Int)]), ["", "lpha beta", "gamma delta"] :: [String])
        , show (InText [Coordinates (Number 1) 0], True, ([(0, 23), (0, 2), (0, 1)] :: [(Int, Int)]))
        , show ((InText [Coordinates (Number 1) 0], True, ([(0, 23), (0, 1), (0, 1)] :: [(Int, Int)])), Normal)
        , show (InText [Coordinates (Number 1) 0], False, ([(0, 1), (0, 1), (0, 1)] :: [(Int, Int)]))
        , show (InText [Coordinates (Number 1) 0], True, ([(0, 7), (0, 0), (-1, -1)] :: [(Int, Int)]))
        ]

widgetsAreSelectedLikeText :: Property
widgetsAreSelectedLikeText = counterexample (unlines (map show observed)) (observed == expected)
  where
    entry text = Leaf (textWidget Markdown True text)
    base = scene (stack True [entry "**one**", entry "two", entry "three"]) (OnWidget [Coordinates (Number 0) 0])
    escaped w = fst (pressKey KEsc [] w)
    registerAfter keys w = (\(Register r _) -> r) (typed keys w).register
    contentsAfter keys = [case leafAt [Coordinates (Number i) 0] (typed keys base) of Just t -> contents t.widget; _ -> "?" | i <- [0, 1, 2]]
    reversedRows keys = [all (\s -> s.style.reversed) row | row <- take 3 (filter (not . all (Text.null . Text.strip . (.text))) (fst (drawWindow 20 12 (typed keys base))))]
    observed =
        [ show ((typed "djj" base).focus, (typed "djj" base).widgetAnchor, coveredLeaves (typed "djj" base))
        , show (registerAfter "djjc" base)
        , show (registerAfter "c" base)
        , show (contentsAfter "djjx", registerAfter "djjx" base)
        , show (reversedRows "djj")
        , show (reversedRows "j")
        , show ((typed "djjj" base).widgetAnchor, (escaped (typed "dj" base)).widgetAnchor, (escaped (escaped (typed "dj" base))).widgetAnchor)
        ]
    expected =
        [ show (OnWidget [Coordinates (Number 2) 0], Just [Coordinates (Number 0) 0], [[Coordinates (Number 0) 0], [Coordinates (Number 1) 0], [Coordinates (Number 2) 0]])
        , show ("**one**\n\ntwo\n\nthree" :: String)
        , show ("**one**" :: String)
        , show (["", "", ""] :: [String], "**one**\n\ntwo\n\nthree" :: String)
        , show [True, True, True]
        , show [False, True, False]
        , show (Just [Coordinates (Number 0) 0], Just [Coordinates (Number 0) 0], Nothing :: Maybe Path)
        ]

aMotionWithNowhereToGoStaysAsABar :: Property
aMotionWithNowhereToGoStaysAsABar = observed === expected
  where
    two = selecting firstText (Selection 4 7) (scene (stack True [Leaf (textWidget Wrapped False "one two"), Leaf (textWidget Wrapped False "three four")]) (InText firstText))
    state keys = let w' = typed keys two in (w'.focus, case leafAt (focusPath w'.focus) w' of Just t -> (selectionContents t, t.state.selection.start); _ -> ("", 0))
    observed = [state "~w", state "~W", state "fz", state "~wf", state "w", state "~w~w"]
    expected =
        [ (InText [Coordinates (Number 0) 0], ("", 7))
        , (InText [Coordinates (Number 0) 0], ("", 4))
        , (InText [Coordinates (Number 0) 0], ("", 7))
        , (InText [Coordinates (Number 0) 0], ("", 7))
        , (InText [Coordinates (Number 1) 0], ("three ", 0))
        , (InText [Coordinates (Number 0) 0], ("", 7))
        ]

theGapsOfASelectionAcrossWidgetsAreSelected :: Property
theGapsOfASelectionAcrossWidgetsAreSelected = observed === expected
  where
    entry text = [Leaf (textWidget Wrapped False text)]
    spaced = scene (Branch (Grid (positional [entry "one two three", entry "four five", entry "six seven"]) False True)) (InText [Coordinates (Number 0) 0])
    rowsOf w = fst (drawWindow 30 14 w)
    selectedGaps w = length [() | row <- rowsOf w, all (Text.all (== ' ') . (.text)) row, not (null row), all (.style.reversed) row]
    observed = [selectedGaps spaced, selectedGaps (typed "dj" spaced), selectedGaps (typed "djj" spaced), selectedGaps (typed "djjjj" spaced), selectedGaps (fst (pressKey KEsc [] (fst (pressKey KEsc [] (typed "djj" spaced)))))]
    expected = [0, 1, 2, 2, 0]

movingBetweenWidgetsKeepsTheDepth :: Property
movingBetweenWidgetsKeepsTheDepth = counterexample (unlines (map show observed)) (observed == expected)
  where
    leaf name = Leaf (textWidget Wrapped False name)
    group names = stack False (map leaf names)
    columns = Branch (Grid (positional [[group ["a", "b"], group ["c", "d"]]]) False False)
    down = scene (stack False [group ["a", "b"], group ["c", "d"]]) . OnWidget
    across = scene columns . OnWidget
    nested = stack False [leaf "a", group ["b", "bb"]]
    ragged = scene (stack False [nested, leaf "e", group ["c", "d"]]) . OnWidget
    deeper = scene (stack False [nested, group ["c", "d"]]) . OnWidget
    focusAfter keys w = (typed keys w).focus
    observed :: [(String, Focus)]
    observed =
        [ ("down from b is c", focusAfter "j" (down [Coordinates (Number 0) 0, Coordinates (Number 1) 0]))
        , ("up from c is b", focusAfter "k" (down [Coordinates (Number 1) 0, Coordinates (Number 0) 0]))
        , ("right from b is c", focusAfter "l" (across [Coordinates (Number 0) 0, Coordinates (Number 1) 0]))
        , ("left from c is a, the edge it comes from", focusAfter "h" (across [Coordinates (Number 0) 1, Coordinates (Number 1) 0]))
        , ("from a group down is a group", focusAfter "j" (down [Coordinates (Number 0) 0]))
        , ("within a group is as before", focusAfter "j" (down [Coordinates (Number 0) 0, Coordinates (Number 0) 0]))
        , ("with no widget that deep, the deepest: e", focusAfter "j" (ragged [Coordinates (Number 0) 0, Coordinates (Number 1) 0, Coordinates (Number 1) 0]))
        , ("a subtree with deeper widgets is entered no deeper than the cursor was", focusAfter "k" (deeper [Coordinates (Number 1) 0, Coordinates (Number 0) 0]))
        , ("a sibling that is a grid is not entered", focusAfter "j" (ragged [Coordinates (Number 0) 0, Coordinates (Number 0) 0]))
        , ("nothing further stays", focusAfter "j" (down [Coordinates (Number 1) 0, Coordinates (Number 1) 0]))
        ]
    expected :: [(String, Focus)]
    expected =
        [ ("down from b is c", OnWidget [Coordinates (Number 1) 0, Coordinates (Number 0) 0])
        , ("up from c is b", OnWidget [Coordinates (Number 0) 0, Coordinates (Number 1) 0])
        , ("right from b is c", OnWidget [Coordinates (Number 0) 1, Coordinates (Number 0) 0])
        , ("left from c is a, the edge it comes from", OnWidget [Coordinates (Number 0) 0, Coordinates (Number 0) 0])
        , ("from a group down is a group", OnWidget [Coordinates (Number 1) 0])
        , ("within a group is as before", OnWidget [Coordinates (Number 0) 0, Coordinates (Number 1) 0])
        , ("with no widget that deep, the deepest: e", OnWidget [Coordinates (Number 1) 0])
        , ("a subtree with deeper widgets is entered no deeper than the cursor was", OnWidget [Coordinates (Number 0) 0, Coordinates (Number 1) 0])
        , ("a sibling that is a grid is not entered", OnWidget [Coordinates (Number 0) 0, Coordinates (Number 1) 0])
        , ("nothing further stays", OnWidget [Coordinates (Number 1) 0, Coordinates (Number 1) 0])
        ]

aGutterIsSelectedWithTheWholeCellAndNotWithAnOutput :: Property
aGutterIsSelectedWithTheWholeCellAndNotWithAnOutput = counterexample (unlines (map show observed)) (observed == expected)
  where
    entry marker text = Leaf (textWidget Wrapped False text){gutter = 2, marker}
    cell = Branch (Grid (positional [[entry (Just '\183') "command"], [entry (Just '\9500') "one two three four five six"], [entry (Just '\9492') "last"]]) False False)
    scene' = scene (stack False [cell, Leaf (textWidget Wrapped False "other")])
    glyphs w = [[(c, s.style.reversed) | s <- row, c <- Text.unpack s.text] | row <- take 3 (fst (drawWindow 40 8 w))]
    summary w = (any (any snd . take 2) (glyphs w), [all snd (drop 2 row) | row <- glyphs w])
    observed :: [(String, (Bool, [Bool]))]
    observed = [("an output", summary (scene' (OnWidget [Coordinates (Number 0) 0, Coordinates (Number 1) 0]))), ("a cell", summary (scene' (OnWidget [Coordinates (Number 0) 0]))), ("nothing", summary (scene' (InText [Coordinates (Number 0) 0, Coordinates (Number 0) 0])))]
    expected :: [(String, (Bool, [Bool]))]
    expected = [("an output", (False, [False, True, False])), ("a cell", (True, [True, True, True])), ("nothing", (False, [False, False, False]))]

aLongHistoryKeepsNoLayoutOfWhatIsNotShown :: Property
aLongHistoryKeepsNoLayoutOfWhatIsNotShown = ioProperty do
    let paragraph = Text.unwords (replicate 12 "some **markdown** words, a `code span` and a [link](https://example.org/page) in a sentence that wraps")
        widgets = [textWidget Markdown False (paragraph <> Text.pack (show k)) | k <- [1 .. 2000 :: Int]]
    _ <- evaluate (sum (map (Text.length . contents) widgets))
    before <- liveMegabytes
    _ <- evaluate (sum (map (naturalRows 200) widgets))
    retained <- liveMegabytes
    _ <- evaluate (length widgets)
    pure (retained - before < 40)

liveMegabytes :: IO Double
liveMegabytes = performMajorGC >> performMajorGC >> (\stats -> fromIntegral stats.gc.gcdetails_live_bytes / 1048576) <$> getRTSStats

-- | What a program wrote is a text once it has ended, whose layout and terminal are not kept.
aFinishedProgramKeepsLittleMoreThanItsText :: Property
aFinishedProgramKeepsLittleMoreThanItsText = ioProperty $ runningScript ["seq -f '%070.0f' 1 10000"] \command -> withShell (Just Modes.history) \shell0 -> do
    older <- shellStatement "3 + 4" shell0 >>= awaitingCells 1
    before <- liveMegabytes
    ran <- shellStatement command older >>= awaiting "the program's end" ((\rows -> not (null rows || any running rows)) . cellRows)
    -- the older statement is below all that the program wrote
    below <- shellKeys [pressedKey (KChar 'G') []] ran
    let showsTheLast = any ("010000" `Text.isInfixOf`) (shownText below)
    _ <- evaluate showsTheLast
    kept <- subtract before <$> liveMegabytes
    pure (counterexample (Text.unpack (Text.unlines (shownText below))) showsTheLast .&&. counterexample (show kept <> " MB") (kept < 15))

-- | A program that has the whole terminal leaves the page undrawn for as long as it runs, while the spinners turn.
anHourOfARunningStatementThatIsNotDrawnKeepsNothing :: Property
anHourOfARunningStatementThatIsNotDrawnKeepsNothing = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    ended <- shellStatement "3 + 4" shell0 >>= awaitingCells 1
    begun <- shellStatement "Control.Concurrent.threadDelay 600000000" ended
    -- the first events are what the shell knows of the statement, and those after them the turns
    events <- mapM (const (readChan begun.posted)) [1 .. 20 :: Int]
    started <- foldM (\model event -> shellStep (Terminal.Custom event) model) begun.model events
    _ <- evaluate (length (shownText begun{model = started}))
    before <- liveMegabytes
    let turned = foldM (\model _ -> shellStep (Terminal.Custom (last events)) model)
    later <- turned started [1 .. 36_000 :: Int]
    grown <- subtract before <$> liveMegabytes
    _ <- evaluate (length (shownText begun{model = later}))
    pure (counterexample (show grown <> " MB") (grown < 3))

named :: (Testable property) => String -> property -> TestTree
named = testProperty

namedWith :: (Testable property) => Int -> String -> property -> TestTree
namedWith runs name = localOption (QuickCheckTests runs) . named name

theCursorStopsOnAPicture :: Property
theCursorStopsOnAPicture = observed === expected
  where
    source = "before\n\n![a shot](shot.png)\n\nafter"
    start = selecting firstText (Selection 10 11) (scene (stack False [Leaf (textWidget Markdown False source)]) (InText firstText))
    starts keys = case leafAt [Coordinates (Number 0) 0] (typed keys start) of
        Just t -> t.state.selection.start
        _ -> -1
    observed = [starts "k", starts "kk", starts "kkk", starts "kkkk", starts "kkj", starts "kkjj"]
    expected = [9, 8, 7, 0, 9, 10]

picturesShowWhereTheyAreNotCovered :: Property
picturesShowWhereTheyAreNotCovered = observed === expected
  where
    picture = Picture 20 100 (PngFile "x")
    at clip above = Placement "p" (Rectangle 5 10 40 10) clip above picture
    screen = Rectangle 0 0 80 40
    parts placement = Graphics.visibleParts placement
    out placement = decodeUtf8 (LazyByteString.toStrict (toLazyByteString (Graphics.put Graphics.Kitty 1 placement)))
    observed =
        ( parts (at screen [])
        , parts (at screen{top = 14, height = 26} [])
        , parts (at (Rectangle screen.left screen.top screen.width 16) [])
        , parts (at screen [Rectangle 5 12 2 3])
        , parts (at screen [Rectangle 0 0 80 40])
        , Text.count "a=p" (out (at screen [Rectangle 5 12 1 3]))
        , ("y=40,w=20,h=60,c=4,r=6" `Text.isInfixOf`) (out (at screen{top = 14, height = 26} []))
        )
    expected =
        ( [Rectangle 5 10 4 10]
        , [Rectangle 5 14 4 6]
        , [Rectangle 5 10 4 6]
        , [Rectangle 5 10 4 2, Rectangle 7 12 2 3, Rectangle 5 15 4 5]
        , []
        , 3
        , True
        )

scrollingPushesTheCursorAlongInATallText :: Property
scrollingPushesTheCursorAlongInATallText = observed === expected
  where
    source = Text.intercalate "\n" [Text.pack ("line " <> show n) | n <- [1 .. 100 :: Int]]
    start = scene (stack True [Leaf (textWidget Wrapped False source)]) (InText [Coordinates (Number 0) 0])
    press keys = foldl (\w (k, m) -> reveal 60 20 (fst (handleKey 60 20 k m w))) start keys
    ctrl c = (KChar c, [MCtrl])
    scrollOf' w = fmap (\(top, _, _) -> top) (windowScroll 60 20 w)
    flatten' t = Text.intercalate "\n" (foldr (:) [] (shownLines t))
    row w = case leafAt [Coordinates (Number 0) 0] w of
        Just t -> Text.count "\n" (Text.take t.state.selection.start (flatten' t.widget))
        _ -> -1
    inView w = case (scrollOf' w, row w) of
        (Just top, r) -> r >= top && r < top + 20
        _ -> False
    observed = [(scrollOf' w, inView w) | w <- map press [replicate 5 (ctrl 'e'), replicate 30 (ctrl 'e'), replicate 30 (ctrl 'e') <> replicate 12 (ctrl 'y')]]
    expected = [(Just 5, True), (Just 30, True), (Just 18, True)]

scrollingGoesOnPastAWholeTallWidget :: Property
scrollingGoesOnPastAWholeTallWidget = observed === expected
  where
    tall = Text.intercalate "\n" [Text.pack ("line " <> show n) | n <- [1 .. 100 :: Int]]
    start = scene (stack True [Leaf (textWidget Wrapped False tall), Leaf (textWidget Wrapped False tall)]) (OnWidget [Coordinates (Number 0) 0])
    press keys = foldl (\w (k, m) -> reveal 60 20 (fst (handleKey 60 20 k m w))) start keys
    ctrl c = (KChar c, [MCtrl])
    scrollOf' w = fmap (\(top, _, _) -> top) (windowScroll 60 20 w)
    observed = [(scrollOf' w, focusPath w.focus) | w <- map press [replicate 10 (ctrl 'e'), replicate 90 (ctrl 'e'), replicate 120 (ctrl 'e'), replicate 120 (ctrl 'e') <> replicate 120 (ctrl 'y')]]
    expected = [(Just 10, [Coordinates (Number 0) 0]), (Just 90, [Coordinates (Number 0) 0]), (Just 120, [Coordinates (Number 1) 0]), (Just 0, [Coordinates (Number 0) 0])]

aSelectedPictureHasABarInTheGutter :: Property
aSelectedPictureHasABarInTheGutter = observed === expected
  where
    picture = textWidget Markdown False "before\n\n![a shot](shot.png)\n\nafter"
    pictured selection = withState firstText (\st -> st{selection = selection, visited = True})
    next = Leaf (textWidget Wrapped False "next")
    at selection = pictured selection (scene (stack False [Leaf picture, next]) (InText [Coordinates (Number 0) 0]))
    leaving = pictured (Selection 8 8) (scene (stack False [Leaf picture, next]) (InText [Coordinates (Number 1) 0]))
    glyphs w = [[(character, s.style) | s <- row, character <- Text.unpack s.text] | row <- fst (drawWindow 40 30 w)]
    differences w v = [(y, x) | (y, a, b) <- zip3 [0 :: Int ..] (glyphs w) (glyphs v), (x, c, d) <- zip3 [0 :: Int ..] a b, c /= d, y < 15]
    bars w = length [() | row <- glyphs w, ((character, _) : _) <- [row], character == '│']
    observed = (differences (at (Selection 8 8)) leaving, map bars [at (Selection 8 8), at (Selection 10 11), leaving])
    expected = ([(y, 0) | y <- [2 .. 13]], [12, 0, 0])

everyTextTakesTheSameVerbs :: Property
everyTextTakesTheSameVerbs = observed === expected
  where
    kinds = [("log" :: String, Markdown, False), ("message", Wrapped, True), ("entry", Wrapped, False)]
    windowOf flow writable = selecting firstText (Selection 10 11) (scene (stack True [Leaf (textWidget flow writable "hello world")]) (InText firstText))
    registerAndText keys w = case leafAt [Coordinates (Number 0) 0] (typed keys w) of
        Just t -> ((typed keys w).register.text, contents t.widget)
        _ -> ("", "")
    minibuffer :: [Key] -> Minibuffer.Minibuffer
    minibuffer keys = foldl (\mb k -> case Minibuffer.press 80 24 k [] mb of Minibuffer.Editing next -> next; _ -> mb) (foldl (\mb c -> case Minibuffer.press 80 24 (KChar c) [] mb of Minibuffer.Editing next -> next; _ -> mb) (Minibuffer.open []) ("hello world" :: String)) keys
    observed =
        [(name, registerAndText "c" (windowOf flow writable), registerAndText "x" (windowOf flow writable)) | (name, flow, writable) <- kinds]
            <> [("minibuffer", (Minibuffer.registerText (minibuffer [KEsc, KChar 'c']), Minibuffer.typed (minibuffer [KEsc, KChar 'c'])), (Minibuffer.registerText (minibuffer [KEsc, KChar 'x']), Minibuffer.typed (minibuffer [KEsc, KChar 'x'])))]
    expected =
        [ ("log", ("d", "hello world"), ("d", "hello world"))
        , ("message", ("d", "hello world"), ("d", "hello worl"))
        , ("entry", ("d", "hello world"), ("d", "hello world"))
        , ("minibuffer", ("d", "(hello world"), ("d", "(hello worl"))
        ]

historySurvivesARestart :: Property
historySurvivesARestart = ioProperty $ withSystemTempDirectory "history" \directory -> do
    old <- lookupEnv "HEKHAL_STATE_HOME"
    setEnv "HEKHAL_STATE_HOME" directory
    mapM_ (History.append "app") ["(one)", "(two)", "(one)", "line\nwith a break", "(three)"]
    History.append "other" "(elsewhere)"
    mapM_ (History.append "big") [Text.pack ("(" <> show n <> ")") | n <- [1 .. 2500 :: Int]]
    reloaded <- History.load "app"
    others <- History.load "other"
    nothing <- History.load "unused"
    big <- History.load "big"
    maybe (pure ()) (setEnv "HEKHAL_STATE_HOME") old
    pure ((reloaded, others, nothing, length big, take 2 big, drop 998 big) === (["(three)", "line\nwith a break", "(one)", "(two)"], ["(elsewhere)"], [], 1000, ["(2500)", "(2499)"], ["(1502)", "(1501)"]))

startEnvironment :: Maybe Environment.App -> Terminal.Capabilities -> (Environment.Delivery -> IO ()) -> IO Environment.Environment
startEnvironment app capabilities post = Environment.warm Nothing >>= \loading -> Environment.start app loading capabilities post

environmentRunsTheApp :: Property
environmentRunsTheApp = ioProperty $ withSystemTempDirectory "hekhal" \home -> do
    mapM_ (\name -> setEnv name home) ["XDG_CONFIG_HOME", "XDG_STATE_HOME"]
    posted <- newChan
    rebound <- newIORef (0 :: Int)
    let capabilities = Terminal.Capabilities{Terminal.releases = False, Terminal.synchronized = False, Terminal.graphics = Nothing, Terminal.colors = TrueColor}
        shown width height environment = Text.intercalate "|" [Text.concat [s.text | s <- row] | layer <- (Environment.view width height environment).layers, row <- layer.content]
        counter =
            Environment.App
                { Environment.start = \_ _ post -> post (5 :: Int) >> pure (0 :: Int)
                , Environment.update = \input count -> pure case input of
                    Terminal.Custom n -> Just (count + n)
                    Terminal.Key (KChar 'q') [] -> Nothing
                    _ -> Just count
                , Environment.view = \width _ count -> View{layers = [Layer (Rectangle 0 0 width 1) [[Span plainStyle (Text.pack (show width <> ":" <> show count))]]], areas = [], cursor = Nothing, cursorLook = thinCursor, images = []}
                , Environment.reloaded = \_ -> modifyIORef rebound (+ 1)
                }
        step input environment = Environment.update input environment >>= maybe (fail "ended") pure
    building <- startEnvironment (Just counter) capabilities (writeChan posted)
    resized <- step (Terminal.Resize 40 10) building
    progressed <- step (Terminal.Custom (Environment.Building "replumb build: link took 1s")) resized
    ignored <- step (Terminal.Key (KChar 'x') []) progressed
    loadedRC <- readChan posted
    opened <- step (Terminal.Custom loadedRC) ignored
    delivery <- readChan posted
    delivered <- step (Terminal.Custom delivery) opened
    _ <- step (Terminal.Custom (Environment.Loaded (Just "broken"))) delivered
    _ <- step (Terminal.Custom (Environment.Loaded Nothing)) delivered
    rebinds <- readIORef rebound
    ended <- Environment.update (Terminal.Key (KChar 'q') []) delivered
    empty <- startEnvironment Nothing capabilities (writeChan posted)
    emptyLoaded <- readChan posted
    waiting <- step (Terminal.Custom emptyLoaded) empty
    quit <- Environment.update (Terminal.Key (KChar 'q') []) waiting
    pure
        ( "link took" `Text.isInfixOf` shown 40 10 progressed
            && shown 40 10 opened == "40:0"
            && shown 40 10 delivered == "40:5"
            && isNothing ended
            && rebinds == 1
            && shown 40 10 waiting == ""
            && isNothing quit
        )

environmentReportsTheBuildAsNotices :: Property
environmentReportsTheBuildAsNotices = ioProperty $ withSystemTempDirectory "config" \directory -> withSystemTempDirectory "state" \state -> do
    oldConfig <- lookupEnv "XDG_CONFIG_HOME"
    oldState <- lookupEnv "XDG_STATE_HOME"
    setEnv "XDG_CONFIG_HOME" directory
    setEnv "XDG_STATE_HOME" state
    Directory.createDirectory (directory </> "hekhal")
    writeFile (directory </> "hekhal" </> "rc.hs") "module RC where\n"
    posted <- newChan
    let capabilities = Terminal.Capabilities{Terminal.releases = False, Terminal.synchronized = False, Terminal.graphics = Nothing, Terminal.colors = TrueColor}
        untilLoaded seen =
            readChan posted >>= \case
                Environment.Building line -> untilLoaded (seen <> [line])
                Environment.Loaded result -> pure (seen, result)
                Environment.Delivery _ -> untilLoaded seen
    _ <- startEnvironment Nothing capabilities (writeChan posted)
    (lines', result) <- untilLoaded []
    maybe (pure ()) (setEnv "XDG_CONFIG_HOME") oldConfig
    maybe (pure ()) (setEnv "XDG_STATE_HOME") oldState
    pure (result === Nothing .&&. any ("replumb build: link took" `Text.isPrefixOf`) lines')

aWindowStartedAfterTheBuildShowsNoBuildNotice :: Property
aWindowStartedAfterTheBuildShowsNoBuildNotice = ioProperty $ withSystemTempDirectory "config" \directory -> withSystemTempDirectory "state" \state -> do
    oldConfig <- lookupEnv "XDG_CONFIG_HOME"
    oldState <- lookupEnv "XDG_STATE_HOME"
    setEnv "XDG_CONFIG_HOME" directory
    setEnv "XDG_STATE_HOME" state
    Directory.createDirectory (directory </> "hekhal")
    writeFile (directory </> "hekhal" </> "rc.hs") "module RC where\n"
    earlier <- newChan
    later <- newChan
    let capabilities = Terminal.Capabilities{Terminal.releases = False, Terminal.synchronized = False, Terminal.graphics = Nothing, Terminal.colors = TrueColor}
        shown environment = Text.concat [s.text | layer <- (Environment.view 80 10 environment).layers, row <- layer.content, s <- row]
        untilLoaded posted =
            readChan posted >>= \case
                Environment.Loaded _ -> pure ()
                _ -> untilLoaded posted
    warm <- Environment.warm Nothing
    _ <- Environment.start Nothing warm capabilities (writeChan earlier)
    untilLoaded earlier
    second <- Environment.start Nothing warm capabilities (writeChan later)
    delivered <- readChan later
    maybe (pure ()) (setEnv "XDG_CONFIG_HOME") oldConfig
    maybe (pure ()) (setEnv "XDG_STATE_HOME") oldState
    pure (shown second === "" .&&. (case delivered of Environment.Loaded _ -> True; _ -> False) === True)

data WatchedRC = WatchedRC
    { rcFile :: FilePath
    , rcStarted :: Environment.Environment
    , rcPosted :: Chan Environment.Delivery
    , rcDeliver :: Environment.Environment -> Environment.Delivery -> IO Environment.Environment
    , rcUntilLoaded :: Environment.Environment -> IO Environment.Environment
    , rcShown :: Environment.Environment -> Text
    }

withWatchedRC :: (WatchedRC -> IO a) -> IO a
withWatchedRC body = withSystemTempDirectory "config" \directory -> withSystemTempDirectory "state" \state -> do
    oldConfig <- lookupEnv "XDG_CONFIG_HOME"
    oldState <- lookupEnv "XDG_STATE_HOME"
    setEnv "XDG_CONFIG_HOME" directory
    setEnv "XDG_STATE_HOME" state
    let rcFile = directory </> "hekhal" </> "rc.hs"
    Directory.createDirectory (directory </> "hekhal")
    writeFile rcFile "module RC where\n"
    rcPosted <- newChan
    let capabilities = Terminal.Capabilities{Terminal.releases = False, Terminal.synchronized = False, Terminal.graphics = Nothing, Terminal.colors = TrueColor}
        rcShown environment = Text.concat [s.text | layer <- (Environment.view 80 10 environment).layers, row <- layer.content, s <- row]
        rcDeliver environment delivery = Environment.update (Terminal.Custom delivery) environment >>= maybe (fail "ended") pure
        rcUntilLoaded environment =
            readChan rcPosted >>= \delivery ->
                rcDeliver environment delivery >>= \environment' -> case delivery of
                    Environment.Loaded _ -> settled environment'
                    _ -> rcUntilLoaded environment'
        settled environment = timeout 3_000_000 (readChan rcPosted) >>= maybe (pure environment) (rcDeliver environment >=> settled)
    rcStarted <- startEnvironment Nothing capabilities (writeChan rcPosted) >>= rcUntilLoaded
    result <- body WatchedRC{..}
    maybe (pure ()) (setEnv "XDG_CONFIG_HOME") oldConfig
    maybe (pure ()) (setEnv "XDG_STATE_HOME") oldState
    pure result

environmentReloadsTheRCModuleWhenItsFileChanges :: Property
environmentReloadsTheRCModuleWhenItsFileChanges = ioProperty $ withWatchedRC \WatchedRC{..} -> do
    writeFile rcFile "module RC where\nimport Data.Maybe (fromMaybe)\n"
    reloaded <- rcUntilLoaded rcStarted
    writeFile rcFile "module RC where\nbroken = \n"
    failed <- rcUntilLoaded reloaded
    writeFile rcFile "module RC where\nfine = 1 :: Int\n"
    fixed <- rcUntilLoaded failed
    pure (counterexample (show (map rcShown [rcStarted, reloaded, failed, fixed])) (map rcShown [rcStarted, reloaded, fixed] == ["", "rc.hs reloaded", "rc.hs reloaded"] && "parse error" `Text.isInfixOf` rcShown failed))

environmentReadsTheRCModuleOnceItsWriterHasClosedIt :: Property
environmentReadsTheRCModuleOnceItsWriterHasClosedIt = ioProperty $ withWatchedRC \WatchedRC{..} -> do
    whileWriting <- withFile rcFile WriteMode \handle -> do
        hPutStr handle "module RC where\nimport Data.Maybe (fromMaybe)\n" >> hFlush handle
        timeout 1_000_000 (readChan rcPosted) >>= maybe (pure rcStarted) (rcDeliver rcStarted)
    reloaded <- timeout 20_000_000 (rcUntilLoaded whileWriting)
    pure (counterexample (show (map rcShown (rcStarted : whileWriting : maybe [] pure reloaded))) (fmap rcShown reloaded == Just "rc.hs reloaded"))

environmentShowsWhyTheRCModuleCouldNotBeBuilt :: Property
environmentShowsWhyTheRCModuleCouldNotBeBuilt = ioProperty $ withSystemTempDirectory "config" \directory -> do
    old <- lookupEnv "XDG_CONFIG_HOME"
    setEnv "XDG_CONFIG_HOME" directory
    Directory.createDirectory (directory </> "hekhal")
    writeFile (directory </> "hekhal" </> "rc.hs") "module RC where\n"
    Directory.setPermissions (directory </> "hekhal" </> "rc.hs") Directory.emptyPermissions
    posted <- newChan
    let capabilities = Terminal.Capabilities{Terminal.releases = False, Terminal.synchronized = False, Terminal.graphics = Nothing, Terminal.colors = TrueColor}
        shown environment = Text.concat [s.text | layer <- (Environment.view 80 10 environment).layers, row <- layer.content, s <- row]
    building <- startEnvironment Nothing capabilities (writeChan posted)
    delivery <- readChan posted
    failed <- Environment.update (Terminal.Custom delivery) building >>= maybe (fail "ended") pure
    maybe (pure ()) (setEnv "XDG_CONFIG_HOME") old
    pure ("rc.hs" `Text.isInfixOf` shown failed && not ("building" `Text.isInfixOf` shown failed))

fakeTerminal :: FilePath -> [(String, String)] -> IO (Link, Incoming -> IO (), ByteString -> IO Bool, IO ByteString)
fakeTerminal directory environment = do
    incoming <- newChan
    written <- newTVarIO ByteString.empty
    let send output = do
            let bytes = LazyByteString.toStrict (toLazyByteString output)
            atomically (modifyTVar' written (<> bytes))
            if "\ESC[c" `ByteString.isInfixOf` bytes then writeChan incoming (Bytes "\ESC[?62;c") else pure ()
        awaitShown needle = isJust <$> timeout 90_000_000 (atomically (readTVar written >>= STM.check . ByteString.isInfixOf needle))
    passing <- newMVar False
    pure (Link{size = (200, 6), trueColor = True, directory, environment, passing, closing = STM.retry, receive = readChan incoming, send, handOver = \_ -> pure ExitSuccess}, writeChan incoming, awaitShown, atomically (readTVar written))

aProgramTakesTheClientsTerminalThroughTheServer :: Property
aProgramTakesTheClientsTerminalThroughTheServer = ioProperty $ withSystemTempDirectory "hekhal" \directory -> do
    let path = directory </> "server.sock"
    listening <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
    Socket.bind listening (Socket.SockAddrUnix path)
    Socket.listen listening 8
    exitCodes <- newEmptyMVar
    repl <- REPL.newREPL REPL.ioConfiguration
    let session link = do
            own <- REPL.newSession repl link.directory (Map.fromList link.environment)
            REPL.inSession own (Scope.keep link)
            Terminal.runOn
                link
                (\width _ () -> View{layers = [Layer (Rectangle 0 0 width 1) [[Span plainStyle "the app"]]], areas = [], cursor = Nothing, cursorLook = thinCursor, images = []})
                ( \input () -> case input of
                    Terminal.Key (KChar 'r') [] -> Just () <$ forkIO (REPL.inSession own (Foreground.run "nvim" ["notes.md"]) >>= putMVar exitCodes)
                    _ -> pure (Just ())
                )
                (\_ _ -> pure ())
    _ <- forkIO (Server.serve STM.retry listening session)
    (link0, type', awaitShown, _) <- fakeTerminal "/a" [("PATH", "/bin")]
    drawings <- newTVarIO (0 :: Int)
    taken <- newEmptyMVar
    let link =
            link0
                { send = \output -> link0.send output >> when ("the app" `ByteString.isInfixOf` LazyByteString.toStrict (toLazyByteString output)) (atomically (modifyTVar' drawings (+ 1)))
                , handOver = \command -> putMVar taken command >> pure (ExitFailure 3)
                }
    socket <- connectedToServer path
    _ <- forkIO (void (Client.attach socket link))
    shownFirst <- awaitShown "the app"
    before <- atomically (readTVar drawings)
    type' (Bytes "r")
    command <- timeout 20_000_000 (takeMVar taken)
    code <- timeout 20_000_000 (takeMVar exitCodes)
    drawnAgain <- timeout 20_000_000 (atomically (readTVar drawings >>= STM.check . (> before)))
    pure $
        counterexample
            (show (shownFirst, fmap (\c -> (c.program, c.arguments, c.directory)) command, code, drawnAgain))
            (shownFirst && fmap (\c -> (c.program, c.arguments, c.directory == "/a", ("PATH" `elem`) (map fst c.environment))) command == Just ("nvim", ["notes.md"], True, True) && code == Just (ExitFailure 3) && isJust drawnAgain)

aSupersededServerReturnsOnceItsLastWindowCloses :: Property
aSupersededServerReturnsOnceItsLastWindowCloses = ioProperty $ withSystemTempDirectory "hekhal" \directory -> do
    let path = directory </> "server.sock"
        newest = directory </> "hekhal-server.newest"
        -- what another process's claim leaves
        supersede = writeFile (newest <> ".other") "0" >> Directory.renameFile (newest <> ".other") newest
    listening <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
    Socket.bind listening (Socket.SockAddrUnix path)
    Socket.listen listening 8
    retired <- Server.claim newest
    returned <- newEmptyMVar
    let session link = Terminal.runOn link (\_ _ () -> View{layers = [Layer (Rectangle 0 0 9 1) [[Span plainStyle "the app"]]], areas = [], cursor = Nothing, cursorLook = thinCursor, images = []}) (\_ () -> pure (Just ())) (\_ _ -> pure ())
    _ <- forkIO (Server.serve retired listening session >>= putMVar returned)
    (link, type', awaitShown, _) <- fakeTerminal "/" []
    socket <- connectedToServer path
    ended <- newEmptyMVar
    _ <- forkIO (Client.attach socket link >>= putMVar ended)
    shown <- awaitShown "the app"
    supersede
    atomically retired
    whileOpen <- timeout 1_000_000 (readMVar returned)
    type' Hangup
    client <- timeout 20_000_000 (takeMVar ended)
    afterwards <- timeout 20_000_000 (takeMVar returned)
    idle <- Server.claim newest
    supersede
    second <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
    Socket.bind second (Socket.SockAddrUnix (path <> ".idle"))
    Socket.listen second 1
    atOnce <- timeout 20_000_000 (Server.serve idle second session)
    pure (shown === True .&&. whileOpen === Nothing .&&. client === Just Nothing .&&. afterwards === Just () .&&. atOnce === Just ())

aServerIsNotRetiredByTheOneItSupersedes :: Property
aServerIsNotRetiredByTheOneItSupersedes = ioProperty $ withSystemTempDirectory "hekhal" \directory -> do
    capabilities <- getNumCapabilities
    setNumCapabilities 4
    retirements <- forM [1 .. 30 :: Int] \number -> do
        let newest = directory </> show number </> "hekhal-server.newest"
        Directory.createDirectory (takeDirectory newest)
        writeFile newest "0"
        -- the clients' locks and sockets are in the same directory
        others <- forkIO (forever (writeFile (takeDirectory newest </> "other.lock") ""))
        Server.claim newest `finally` killThread others
    setNumCapabilities capabilities
    threadDelay 1_000_000
    retired <- forM retirements \retirement -> atomically ((True <$ retirement) `STM.orElse` pure False)
    pure (length (filter id retired) === 0)

aServerGivesEachClientASessionOfItsOwn :: Property
aServerGivesEachClientASessionOfItsOwn = ioProperty $ withSystemTempDirectory "hekhal" \directory -> do
    let path = directory </> "server.sock"
    listening <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
    Socket.bind listening (Socket.SockAddrUnix path)
    Socket.listen listening 8
    stopped <- newChan
    let session link =
            Terminal.runOn
                link
                (\width _ count -> View{layers = [Layer (Rectangle 0 0 width (count + 1)) [[Span plainStyle (Text.pack (link.directory <> ":" <> show shown))] | shown <- [0 .. count]]], areas = [], cursor = Nothing, cursorLook = thinCursor, images = []})
                ( \input (count :: Int) -> pure case input of
                    Terminal.Key (KChar 'x') [] -> Just (count + 1)
                    Terminal.Key (KChar 'q') [] -> Nothing
                    _ -> Just count
                )
                (\_ _ -> pure 0)
                `finally` writeChan stopped link.directory
        stoppedWith = timeout 20_000_000 (readChan stopped)
        client name = do
            (link, type', awaitShown, shown) <- fakeTerminal name []
            socket <- connectedToServer path
            result <- newEmptyMVar
            _ <- forkIO (Client.attach socket link >>= putMVar result)
            pure (type', awaitShown, shown, takeMVar result)
    _ <- forkIO (Server.serve STM.retry listening session)
    (typeA, awaitA, _, resultA) <- client "/a"
    (_, awaitB, shownB, _) <- client "/b"
    showsA <- awaitA "/a:0"
    showsB <- awaitB "/b:0"
    typeA (Bytes "x") >> typeA (Bytes "x")
    countsA <- awaitA "/a:2"
    typeA (Bytes "q")
    endedA <- resultA
    stoppedA <- stoppedWith
    boundToB <- shownB
    (typeC, awaitC, _, resultC) <- client "/c"
    servedAfterwards <- awaitC "/c:0"
    typeC Hangup
    endedC <- resultC
    stoppedC <- stoppedWith
    gone <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
    Socket.connect gone (Socket.SockAddrUnix path)
    Wire.send gone (Wire.Greet Wire.Greeting{Wire.directory = "/d", Wire.environment = [], Wire.trueColor = True, Wire.size = (40, 5)})
    Socket.close gone
    stoppedD <- stoppedWith
    pure $
        counterexample
            (show (showsA, showsB, countsA, endedA, stoppedA, endedC, stoppedC, stoppedD))
            ( showsA
                && showsB
                && countsA
                && isNothing endedA
                && stoppedA == Just "/a"
                && not ("/a" `ByteString.isInfixOf` boundToB)
                && servedAfterwards
                && isNothing endedC
                && stoppedC == Just "/c"
                && stoppedD == Just "/d"
            )

clientsKnowWhenTheServerGoes :: Property
clientsKnowWhenTheServerGoes = ioProperty $ withSystemTempDirectory "hekhal" \directory -> do
    let address = Socket.SockAddrUnix (directory </> "server.sock")
        connectedTo = do
            socket <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
            socket <$ Socket.connect socket address
    listening <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
    Socket.bind listening address
    Socket.listen listening 8
    closed <- newEmptyMVar
    _ <- forkIO do
        (first, _) <- Socket.accept listening
        Socket.close first
        putMVar closed ()
        (second, _) <- Socket.accept listening
        _ <- Wire.receive second :: IO (Maybe Wire.ToServer)
        Wire.send second (Wire.Output "partial output")
        Socket.close second
    (link, _, awaitShown, _) <- fakeTerminal "/" []
    stoppedAtOnce <- connectedTo >>= \socket -> takeMVar closed >> Client.attach socket link
    stoppedLater <- connectedTo >>= \socket -> Client.attach socket link
    sawOutput <- awaitShown "partial output"
    pure (stoppedAtOnce === Just Message.serverStopped .&&. stoppedLater === Just Message.serverStopped .&&. sawOutput === True)

eachBuildsServerHasASocketOfItsOwn :: Property
eachBuildsServerHasASocketOfItsOwn = ioProperty $ withSystemTempDirectory "hekhal" \runtime -> do
    old <- lookupEnv "XDG_RUNTIME_DIR"
    setEnv "XDG_RUNTIME_DIR" runtime
    sockets <- mapM (Client.socketPath . (</> "bin/hekhal-server")) ["/nix/store/aaaa-hekhal", "/nix/store/bbbb-hekhal", "/nix/store/aaaa-hekhal"]
    maybe (unsetEnv "XDG_RUNTIME_DIR") (setEnv "XDG_RUNTIME_DIR") old
    pure case sockets of
        [one, other, first] -> one =/= other .&&. one === first
        _ -> property False

aServerThatJustStartedLoadsTheRCModuleOfItsOwnEnvironment :: Property
aServerThatJustStartedLoadsTheRCModuleOfItsOwnEnvironment = ioProperty $ withSystemTempDirectory "hekhal" \home -> do
    let runtime = home </> "run"
        serverConfiguration = home </> "server-config"
        clientConfiguration = home </> "client-config"
    mapM_ (Directory.createDirectoryIfMissing True) [runtime, serverConfiguration </> "hekhal", clientConfiguration]
    Files.setFileMode runtime 0o700
    writeFile (serverConfiguration </> "hekhal" </> "rc.hs") "module RC where\nimport Hekhal.Monad\nmain :: HekhalM ()\nmain = pure ()\n"
    old <- mapM lookupEnv ["XDG_RUNTIME_DIR", "XDG_STATE_HOME", "XDG_CONFIG_HOME", "HEKHAL_GENERATION"]
    setEnv "XDG_RUNTIME_DIR" runtime
    setEnv "XDG_STATE_HOME" (home </> "state")
    setEnv "XDG_CONFIG_HOME" serverConfiguration
    unsetEnv "HEKHAL_GENERATION"
    Just path <- getExecutablePath >>= Client.socketPath
    own <- getEnvironment
    let client = [variable | variable@(name, _) <- own, name `notElem` ["GHC_PACKAGE_PATH", "NIX_GHC_LIBDIR", "HEKHAL_GENERATION", "XDG_CONFIG_HOME"]] <> [("XDG_CONFIG_HOME", clientConfiguration)]
    (link, type', awaitShown, _) <- fakeTerminal home client
    socket <- connectedToServer path
    result <- newEmptyMVar
    _ <- forkIO (Client.attach socket link >>= putMVar result)
    loaded <- awaitShown "rc:Right True;"
    type' (Bytes "q")
    ended <- timeout 20_000_000 (takeMVar result)
    stopServers runtime
    zipWithM_ (\name value -> maybe (unsetEnv name) (setEnv name) value) ["XDG_RUNTIME_DIR", "XDG_STATE_HOME", "XDG_CONFIG_HOME", "HEKHAL_GENERATION"] old
    pure (loaded === True .&&. ended === Just Nothing)

aFrameThatIsTooLargeOrNotAMessageIsAnIOError :: Property
aFrameThatIsTooLargeOrNotAMessageIsAnIOError = ioProperty do
    let outcome bytes = do
            (speaker, listener) <- Socket.socketPair Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
            SocketBytes.sendAll speaker bytes
            try @IOException (Wire.receive listener :: IO (Maybe Wire.ToClient)) <* Socket.close speaker <* Socket.close listener
        framed body = LazyByteString.toStrict (Binary.encode (fromIntegral (ByteString.length body) :: Word32)) <> body
    tooLarge <- outcome (LazyByteString.toStrict (Binary.encode (maxBound :: Word32)))
    garbage <- outcome (framed (ByteString.replicate 9 0xff))
    valid <- outcome (framed (LazyByteString.toStrict (Binary.encode (Wire.Finished (Just "done")))))
    pure (counterexample (show (either show (const "message") tooLarge, either show (const "message") garbage)) (isLeft tooLarge && isLeft garbage && either (const False) isJust valid))

aServerKeepsRelayingAfterAnUnexpectedHandedBack :: Property
aServerKeepsRelayingAfterAnUnexpectedHandedBack = ioProperty $ withSystemTempDirectory "hekhal" \directory -> do
    let path = directory </> "server.sock"
    listening <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
    Socket.bind listening (Socket.SockAddrUnix path)
    Socket.listen listening 8
    stopped <- newEmptyMVar
    sessionThread <- newEmptyMVar
    let session link =
            ( myThreadId
                >>= putMVar sessionThread
                >> Terminal.runOn
                    link
                    (\width _ () -> View{layers = [Layer (Rectangle 0 0 width 1) [[Span plainStyle "the app"]]], areas = [], cursor = Nothing, cursorLook = thinCursor, images = []})
                    (\input () -> pure case input of Terminal.Key (KChar 'q') [] -> Nothing; _ -> Just ())
                    (\_ _ -> pure ())
            )
                `finally` putMVar stopped ()
    _ <- forkIO (Server.serve STM.retry listening session)
    client <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
    Socket.connect client (Socket.SockAddrUnix path)
    Wire.send client (Wire.Greet Wire.Greeting{Wire.directory = "/", Wire.environment = [], Wire.trueColor = True, Wire.size = (40, 5)})
    let untilShown =
            Wire.receive client >>= \case
                Just (Wire.Output bytes) | "the app" `ByteString.isInfixOf` bytes -> pure True
                Just _ -> untilShown
                Nothing -> pure False
    shown <- timeout 20_000_000 untilShown
    Wire.send client (Wire.HandedBack (Right 0))
    Wire.send client (Wire.HandedBack (Right 0))
    Wire.send client (Wire.Terminal (Bytes "q"))
    ended <- timeout 20_000_000 (takeMVar stopped)
    Socket.close client
    _ <- readMVar sessionThread >>= threadCapability
    pure (shown === Just True .&&. ended === Just ())

aClientGivesUpOnAServerThatSaysNothing :: Property
aClientGivesUpOnAServerThatSaysNothing = ioProperty $ withSystemTempDirectory "hekhal" \directory -> do
    let address = Socket.SockAddrUnix (directory </> "server.sock")
    listening <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
    Socket.bind listening address
    Socket.listen listening 8
    _ <- forkIO (Socket.accept listening >>= \(connection, _) -> void (Wire.receive connection :: IO (Maybe Wire.ToServer)) >> threadDelay 600_000_000 >> Socket.close connection)
    (link, _, _, _) <- fakeTerminal "/" []
    socket <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
    Socket.connect socket address
    outcome <- timeout ((Client.answerWithin + 20) * 1_000_000) (Client.attach socket link)
    pure (outcome === Just (Just (Message.serverSilent Client.answerWithin)))

connectedToServer :: FilePath -> IO Socket.Socket
connectedToServer path = getExecutablePath >>= Client.connect path

directoryApp :: Environment.App
directoryApp =
    Environment.App
        { Environment.start = \_ repl post -> post (0 :: Int) >> (,,,,) repl <$> (Text.pack . show <$> getProcessID) <*> (Text.pack . show <$> traverse (\name -> lookup name <$> REPL.inSession repl environmentOfWindow) ["HEKHAL_MARK", "HEKHAL_ONLY_TWO"]) <*> ((: []) <$> windowDirectory repl) <*> (Text.pack . show . fmap isJust <$> Config.rcMain repl)
        , Environment.update = \input (repl, pid, variables, seen, rc) -> case input of
            Terminal.Key (KChar 'c') [] -> REPL.inSession repl (ReplumbFiles.cd (ReplumbFiles.literal "..")) >> (\directory -> Just (repl, pid, variables, seen <> [directory], rc)) <$> windowDirectory repl
            Terminal.Key (KChar 'r') [] -> (\directory -> Just (repl, pid, variables, seen <> [directory], rc)) <$> windowDirectory repl
            Terminal.Key (KChar 'q') [] -> pure Nothing
            Terminal.Key (KChar key) [] | Just code <- lookup key windowKeys -> (\result -> Just (repl, pid, variables, seen <> [result], rc)) <$> ranIn repl code
            _ -> pure (Just (repl, pid, variables, seen, rc))
        , Environment.view = \width _ (_, pid, variables, seen, rc) ->
            View{layers = [Layer (Rectangle 0 0 width (3 + length (lastThree seen))) ([Span plainStyle ("pid:" <> pid <> ";")] : [Span plainStyle ("variables:" <> variables <> ";")] : [Span plainStyle ("rc:" <> rc <> ";")] : [[Span plainStyle (Text.pack ("seen:" <> show index <> ":" <> directory <> ";"))] | (index, directory) <- lastThree (zip [0 :: Int ..] seen)])], areas = [], cursor = Nothing, cursorLook = thinCursor, images = []}
        , Environment.reloaded = \_ -> pure ()
        }

windowKeys :: [(Char, Text)]
windowKeys = [('a', "double n = n * 2 :: Int"), ('b', "x <- pure (5 :: Int)"), ('x', "double 21"), ('y', "x"), ('e', "error \"boom\" :: IO ()"), ('f', "System.Exit.exitWith (System.Exit.ExitFailure 2) :: IO ()"), ('p', "(.stdout) <$> Replumb.Command.capture (Replumb.Command.command \"printf\" [\"ran\"])"), ('g', "(.stdout) <$> Replumb.Command.capture (Replumb.Command.command \"printenv\" [\"-0\", \"XDG_CONFIG_HOME\"])")]

ranIn :: REPL.REPL IO -> Text -> IO FilePath
ranIn repl code = either (const "failed") (maybe "none" (Text.unpack . Display.plain) . (.shown)) <$> REPL.execStatement repl (\_ -> REPL.Runner id) mempty STM.retry (Code.plain code)

lastThree :: [a] -> [a]
lastThree items = drop (length items - 3) items

windowDirectory :: REPL.REPL IO -> IO FilePath
windowDirectory repl = (\(Complete.Path directory) -> directory) <$> REPL.inSession repl ReplumbFiles.pwd

windowsAreSessionsOfOneProcessWithTheirOwnDirectories :: Property
windowsAreSessionsOfOneProcessWithTheirOwnDirectories = ioProperty $ withSystemTempDirectory "hekhal" \home -> do
    let runtime = home </> "run"
        one = home </> "one"
        two = home </> "two"
    mapM_ Directory.createDirectory [runtime, one, two]
    Files.setFileMode runtime 0o700
    old <- mapM lookupEnv ["XDG_RUNTIME_DIR", "XDG_STATE_HOME", "XDG_CONFIG_HOME"]
    setEnv "XDG_RUNTIME_DIR" runtime
    setEnv "XDG_STATE_HOME" (home </> "state")
    setEnv "XDG_CONFIG_HOME" (home </> "config")
    Just path <- getExecutablePath >>= Client.socketPath
    own <- getEnvironment
    windows <- forM [(one, [("HEKHAL_MARK", "one")]), (two, [("HEKHAL_MARK", "two"), ("HEKHAL_ONLY_TWO", "yes")])] \(directory, extra) -> do
        (link, type', awaitShown, shown) <- fakeTerminal directory (extra <> own)
        socket <- connectedToServer path
        result <- newEmptyMVar
        _ <- forkIO (Client.attach socket link >>= putMVar result)
        pure (directory, type', awaitShown, shown, takeMVar result)
    outcome <- case windows of
        [(_, typeOne, awaitOne, shownOne, resultOne), (_, typeTwo, awaitTwo, shownTwo, resultTwo)] -> do
            startsInTheirOwn <- (&&) <$> awaitOne ("seen:0:" <> encodeUtf8 (Text.pack one) <> ";") <*> awaitTwo ("seen:0:" <> encodeUtf8 (Text.pack two) <> ";")
            ownVariables <- (&&) <$> awaitOne "variables:[Just \"one\",Nothing];" <*> awaitTwo "variables:[Just \"two\",Just \"yes\"];"
            typeOne (Bytes "c")
            moved <- awaitOne ("seen:1:" <> encodeUtf8 (Text.pack home) <> ";")
            typeTwo (Bytes "r")
            stayed <- awaitTwo ("seen:1:" <> encodeUtf8 (Text.pack two) <> ";")
            typeOne (Bytes "a") >> typeOne (Bytes "b") >> typeOne (Bytes "x")
            defined <- awaitOne "4:42;"
            typeTwo (Bytes "x")
            definitionShared <- awaitTwo "seen:2:42;"
            typeTwo (Bytes "y")
            bindingShared <- awaitTwo "3:5;"
            typeOne (Bytes "y")
            bindingKept <- awaitOne "5:5;"
            -- only what changed in a row is drawn, so each result is awaited and differs from the one before it
            typeOne (Bytes "e")
            threw <- awaitOne "6:failed;"
            typeOne (Bytes "y")
            afterThrowing <- awaitOne "7:5;"
            typeOne (Bytes "f")
            exited <- awaitOne "8:failed;"
            typeTwo (Bytes "x")
            unharmed <- awaitTwo "4:42;"
            typeOne (Bytes "x")
            crashedOneWorks <- awaitOne "9:42;"
            outputOne <- shownOne
            outputTwo <- shownTwo
            let pidOf output = ByteString.takeWhile (/= 59) (snd (ByteString.breakSubstring "pid:" output))
                homeSeenByTwo = ("seen:1:" <> encodeUtf8 (Text.pack home) <> ";") `ByteString.isInfixOf` outputTwo
            typeOne (Bytes "q") >> typeTwo (Bytes "q")
            endedOne <- resultOne
            endedTwo <- resultTwo
            ownPid <- getProcessID
            pure (map fst (filter (not . snd) [("startsInTheirOwn", startsInTheirOwn), ("ownVariables", ownVariables), ("moved", moved), ("stayed", stayed), ("defined", defined), ("definitionShared", definitionShared), ("bindingShared", bindingShared), ("bindingKept", bindingKept), ("threw", threw), ("afterThrowing", afterThrowing), ("exited", exited), ("unharmed", unharmed), ("crashedOneWorks", crashedOneWorks), ("homeNotSeenByTwo", not homeSeenByTwo), ("onePid", pidOf outputOne == pidOf outputTwo), ("notOurPid", pidOf outputOne /= encodeUtf8 (Text.pack ("pid:" <> show ownPid))), ("endedOne", isNothing endedOne), ("endedTwo", isNothing endedTwo)]))
        _ -> pure ["windows"]
    stopServers runtime
    zipWithM_ (\name value -> maybe (pure ()) (setEnv name) value) ["XDG_RUNTIME_DIR", "XDG_STATE_HOME", "XDG_CONFIG_HOME"] old
    pure (counterexample ("failed: " <> show (outcome :: [String])) (null outcome))

aWindowRunsProgramsOnItsClientsPathWhateverTheServersIs :: Property
aWindowRunsProgramsOnItsClientsPathWhateverTheServersIs = ioProperty $ withSystemTempDirectory "hekhal" \home -> do
    let runtime = home </> "run"
        nowhere = home </> "nowhere"
    mapM_ Directory.createDirectory [runtime, nowhere]
    Files.setFileMode runtime 0o700
    old <- mapM lookupEnv ["XDG_RUNTIME_DIR", "XDG_STATE_HOME", "XDG_CONFIG_HOME", "PATH"]
    setEnv "XDG_RUNTIME_DIR" runtime
    setEnv "XDG_STATE_HOME" (home </> "state")
    setEnv "XDG_CONFIG_HOME" (home </> "config")
    Just path <- getExecutablePath >>= Client.socketPath
    own <- getEnvironment
    (link, type', awaitShown, shown) <- fakeTerminal home own
    setEnv "PATH" nowhere
    socket <- connectedToServer path
    mapM_ (setEnv "PATH") (old !! 3)
    result <- newEmptyMVar
    _ <- forkIO (Client.attach socket link >>= putMVar result)
    _ <- awaitShown "seen:0:"
    type' (Bytes "p")
    ran <- awaitShown "seen:1:ran;"
    type' (Bytes "q")
    output <- shown
    _ <- timeout 20_000_000 (takeMVar result)
    stopServers runtime
    zipWithM_ (\name value -> maybe (pure ()) (setEnv name) value) ["XDG_RUNTIME_DIR", "XDG_STATE_HOME", "XDG_CONFIG_HOME"] old
    pure (counterexample ("the window's program did not run: " <> show output) ran)

aServerLoadsTheRCModuleOfItsFlagAndAWindowsProgramsKeepTheirOwnConfigurationHome :: Property
aServerLoadsTheRCModuleOfItsFlagAndAWindowsProgramsKeepTheirOwnConfigurationHome = ioProperty $ withSystemTempDirectory "hekhal" \home -> do
    let runtime = home </> "run"
        rc = home </> "flag" </> "rc.hs"
        server = home </> "program" </> "bin" </> "server"
        theirs = home </> "theirs"
    mapM_ (Directory.createDirectoryIfMissing True) [runtime, takeDirectory rc, takeDirectory server]
    Files.setFileMode runtime 0o700
    writeFile rc "module RC where\nimport Hekhal.Monad (HekhalM)\nmain :: HekhalM ()\nmain = pure ()\n"
    executable <- getExecutablePath
    writeFile server ("#!/bin/sh\nexec '" <> executable <> "' \"$@\" --rc '" <> rc <> "'\n")
    Files.setFileMode server 0o700
    old <- mapM lookupEnv ["XDG_RUNTIME_DIR", "XDG_STATE_HOME", "XDG_CONFIG_HOME"]
    setEnv "XDG_RUNTIME_DIR" runtime
    setEnv "XDG_STATE_HOME" (home </> "state")
    setEnv "XDG_CONFIG_HOME" (home </> "config")
    Just path <- Client.socketPath server
    own <- getEnvironment
    (link, type', awaitShown, shown) <- fakeTerminal home (("XDG_CONFIG_HOME", theirs) : filter ((/= "XDG_CONFIG_HOME") . fst) own)
    socket <- Client.connect path server
    result <- newEmptyMVar
    _ <- forkIO (Client.attach socket link >>= putMVar result)
    loaded <- awaitShown "rc:Right True;"
    type' (Bytes "g")
    kept <- awaitShown ("seen:1:" <> encodeUtf8 (Text.pack theirs))
    type' (Bytes "q")
    output <- shown
    _ <- timeout 20_000_000 (takeMVar result)
    stopServers runtime
    zipWithM_ (\name value -> maybe (pure ()) (setEnv name) value) ["XDG_RUNTIME_DIR", "XDG_STATE_HOME", "XDG_CONFIG_HOME"] old
    pure (counterexample ("loaded " <> show loaded <> ", kept " <> show kept <> ": " <> show output) (loaded && kept))

stopServers :: FilePath -> IO ()
stopServers runtime = do
    ownPid <- getProcessID
    names <- filter (all (`elem` ['0' .. '9'])) <$> Directory.listDirectory "/proc"
    mapM_
        ( \name -> do
            environment <- try @SomeException (ByteString.readFile ("/proc" </> name </> "environ"))
            case environment of
                Right bytes | encodeUtf8 (Text.pack ("XDG_RUNTIME_DIR=" <> runtime)) `ByteString.isInfixOf` bytes, CPid (read name) /= ownPid -> signalProcess sigKILL (CPid (read name))
                _ -> pure ()
        )
        names

data Shell = Shell {model :: Shell.Model, posted :: Chan Shell.Event, repl :: REPL.REPL IO}

shellWidth, shellHeight :: Int
shellWidth = 80
shellHeight = 24

withShell :: Maybe Page.Page -> (Shell -> IO a) -> IO a
withShell opening = withModes Modes.defaults (Modes.bindings >> maybe (pure ()) (Monad.openPage . (.name)) opening)

withModes :: [Page.Page] -> Monad.HekhalM () -> (Shell -> IO a) -> IO a
withModes pages configuration action = withSystemTempDirectory "shell-state" \state -> withModesIn state pages configuration action

withModesIn :: FilePath -> [Page.Page] -> Monad.HekhalM () -> (Shell -> IO a) -> IO a
withModesIn state pages configuration action = do
    old <- lookupEnv "HEKHAL_STATE_HOME"
    setEnv "HEKHAL_STATE_HOME" state
    posted <- newChan
    repl <- REPL.newREPL REPL.ioConfiguration
    model <- Shell.start pages configuration Terminal.Capabilities{Terminal.releases = False, Terminal.synchronized = False, Terminal.graphics = Nothing, Terminal.colors = TrueColor} repl (writeChan posted)
    resized <- shellStep (Terminal.Resize shellWidth shellHeight) model
    result <- action Shell{model = resized, posted, repl}
    maybe (pure ()) (setEnv "HEKHAL_STATE_HOME") old
    pure result

shellStep :: Terminal.Input Shell.Event -> Shell.Model -> IO Shell.Model
shellStep input model = Shell.update input model >>= maybe (fail "the shell ended") pure

shellKeys :: [Terminal.Input Shell.Event] -> Shell -> IO Shell
shellKeys inputs shell = do
    model <- foldl (\acc input -> acc >>= shellStep input) (pure shell.model) inputs
    pure shell{model}

typedText :: String -> [Terminal.Input Shell.Event]
typedText = map (\c -> Terminal.Key (KChar c) [])

pressedKey :: Key -> [Modifier] -> Terminal.Input Shell.Event
pressedKey = Terminal.Key

shellStatement :: String -> Shell -> IO Shell
shellStatement text shell = do
    ran <- shellKeys (typedText ("(" <> text <> ")")) shell
    closed <- Shell.update (pressedKey (KChar 'c') [MCtrl]) ran.model
    pure (maybe ran (\model -> ran{model}) closed)

shownRows :: Shell -> [(Text, Bool)]
shownRows shell = [(Text.stripEnd (Text.concat [cluster | Glyph cluster _ <- row]), or [style.reversed | Glyph _ style <- row]) | row <- (compose shellWidth shellHeight (Shell.view shellWidth shellHeight shell.model).layers).rows]

screenRows :: Shell -> [(Text, [Glyph])]
screenRows shell = [(Text.stripEnd (Text.concat [cluster | Glyph cluster _ <- row]), row) | row <- (compose shellWidth shellHeight (Shell.view shellWidth shellHeight shell.model).layers).rows]

shownText :: Shell -> [Text]
shownText = map fst . shownRows

awaiting :: String -> (Shell -> Bool) -> Shell -> IO Shell
awaiting wanted done shell
    | done shell = pure shell
    | otherwise =
        timeout 60_000_000 (readChan shell.posted) >>= \case
            Nothing -> fail ("waited for " <> wanted <> " in\n" <> Text.unpack (Text.unlines (shownText shell)))
            Just event -> shellStep (Terminal.Custom event) shell.model >>= \model -> awaiting wanted done shell{model}

awaitingText :: Text -> Shell -> IO Shell
awaitingText wanted = awaiting (show wanted) (any (wanted `Text.isInfixOf`) . shownText)

awaitingCells :: Int -> Shell -> IO Shell
awaitingCells count = awaiting (show count <> " cells") (\shell -> length (cellRows shell) == count && not (any running (cellRows shell)))

rowOf :: Text -> Shell -> Maybe Int
rowOf text shell = findIndex (text `Text.isInfixOf`) (shownText shell)

cellRows :: Shell -> [Text]
cellRows shell = [row | row <- shownText shell, "(" `Text.isPrefixOf` row, Text.length row == shellWidth, ":" `Text.isSuffixOf` Text.dropEnd 2 row]

running :: Text -> Bool
running = Text.any (\c -> c >= '\x2800' && c <= '\x28ff')

cellCommands :: [Text] -> [Text]
cellCommands rows = [Text.stripEnd (Text.dropEnd 13 row) | row <- rows]

historyShowsTheStatementsRunAsCells :: Property
historyShowsTheStatementsRunAsCells = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    shell1 <- shellStatement ("3 + 4") shell0 >>= awaitingCells 1
    shell2 <- shellStatement ("nothingByThisName") shell1 >>= awaitingCells 2
    shell3 <- shellKeys [pressedKey (KChar 'j') []] shell2
    let showsOutput output shell = any ((== output) . Text.strip . Text.dropWhile (`elem` ("├└│ " :: String))) (shownText shell)
        reversedCell command shell = [reversed | (row, reversed) <- shownRows shell, command `Text.isPrefixOf` row]
    pure $
        conjoin
            [ counterexample "the status line is the top row, with the mode" (any (" N " `Text.isInfixOf`) (take 1 (shownText shell2)))
            , counterexample ("newest first, the newest under the status line, padded as its failure is open\n" <> Text.unpack (Text.unlines (shownText shell2))) (cellCommands (cellRows shell2) == ["(nothingByThisName)", "(3 + 4)"] && rowOf "(nothingByThisName)" shell2 == Just 2)
            , counterexample "every command row starts at the first column and ends in how long it took, the time of day in the last column" (all (\row -> "(" `Text.isPrefixOf` row && Text.length row == shellWidth && Text.any isDigit (Text.takeEnd 15 row) && ":" `Text.isInfixOf` Text.takeEnd 8 row) (cellRows shell2))
            , counterexample "the cursor is on the newest cell, and each cell shows what it showed" (showsOutput "7" shell2 && any ("not in scope" `Text.isInfixOf`) (shownText shell2) && reversedCell "(nothingByThisName)" shell2 == [True] && reversedCell "(3 + 4)" shell2 == [False])
            , counterexample ("moving down selects the older cell\n" <> Text.unpack (Text.unlines (shownText shell3)) <> show (shownRows shell3)) (showsOutput "7" shell3 && any ("not in scope" `Text.isInfixOf`) (shownText shell3) && reversedCell "(3 + 4)" shell3 == [True] && reversedCell "(nothingByThisName)" shell3 == [False] && length (cellRows shell3) == 2)
            ]

statementsRunAtOnceAndTabCompletesWhileOneRuns :: Property
statementsRunAtOnceAndTabCompletesWhileOneRuns = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    gate <- newEmptyMVar :: IO (MVar ())
    started <- newEmptyMVar :: IO (MVar ())
    _ <- REPL.bind shell0.repl "gate" gate
    _ <- REPL.bind shell0.repl "started" started
    _ <- REPL.execStatement shell0.repl (\_ -> REPL.Runner id) mempty STM.retry (Code.plain "import Control.Concurrent.MVar")
    inFlight <- shellStatement ("putMVar started () >> takeMVar gate >> pure 'x'") shell0
    takeMVar started
    completing <- shellKeys (typedText "(putStrL" <> [pressedKey KTab []]) inFlight >>= awaitingText "(putStrLn"
    cancelled <- shellKeys [Terminal.Key (KChar 'c') [MCtrl]] completing
    let runningCells shell = length (filter running (cellRows shell))
    another <- shellStatement ("21 * 2") cancelled >>= awaiting "42 shown and only the first statement running" (\shell -> any ("42" `Text.isInfixOf`) (shownText shell) && runningCells shell == 1)
    released <- putMVar gate () >> awaitingCells 2 another
    pure $
        conjoin
            [ counterexample "the first statement is still running when the second has ended" (runningCells another === 1)
            , counterexample (Text.unpack (Text.unlines (shownText released))) (any ("'x'" `Text.isInfixOf`) (shownText released) && runningCells released == 0)
            , counterexample ("ended commands are sorted by when they ended\n" <> Text.unpack (Text.unlines (shownText released))) (take 1 (cellCommands (cellRows released)) == ["(putMVar started () >> takeMVar gate >> pure 'x')"])
            ]

aMarkdownValueIsSetFlushToBothEdges :: Property
aMarkdownValueIsSetFlushToBothEdges = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    shell <- shellStatement ("Replumb.Text.Markdown (Data.Text.unwords (concat (replicate 12 [\"a\", \"bbb\", \"cc\", \"dddd\", \"eeeee\"])))") shell0 >>= awaitingCells 1
    let prose = drop 1 (filter (not . Text.null) (shownText shell))
        middle = take (length prose - 2) (drop 1 prose)
    pure (counterexample (Text.unpack (Text.unlines (shownText shell))) (length middle >= 2 && length (nub (Text.length <$> middle)) == 1 && all ((> 60) . Text.length) middle))

aKeyTypedOnTheTerminalReachesTheLink :: Property
aKeyTypedOnTheTerminalReachesTheLink = ioProperty do
    (master, slave) <- openPseudoTerminal
    saved <- traverse dup [stdInput, stdOutput]
    let restore = zipWithM_ dupTo saved [stdInput, stdOutput] >> traverse_ closeFd (master : slave : saved)
        arrived link =
            timeout 20_000_000 link.receive >>= \case
                Just (Bytes bytes) -> pure (Just bytes)
                Just _ -> arrived link
                Nothing -> pure Nothing
    traverse_ (dupTo slave) [stdInput, stdOutput]
    heard <- withTTY (\link -> PosixBytes.fdWrite master "x" >> arrived link) `finally` restore
    pure (heard === Just "x")

aTerminalTakenAgainAfterItWasGivenBackHearsItsKeys :: Property
aTerminalTakenAgainAfterItWasGivenBackHearsItsKeys = ioProperty do
    (master, slave) <- openPseudoTerminal
    saved <- traverse dup [stdInput, stdOutput]
    let restore = zipWithM_ dupTo saved [stdInput, stdOutput] >> traverse_ closeFd (master : slave : saved)
        arrived link =
            timeout 20_000_000 link.receive >>= \case
                Just (Bytes bytes) -> pure (Just bytes)
                Just _ -> arrived link
                Nothing -> pure Nothing
        heardOnce = withTTY (\link -> PosixBytes.fdWrite master "x" >> arrived link)
    traverse_ (dupTo slave) [stdInput, stdOutput]
    (first, second) <- ((,) <$> heardOnce <*> heardOnce) `finally` restore
    pure (first === Just "x" .&&. second === Just "x")

aStatementsOutputIsOneBlockAndEachValueIsItsOwn :: Property
aStatementsOutputIsOneBlockAndEachValueIsItsOwn = conjoin [counterexample "while it runs" (blocksOf whileRunning === 3), counterexample "when it has finished" (blocksOf afterwards === 4)]
  where
    started = Cells.add 80 24 (Time.LocalTime (Time.fromGregorian 2026 11 25) (Time.TimeOfDay 12 34 0)) "(x)" Cells.empty
    whileRunning = Cells.printing 80 24 0 REPL.Value "1\n" (Cells.printing 80 24 0 REPL.Standard "second line\n" (Cells.printing 80 24 0 REPL.Standard "first line\n" (Cells.printing 80 24 0 REPL.Value "0\n" started)))
    afterwards = Cells.finish 80 24 0 1 (Cells.Succeeded (Just (Display.Plain "2"))) Nothing whileRunning
    blocksOf cells = case Cells.tree cells of
        Branch grid | [r] <- grid.rows, [Branch statement] <- r.widgets -> length statement.rows - 1
        _ -> -1

aRunningStatementShowsWhatItPrintsInItsCell :: Property
aRunningStatementShowsWhatItPrintsInItsCell = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    gate <- newEmptyMVar :: IO (MVar ())
    _ <- REPL.bind shell0.repl "gate" gate
    _ <- REPL.execStatement shell0.repl (\_ -> REPL.Runner id) mempty STM.retry (Code.plain "import Control.Concurrent.MVar")
    printing <- shellStatement ("Replumb.Internal.Session.emit Replumb.Internal.Session.Standard \"hello from the statement\\n\" >> takeMVar gate") shell0 >>= awaitingText "hello from the statement"
    let runningCells shell = length (filter running (cellRows shell))
    released <- putMVar gate () >> awaitingCells 1 printing
    pure $
        conjoin
            [ counterexample "the output shows in the cell while it runs" (runningCells printing === 1)
            , counterexample (Text.unpack (Text.unlines (shownText released))) (any ("hello from the statement" `Text.isInfixOf`) (shownText released) && runningCells released == 0)
            ]

anOutputLeavesTwoColumnsAtItsRight :: Property
anOutputLeavesTwoColumnsAtItsRight = counterexample (Text.unpack (Text.unlines (map spansText rows))) (conjoin [Text.length (Text.stripEnd (spansText row)) <= 38 | row <- rows, not (any (`Text.isSuffixOf` spansText row) ["12:34", "12:35"])] .&&. conjoin [Text.length (spansText row) === 40 | row <- rows])
  where
    statement = Statement.Statement{Statement.label = Nothing, Statement.started = Just (Time.LocalTime (Time.fromGregorian 2026 11 25) (Time.TimeOfDay 12 34 0)), Statement.command = "(x)", Statement.editable = True, Statement.open = True, Statement.commandOpen = False, Statement.flipped = mempty, Statement.took = Just 3, Statement.spinner = Nothing, Statement.outputs = [Statement.Shown (Text.unwords (replicate 40 "word")), Statement.Written "12:35" (Text.unwords (replicate 40 "prose"))]}
    rows = fst (drawWindow 40 40 (scene (Branch (Grid (positional [[Statement.widget 40 statement]]) True True)) (OnWidget [])))

runningStatementsAreAboveFinishedOnes :: Property
runningStatementsAreAboveFinishedOnes = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    gate <- newEmptyMVar :: IO (MVar ())
    _ <- REPL.bind shell0.repl "gate" gate
    _ <- REPL.execStatement shell0.repl (\_ -> REPL.Runner id) mempty STM.retry (Code.plain "import Control.Concurrent.MVar")
    first <- shellStatement "takeMVar gate" shell0 >>= awaiting "a spinner" (any running . cellRows)
    second <- shellStatement "3 + 4" first >>= awaiting "a finished cell below the running one" (\shell -> length (cellRows shell) == 2 && length (filter running (cellRows shell)) == 1)
    released <- putMVar gate () >> awaitingCells 2 second
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText second))) (map running (cellRows second) === [True, False])
            , counterexample (Text.unpack (Text.unlines (shownText released))) (cellCommands (cellRows released) === ["(takeMVar gate)", "(3 + 4)"])
            ]

theCursorStaysOnItsCellWhenItsStatementFinishes :: Property
theCursorStaysOnItsCellWhenItsStatementFinishes = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    gate <- newEmptyMVar :: IO (MVar ())
    _ <- REPL.bind shell0.repl "gate" gate
    _ <- REPL.execStatement shell0.repl (\_ -> REPL.Runner id) mempty STM.retry (Code.plain "import Control.Concurrent.MVar")
    first <- shellStatement "takeMVar gate" shell0 >>= awaiting "a spinner" (any running . cellRows)
    second <- shellStatement "3 + 4" first >>= awaiting "a finished cell below the running one" (\shell -> length (cellRows shell) == 2 && length (filter running (cellRows shell)) == 1)
    onRunning <- shellKeys [pressedKey (KChar 'g') [], pressedKey (KChar 'g') []] second
    released <- putMVar gate () >> awaitingCells 2 onRunning
    let reversedRows shell = [Text.stripEnd (Text.dropEnd 13 (Text.concat [cluster | Glyph cluster _ <- row])) | row <- (compose shellWidth shellHeight (Shell.view shellWidth shellHeight shell.model).layers).rows, or [style.reversed | Glyph _ style <- row]]
    pure (counterexample (Text.unpack (Text.unlines (shownText released))) (take 1 (reversedRows released) === ["(takeMVar gate)"]))

theInfoOfACandidateKeepsItsLines :: Property
theInfoOfACandidateKeepsItsLines = ioProperty $ withShell Nothing \shell -> do
    posted <- newChan
    opened <- Prompt.open (Prompt.new "info")
    let info = pure (Just "a -> b\r\n\r\nfirst line\nsecond\tline")
    offered <- Prompt.heard (writeChan posted) (Prompt.Offering "(" (Minibuffer.Offered 0 [Minibuffer.Candidate "x" "x" info Nothing, Minibuffer.Candidate "y" "y" info Nothing])) opened
    chosen <- Prompt.press (writeChan posted) shell.repl 80 24 KTab [] offered
    first <- readChan posted
    second <- readChan posted
    informed <- Prompt.heard (writeChan posted) first chosen.prompt >>= Prompt.heard (writeChan posted) second
    let layers = Prompt.drawn 80 80 24 informed
        rows = [spansText row | Layer _ content <- layers, row <- content]
    pure (counterexample (Text.unpack (Text.unlines rows)) (conjoin [counterexample "a control character" (Text.all (>= ' ') (Text.concat rows)), counterexample "the lines are rows" (any (Text.isInfixOf "first line") rows && any (Text.isInfixOf "second") rows && not (any (\row -> "first line" `Text.isInfixOf` row && "second" `Text.isInfixOf` row) rows))]))

theSpinnerOfARunningStatementTurns :: Property
theSpinnerOfARunningStatementTurns = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    gate <- newEmptyMVar :: IO (MVar ())
    _ <- REPL.bind shell0.repl "gate" gate
    _ <- REPL.execStatement shell0.repl (\_ -> REPL.Runner id) mempty STM.retry (Code.plain "import Control.Concurrent.MVar")
    let spinners shell = map (Text.filter (\c -> c >= '\x2800' && c <= '\x28ff')) (filter running (cellRows shell))
    first <- shellStatement ("takeMVar gate") shell0 >>= awaiting "a spinner" (not . null . spinners)
    turned <- awaiting "the spinner turned" (\shell -> spinners shell /= spinners first) first
    finished <- putMVar gate () >> awaitingCells 1 turned
    pure (counterexample (show (spinners first, spinners turned)) (all (not . Text.null) (spinners turned) && null (spinners finished)))

outputNoStatementOwnsIsACellOfItsOwn :: Property
outputNoStatementOwnsIsACellOfItsOwn = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    shell <- REPL.withProcessOutput shell0.repl (hPutStrLn stdout "stray words" >> hFlush stdout >> awaitingText "stray words" shell0)
    pure (counterexample (Text.unpack (Text.unlines (shownText shell))) (any ("stray words" `Text.isInfixOf`) (shownText shell) && any ("stray output" `Text.isPrefixOf`) (shownText shell)))

enterTogglesACellOpenOrCollapsed :: Property
enterTogglesACellOpenOrCollapsed = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    ran <- shellStatement ("unlines (map show [1 .. 10 :: Int])") shell0 >>= awaitingCells 1
    collapsed <- shellKeys [pressedKey KEnter []] ran
    away <- shellStatement ("3 + 400") collapsed >>= awaitingCells 2
    back <- shellKeys [pressedKey (KChar 'j') []] away
    opened <- shellKeys [pressedKey KEnter []] back
    let has line shell = line `elem` map (Text.strip . Text.dropWhile (`elem` ("├└│ " :: String))) (shownText shell)
        more shell = any ("10 lines" `Text.isInfixOf`) (shownText shell)
        showing shell = (more shell, [has (Text.pack (show n)) shell | n <- [1 .. 10 :: Int]])
        lastFive = (True, replicate 10 False)
        all' = (False, replicate 10 True)
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText ran))) (showing ran === all')
            , counterexample (Text.unpack (Text.unlines (shownText collapsed))) (showing collapsed === lastFive)
            , counterexample "a cell the cursor has left is as it was" (showing away === lastFive)
            , counterexample (Text.unpack (Text.unlines (shownText opened))) (showing opened === all')
            ]

cellsRunAgainAndEditedCommandsRunAsNewCells :: Property
cellsRunAgainAndEditedCommandsRunAsNewCells = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    shell1 <- shellStatement ("3 + 4") shell0 >>= awaitingCells 1
    shell2 <- shellStatement ("5 + 6") shell1 >>= awaitingCells 2
    shell3 <- shellKeys [pressedKey (KChar 'j') [], pressedKey (KChar '.') []] shell2 >>= awaitingCells 3
    shell4 <- shellKeys [pressedKey (KChar 'j') [], pressedKey (KChar 'j') []] shell3
    shell5 <- shellKeys ([pressedKey (KChar 'k') [MCtrl], pressedKey (KChar 'k') [MCtrl], pressedKey (KChar '$') [], pressedKey (KChar ',') [], pressedKey (KChar 'i') []] <> typedText " + 7" <> [pressedKey KEnter []]) shell4 >>= awaitingCells 4
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText shell3))) (cellCommands (cellRows shell3) == ["(3 + 4)", "(5 + 6)", "(3 + 4)"])
            , counterexample (Text.unpack (Text.unlines (shownText shell5))) (cellCommands (cellRows shell5) == ["(3 + 4 + 7)", "(3 + 4)", "(5 + 6)", "(3 + 4)"])
            ]

leaderKeys :: Char -> [Terminal.Input Shell.Event]
leaderKeys c = typedText [' ', c]

millerWidthsAreThreeSeventhsFocusedAndTwoSeventhsOthers :: Property
millerWidthsAreThreeSeventhsFocusedAndTwoSeventhsOthers = conjoin [counterexample (show (count, focused)) (expected count focused) | count <- [1 .. 6], focused <- [0 .. count - 1]]
  where
    unit = 10
    expected count focused =
        let floats = Miller.columns (7 * unit) 24 focused [Miller.preview (Text.pack (show i)) Wrapped "x" | i <- [0 .. count - 1 :: Int]]
            titles = [Text.unpack f.title | f <- floats]
            widths = [(Text.unpack f.title, f.rectangle.width `div` unit) | f <- floats]
            lefts = [f.rectangle.left | f <- floats]
            right = count - 1 - focused
            wanted
                | focused >= 1 && right >= 1 = [focused - 1, focused, focused + 1]
                | focused == 0 = [0 .. min right 2]
                | otherwise = [max 0 (focused - 2) .. focused]
            sevenths i = if i == focused then 3 else 2
         in counterexample (show widths) (titles == map show wanted && and [w == sevenths (read t) | (t, w) <- widths] && lefts == scanl (+) 0 [unit * sevenths i | i <- init wanted])

sessionDirectory :: Shell -> IO FilePath
sessionDirectory shell = (\(Complete.Path directory) -> directory) <$> REPL.inSession shell.repl ReplumbFiles.pwd

chdirMovesTheWorkingDirectoryInMillerColumns :: Property
chdirMovesTheWorkingDirectoryInMillerColumns = ioProperty $ withSystemTempDirectory "chdir" \temporary -> do
    root <- Directory.canonicalizePath temporary
    Directory.withCurrentDirectory root $ withShell (Just Modes.history) \shell0 -> do
        Directory.createDirectoryIfMissing True (root </> "alpha" </> "sub")
        Directory.createDirectory (root </> "beta")
        writeFile (root </> "alpha" </> "inner.txt") "inside the alpha\nsecond line\n"
        writeFile (root </> "notes.txt") "some notes\n"
        ByteString.writeFile (root </> "blob.bin") (ByteString.pack [0, 1, 2, 3])
        let shows' text shell = any (text `Text.isInfixOf`) (shownText shell)
            key c = pressedKey (KChar c) []
        _ <- REPL.execStatement shell0.repl (\_ -> REPL.Runner id) mempty STM.retry (Code.plain "import System.Directory")
        opened <- shellKeys (leaderKeys 'c') shell0
        inside <- shellKeys [key 'l'] opened
        cwdInside <- sessionDirectory shell0
        outside <- shellKeys [key 'h'] inside
        up <- shellKeys [key 'h'] opened
        backDown <- shellKeys [key 'h', key 'l'] opened
        _ <- shellKeys [key 'j', key 'j', key 'j', pressedKey KEnter []] opened
        cwdFile <- sessionDirectory shell0
        entered <- shellKeys [pressedKey KEnter []] opened >>= awaitingText "/alpha "
        cwdEntered <- sessionDirectory shell0
        onFile <- shellKeys [key 'j'] inside
        onBinary <- shellKeys [key 'j', key 'j'] opened
        closed <- shellKeys [key 'q'] onFile
        closedAgain <- shellKeys [key 'q'] entered
        asked <- shellStatement ("pwd") closedAgain >>= awaitingCells 2
        _ <- shellKeys (leaderKeys 'c' <> [key 'h']) asked
        cwdOutside <- sessionDirectory shell0
        left <- shellStatement ("cd \"..\"") asked >>= awaitingCells 3
        busy <- foldM (\shell n -> shellStatement ((show n <> " + 0")) shell >>= awaitingCells (n + 3)) left [1 .. 4 :: Int]
        overHistory <- shellKeys (leaderKeys 'c') busy
        let lineOf shell index = Text.unpack (shownText shell !! index)
            corners shell glyph = [i | (i, c) <- zip [0 :: Int ..] (lineOf shell 1), [c] == glyph]
            bottoms shell column = [i | i <- [1 .. shellHeight - 1], take 1 (drop column (lineOf shell i)) == "╰"]
        pure $
            conjoin
                [ counterexample (Text.unpack (Text.unlines (shownText opened))) (all (`shows'` opened) ["alpha/", "beta/", "notes.txt", "╭ chdir-", "╭ alpha ", "inner.txt", "sub/"])
                , counterexample "l browses into the directory and leaves the working directory" (cwdInside == root && not (any ("alpha" `Text.isInfixOf`) (take 1 (shownText inside))) && shows' "╭ alpha " inside && shows' "inner.txt" inside)
                , counterexample "h browses back out" (shows' "notes.txt" outside && shows' "╭ chdir-" outside)
                , counterexample "Enter on a directory changes the working directory, and the status line says" (cwdEntered == root </> "alpha" && any ("alpha" `Text.isInfixOf`) (take 1 (shownText entered)) && shows' "inner.txt" entered && shows' "notes.txt" entered && shows' "╭ chdir-" entered)
                , counterexample (Text.unpack (Text.unlines (shownText overHistory))) (shows' "╭ chdir-" overHistory && any (not . Text.null . Text.strip) (drop 8 (shownText overHistory)))
                , counterexample "Enter on a file changes nothing" (cwdFile == root)
                , counterexample "the parent's column is there only once visited, the focused one is 3/7 and the others 2/7, fill the screen when there are three" (corners opened "╭" == [0, 34, 57] && corners up "╭" == [0, 34, 57] && corners inside "╭" == [0, 22, 57] && corners outside "╭" == [0, 34, 57] && corners backDown "╭" == [0, 22, 57] && take 1 (drop 79 (lineOf inside 1)) == "╮")
                , counterexample (show (map (bottoms opened) [0, 34])) (map (take 1 . bottoms opened) [0, 34] == [[6], [4]])
                , counterexample (Text.unpack (Text.unlines (shownText onFile))) (all (`shows'` onFile) ["╭ inner.txt ", "inside the", "second line"])
                , counterexample "a file that is no text says what it is" (shows' "binary file" onBinary && shows' "bytes" onBinary)
                , counterexample "h only browses: the working directory stays" (cwdOutside == root </> "alpha")
                , counterexample "q closes the columns" (not (shows' "╭ " closed))
                , counterexample "a statement that changes the directory moves the status line" (not (any ("alpha" `Text.isInfixOf`) (take 1 (shownText left))))
                , counterexample ("the statements run where the columns went\n" <> Text.unpack (Text.unlines (take 10 (shownText asked)))) (shows' (Text.pack (root </> "alpha")) asked)
                ]

chdirColumnsStayOpenWhileStatementsRun :: Property
chdirColumnsStayOpenWhileStatementsRun = ioProperty $ withSystemTempDirectory "chdir-open" \temporary -> do
    root <- Directory.canonicalizePath temporary
    Directory.withCurrentDirectory root $ withShell (Just Modes.history) \shell0 -> do
        Directory.createDirectoryIfMissing True (root </> "alpha" </> "sub")
        Directory.createDirectory (root </> "beta")
        opened <- shellKeys (leaderKeys 'c') shell0
        afterCd <- shellStatement ("cd \"alpha\"") opened >>= awaiting "the columns at alpha" (not . any ("╭ chdir-" `Text.isInfixOf`) . shownText)
        let shows' text shell = any (text `Text.isInfixOf`) (shownText shell)
        cwd <- sessionDirectory shell0
        pure $
            conjoin
                [ counterexample "the columns are open over the minibuffer" (shows' "╭ chdir-" opened)
                , counterexample (Text.unpack (Text.unlines (shownText afterCd))) (shows' "╭ alpha " afterCd && shows' "sub/" afterCd)
                , counterexample "the statement ran" (cwd == root </> "alpha")
                ]

chdirListsPathsLikeLs :: Property
chdirListsPathsLikeLs = ioProperty $ withSystemTempDirectory "chdir-ls" \temporary -> do
    root <- Directory.canonicalizePath temporary
    Directory.withCurrentDirectory root $ withShell (Just Modes.history) \shell0 -> do
        Directory.createDirectoryIfMissing True (root </> "alpha")
        writeFile (root </> "alpha" </> "sub.txt") "x"
        writeFile (root </> "alpha" </> "inner.txt") "y"
        Directory.createDirectory (root </> "beta")
        writeFile (root </> ".hidden") "h"
        writeFile (root </> "Zed") "z"
        writeFile (root </> "apple") "a"
        writeFile (root </> "run.sh") "#!/bin/sh\n"
        Directory.setPermissions (root </> "run.sh") (Directory.setOwnerExecutable True (Directory.emptyPermissions{Directory.readable = True}))
        Directory.createFileLink "apple" (root </> "link")
        Directory.createFileLink "nowhere" (root </> "orphan")
        let shows' text shell = any (text `Text.isInfixOf`) (shownText shell)
            key c = pressedKey (KChar c) []
            reversedRows shell = [row | (row, True) <- shownRows shell]
            styleOf text shell = listToMaybe [style | (row, glyphs) <- screenRows shell, text `Text.isInfixOf` row, Glyph _ style <- take 1 (drop (Text.length (fst (Text.breakOn text row))) glyphs)]
            styleAt text shell = listToMaybe [style | (row, glyphs) <- screenRows shell, text `Text.isInfixOf` row, Glyph _ style <- take 1 (drop (Text.length (fst (Text.breakOn text row)) + Text.length text - 1) glyphs)]
            rowsOrder shell names = map (\n -> rowOf n shell) names
        opened <- shellKeys (leaderKeys 'c') shell0
        shown <- shellKeys [key '.'] opened
        hidden' <- shellKeys [key '.', key '.'] opened
        intoBeta <- shellKeys [key 'j', key 'l', key 'j', key 'k'] opened
        backOutOfBeta <- shellKeys [key 'j', key 'l', key 'h', key 'l', key 'h'] opened
        backIn <- shellKeys [key 'l', key 'j', key 'h', key 'l'] opened
        pure $
            conjoin
                [ counterexample "hidden entries are hidden, and . shows them" (not (shows' ".hidden" opened) && shows' ".hidden" shown && not (shows' ".hidden" hidden'))
                , counterexample (Text.unpack (Text.unlines (shownText opened))) (and [shows' text opened | text <- ["alpha/", "beta/", "Zed", "apple", "link@", "orphan@", "run.sh*"]])
                , counterexample "directories first, then by code point" (let rows = rowsOrder opened ["alpha/", "beta/", "Zed", "apple", "link@", "orphan@", "run.sh*"] in all isJust rows && and (zipWith (<) rows (drop 1 rows)))
                , counterexample "the colours of ls" (map (\(text, shell) -> fmap (\s -> (s.foreground, s.bold)) (styleOf text shell)) [("alpha/", opened), ("link@", opened), ("orphan@", opened), ("run.sh*", opened), ("apple", opened)] == [Just (Just (Indexed 4), True), Just (Just (Indexed 6), True), Just (Just (Indexed 1), True), Just (Just (Indexed 2), True), Just (Nothing, False)])
                , counterexample "the indicator is not coloured" (and [fmap (.foreground) (styleOf (Text.dropEnd 1 text) opened) == Just (Just color) | (text, color) <- [("beta/", Indexed 4), ("run.sh*", Indexed 2)]] && and [fmap (.foreground) (styleAt text opened) == Just Nothing | text <- ["beta/", "run.sh*"]])
                , counterexample "the indicator is not coloured" (fmap (.foreground) (styleOf "/" opened) /= Just (Just (Indexed 4)) && fmap (.foreground) (styleOf "*" opened) /= Just (Just (Indexed 2)))
                , counterexample "an empty directory shows no marker" (not (shows' "(empty)" intoBeta) && shows' "╭ beta " intoBeta)
                , counterexample (Text.unpack (Text.unlines (shownText backOutOfBeta))) (any ("beta/" `Text.isInfixOf`) (reversedRows backOutOfBeta))
                , counterexample (Text.unpack (Text.unlines (shownText backIn))) (any ("sub.txt" `Text.isInfixOf`) (reversedRows backIn) && not (any ("inner.txt" `Text.isInfixOf`) (reversedRows backIn)))
                ]

lsSetsPathsInColumnsOfWidgetsThatEnterBrowses :: Property
lsSetsPathsInColumnsOfWidgetsThatEnterBrowses = ioProperty $ withSystemTempDirectory "grid" \temporary -> do
    root <- Directory.canonicalizePath temporary
    Directory.withCurrentDirectory root $ withShell (Just Modes.history) \shell0 -> do
        Directory.createDirectoryIfMissing True (root </> "alpha")
        Directory.createDirectoryIfMissing True (root </> "beta")
        writeFile (root </> "notes.txt") "x"
        writeFile (root </> ".hidden") "x"
        writeFile (root </> "run.sh") "#!/bin/sh\n"
        Directory.setPermissions (root </> "run.sh") (Directory.setOwnerExecutable True (Directory.emptyPermissions{Directory.readable = True}))
        let key c = pressedKey (KChar c) []
            styleOf text shell = listToMaybe [style | (row, glyphs) <- screenRows shell, text `Text.isInfixOf` row, Glyph _ style <- take 1 (drop (Text.length (fst (Text.breakOn text row))) glyphs)]
            enter = pressedKey KEnter []
            ctrl c = pressedKey (KChar c) [MCtrl]
        listed <- shellStatement ("Replumb.Files.ls \".\"") shell0 >>= awaitingCells 1
        onAlpha <- shellKeys [ctrl 'k', key 'j', ctrl 'k'] listed
        onNotes <- shellKeys [key 'l', key 'l'] onAlpha
        _ <- shellKeys [key 'l', key 'l', enter] onAlpha
        cwdOnFile <- sessionDirectory shell0
        entered <- shellKeys [key 'l', enter] onAlpha >>= awaitingCells 2
        cwdEntered <- sessionDirectory shell0
        let rowWith text shell = listToMaybe [row | row <- shownText shell, text `Text.isInfixOf` row]
        pure $
            conjoin
                [ counterexample (Text.unpack (Text.unlines (shownText listed))) (all (\text -> maybe False (\row -> all (`Text.isInfixOf` row) ["alpha/", "beta/", "notes.txt", "run.sh*"]) (rowWith text listed)) ["alpha/", "run.sh*"])
                , counterexample "names are relative to the directory listed, and hidden ones are not there" (not (any ("./" `Text.isInfixOf`) (shownText listed)) && not (any (".hidden" `Text.isInfixOf`) (shownText listed)))
                , counterexample "the paths are coloured as ls does" (fmap (\s -> (s.foreground, s.bold)) (styleOf "alpha" listed) == Just (Just (Indexed 4), True) && fmap (.foreground) (styleOf "run.sh" listed) == Just (Just (Indexed 2)))
                , counterexample "each path is a widget of its own: selecting one shades that one only" (fmap (.reversed) (styleOf "alpha" onAlpha) == Just True && fmap (.reversed) (styleOf "beta" onAlpha) == Just False && fmap (.reversed) (styleOf "notes" onNotes) == Just True && fmap (.reversed) (styleOf "alpha" onNotes) == Just False)
                , counterexample "Enter on a file changes nothing" (cwdOnFile == root)
                , counterexample (Text.unpack (Text.unlines (shownText entered))) (cwdEntered == root </> "beta" && any ("(cd " `Text.isInfixOf`) (shownText entered))
                ]

statementsShowTablesAlignedAndDiffsColoured :: Property
statementsShowTablesAlignedAndDiffsColoured = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    let styleOf text shell = listToMaybe [style | (row, glyphs) <- screenRows shell, text `Text.isInfixOf` row, Glyph _ style <- take 1 (drop (Text.length (fst (Text.breakOn text row))) glyphs)]
    table <- shellStatement ("Replumb.Display.Table [[Replumb.Display.Plain \"a\", Replumb.Display.Prose \"first\"], [Replumb.Display.Plain \"long name\", Replumb.Display.Prose \"second\"]]") shell0 >>= awaitingCells 1
    changes <- shellStatement ("Replumb.Files.diff (Data.Text.pack \"a\\nremoved\\n\") (Data.Text.pack \"a\\nadded\\n\")") table >>= awaitingCells 2
    let column text shell = listToMaybe [Text.length (fst (Text.breakOn text row)) | (row, _) <- screenRows shell, text `Text.isInfixOf` row]
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText table))) (column "first" table == column "second" table && isJust (column "first" table) && fmap (> 8) (column "first" table) == Just True)
            , counterexample (Text.unpack (Text.unlines (shownText changes))) (any ("@@ -1,2 +1,2 @@" `Text.isInfixOf`) (shownText changes) && fmap (.foreground) (styleOf "+added" changes) == Just (Just (Indexed 2)) && fmap (.foreground) (styleOf "-removed" changes) == Just (Just (Indexed 1)))
            ]

statementsHighlightHaskellAlsoInTheCellsOfAColumn :: Property
statementsHighlightHaskellAlsoInTheCellsOfAColumn = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    let styleOf text shell = listToMaybe [style | (row, glyphs) <- screenRows shell, not ("(" `Text.isPrefixOf` row), text `Text.isInfixOf` row, Glyph _ style <- take 1 (drop (Text.length (fst (Text.breakOn text row))) glyphs)]
        column text shell = listToMaybe [Text.length (fst (Text.breakOn text row)) | (row, _) <- screenRows shell, text `Text.isInfixOf` row]
    shown <- shellStatement "Replumb.Display.Stack [Replumb.Display.Haskell \"if x then 1 else 2\", Replumb.Display.Table [[Replumb.Display.Haskell \"f\", Replumb.Display.Haskell \"if y then 3 else 4\", Replumb.Display.Prose \"first doc\"], [Replumb.Display.Haskell \"longer\", Replumb.Display.Haskell \"z\", Replumb.Display.Prose \"second doc\"]]]" shell0 >>= awaitingCells 1
    pure $
        counterexample (Text.unpack (Text.unlines (shownText shown))) $
            conjoin
                [ counterexample "a block of Haskell is highlighted" (fmap (.bold) (styleOf "if x" shown) === Just True .&&. fmap (.foreground) (styleOf "1 else" shown) === Just (Just (Indexed 5)))
                , counterexample "so are the cells of a column of Haskell" (fmap (.bold) (styleOf "if y" shown) === Just True .&&. fmap (.foreground) (styleOf "3 else" shown) === Just (Just (Indexed 5)))
                , counterexample "the cells of prose are not" (fmap (.bold) (styleOf "first" shown) === Just False)
                , counterexample "the columns are aligned" (column "first" shown === column "second" shown .&&. fmap (> 8) (column "first" shown) === Just True)
                ]

theWheelPushesTheCursorAlong :: Property
theWheelPushesTheCursorAlong = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    filled <- foldM (\shell n -> shellStatement ((show n <> " + 0")) shell >>= awaiting (show n) (\s -> any ((== Text.pack (show n)) . Text.strip . Text.dropWhile (`elem` ("├└│ " :: String))) (shownText s))) shell0 [1 .. 40 :: Int]
    scrolled <- shellKeys [Terminal.Wheel 0 0 25] filled
    let highlighted shell = [row | (row, True) <- shownRows shell]
    pure $
        counterexample (Text.unpack (Text.unlines (shownText scrolled))) (not (null (highlighted filled)) && not (null (highlighted scrolled)) && highlighted filled /= highlighted scrolled)

scrollingKeepsTheCursorInSight :: Positive Int -> Positive Int -> Bool -> Bool -> [Int] -> Property
scrollingKeepsTheCursorInSight (Positive wide) (Positive tall) spaced inText turns = conjoin (map kept (scanl (flip (scroll width height)) (onCursor (Window.inSight start.tree width height) start) turns))
  where
    width = 20 + wide `mod` 80
    height = 1 + tall `mod` 30
    start = scene (Branch (Grid (positional [[row] | row <- sampleRows 40]) True spaced)) ((if inText then InText else OnWidget) [Coordinates (Number 0) 0])
    kept s = counterexample (show (s.focus, windowScroll width height s)) (windowScroll width height (onCursor (Window.inSight s.tree width height) s) === windowScroll width height s)

tildes :: [[Span]] -> Int
tildes rows = length [() | Span style "~" : _ <- rows, style.dim, not style.reversed, not style.shaded]

scrollingEndsWithTheLastLineAtTheTop :: Property
scrollingEndsWithTheLastLineAtTheTop =
    conjoin
        [ counterexample (show (lines', focus)) $
            conjoin
                [ tildes (at 0) === 0
                , tildes (at (max 0 (lines' - 10))) === 0
                , tildes (at (max 0 (lines' - 10) + 1)) === max 1 (11 - lines')
                , tildes (at 1000) === 9
                , Text.strip (Text.concat (map (.text) (concat (take 1 (at 1000))))) === "line " <> Text.pack (show lines')
                ]
        | lines' <- [3, 10, 40 :: Int]
        , focus <- [OnWidget [], OnWidget firstText, InText firstText]
        , let at rows = (frame 30 10 (scroll 30 10 rows (scene (stack True [Leaf (textWidget Wrapped False ("line " <> Text.pack (show n))) | n <- [1 .. lines']]) focus))).rows
        ]

aPageThatShrinksIsNotPastItsEnd :: Property
aPageThatShrinksIsNotPastItsEnd = conjoin [tildes (shown 30) === 0, counterexample "one that was scrolled past it is" (tildes (shown 35) === 9)]
  where
    linesOf count = stack True [Leaf (textWidget Wrapped False (Text.intercalate "\n" (replicate count "line")))]
    shown rows = (frame 30 10 (Scene (linesOf 30) (scroll 30 10 rows (scene (linesOf 40) (OnWidget []))).cursor)).rows

scrollingAwayFromADraftLeavesItToGoBackTo :: Property
scrollingAwayFromADraftLeavesItToGoBackTo =
    conjoin
        [ counterexample "in sight, it is typed in" (inPlace.mode === Insert .&&. inPlace.focus === InText firstText)
        , counterexample "keys held with Control don't scroll it" (conjoin [windowScroll 30 10 (press (KChar c) [MCtrl] draft) === windowScroll 30 10 draft | c <- "eydufb"])
        , counterexample "out of sight, it isn't" (away.mode === Normal .&&. away.focus === InText [Coordinates (Number 2) 0])
        , counterexample "i goes back to where it was typed in" (draftOf (press (KChar 'i') [] away) === (Insert, InText firstText, Just "draft"))
        , counterexample "but not once the cursor was moved" ((press (KChar 'i') [] (press (KChar 'j') [] away)).mode === Normal)
        , counterexample "Control and u erases it" (fmap contentsAt (leafAt firstText (press (KChar 'u') [MCtrl] draft)) === Just "")
        ]
  where
    draft = typed "draft" (onCursor (\w -> w{Window.mode = Insert}) (scene (stack True (Leaf (textWidget Wrapped True "") : [Leaf (textWidget Wrapped False "output") | _ <- [1 .. 40 :: Int]])) (InText firstText)))
    press key modifiers s = fst (handleKey 30 10 key modifiers s)
    inPlace = scroll 30 10 (-1) (scroll 30 10 0 draft)
    away = scroll 30 10 2 draft
    contentsAt text = contents text.widget
    draftOf s = (s.mode, s.focus, contentsAt <$> leafAt firstText s)

scrollingExtendsASelection :: Property
scrollingExtendsASelection = conjoin [counterexample (show rows) (fmap ((.selection) . (.state)) (leafAt firstText (scroll 30 10 rows start)) === Just expected) | (rows, expected) <- [(5, Selection 0 11), (15, Selection 0 31), (30, Selection 0 61)]]
  where
    -- one character and a line break in each row
    start = onCursor (\w -> w{Window.extending = True}) (scene (stack True [Leaf (textWidget Wrapped False (Text.intercalate "\n" (replicate 60 "x")))]) (InText firstText))

theWheelScrollsByLessThanACell :: Property
theWheelScrollsByLessThanACell = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    filled <- filledShell shell0
    scrolled <- shellKeys [Terminal.Wheel 0 0 3] filled
    pure (counterexample (Text.unpack (Text.unlines (shownText scrolled))) (take 20 (drop 1 (shownText scrolled)) === drop 4 (shownText filled)))

-- more cells than there is room for, with several lines each
filledShell :: Shell -> IO Shell
filledShell shell0 = foldM (\shell count -> shellStatement "Replumb.Internal.Session.emit Replumb.Internal.Session.Standard (Data.String.fromString (unlines (map show [100 .. 106])))" shell >>= awaitingCells count) shell0 [1 .. 3]

thePageScrollsUnderTheMinibuffer :: Property
thePageScrollsUnderTheMinibuffer = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    typing <- filledShell shell0 >>= shellKeys (typedText "(dra")
    let typedAfter inputs = shellKeys (inputs <> typedText "ft") typing
        control = map (\c -> pressedKey (KChar c) [MCtrl]) "eydfb"
        minibuffer shell = Text.takeWhile (/= ' ') (Text.concat (take 1 (shownText shell)))
        page = drop 1 . shownText
    still <- typedAfter []
    turned <- typedAfter [Terminal.Wheel 0 0 3]
    paged <- typedAfter [pressedKey KPageDown []]
    held <- typedAfter control
    pure $
        conjoin
            [ map minibuffer [still, turned, paged, held] === replicate 4 "(draft"
            , counterexample "the wheel scrolls the page" (take 20 (page turned) === drop 3 (page still))
            , counterexample "Page Down scrolls it" (page paged =/= page still)
            , counterexample "keys held with Control don't" (page held === page still)
            ]

aPagePastItsEndStaysWhereItIs :: Property
aPagePastItsEndStaysWhereItIs = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    running' <- filledShell shell0 >>= shellKeys (typedText "(Control.Concurrent.threadDelay 2000000 >> pure 7777)")
    past <- shellKeys [Terminal.Wheel 0 0 1000] running'
    printed <- untilAbove "7777" past
    resized <- shellKeys [Terminal.Resize 60 12, Terminal.Resize shellWidth shellHeight] printed
    let below shell = length (filter (== "~") (shownText shell))
    pure $
        counterexample (Text.unpack (Text.unlines (shownText printed))) $
            conjoin [below running' === 0, below past === 22, drop 1 (shownText printed) === drop 1 (shownText past), below resized === 22]
  where
    untilAbove text shell = do
        top <- shellKeys [Terminal.Wheel 0 0 (-1000)] shell
        if any (text `Text.isInfixOf`) (map (Text.drop 2) (filter (not . Text.isPrefixOf "(") (shownText top)))
            then pure shell
            else readChan shell.posted >>= \event -> shellKeys [Terminal.Custom event] shell >>= untilAbove text

scrollingAwayFromAProgramStopsTypingToIt :: Property
scrollingAwayFromAProgramStopsTypingToIt = ioProperty $ runningScript ["echo ready", "read line", "echo got:$line", "read line"] \command -> withShell (Just Modes.history) \shell0 -> do
    started <- filledShell shell0 >>= shellStatement command >>= awaitingText "ready"
    inSight <- shellKeys (Terminal.Wheel 0 0 1 : typedText "a" <> [pressedKey KEnter []]) started >>= awaitingText "got:a"
    away <- shellKeys [Terminal.Wheel 0 0 12] inSight
    opened <- shellKeys (typedText "(b") away
    pure (counterexample (Text.unpack (Text.unlines (shownText opened))) (not (any ("got:a" `Text.isInfixOf`) (shownText away)) && any ("(b" `Text.isPrefixOf`) (shownText opened)))

theWheelGoesToAProgramOnTheAlternateScreen :: Property
theWheelGoesToAProgramOnTheAlternateScreen = ioProperty $ runningScript ["stty raw -echo", "printf '\\033[?1049h\\033[?1000h\\033[?1006hasked'", "wheel=$(head -c 10 | tail -c 9)", "printf \"got:$wheel\"", "sleep 1", "stty sane"] \command -> withShell (Just Modes.history) \shell0 -> do
    asked <- shellStatement command shell0 >>= awaitingText "asked"
    told <- shellKeys [Terminal.Wheel 9 4 3] asked >>= awaitingText "got:"
    pure (counterexample (Text.unpack (Text.unlines (shownText told))) (any ("got:[<65;10;5" `Text.isInfixOf`) (shownText told)))

theWheelsBytesScrollPastTheEnd :: Property
theWheelsBytesScrollPastTheEnd = ioProperty $ withSystemTempDirectory "wheel-state" \state -> do
    setEnv "HEKHAL_STATE_HOME" state
    repl <- REPL.newREPL REPL.ioConfiguration
    (link, type', awaitShown, shownSoFar) <- fakeTerminal "/a" []
    outcome <- newEmptyMVar
    _ <- forkIO do
        started <- awaitShown "\ESC[?25l"
        type' (Bytes "(map (+ 7000) [1 .. 4])")
        filled <- awaitShown "7003"
        before <- shownSoFar
        type' (Bytes (ByteString.concat (replicate 9 "\ESC[<65;10;3M")))
        past <- awaitShown "~\ESC[0"
        putMVar outcome (counterexample (show (started, filled, past)) (started && filled && past && not ("~\ESC[0" `ByteString.isInfixOf` before)))
        type' Hangup
    REPL.inSession repl (Scope.keep link)
    Terminal.runOn link Shell.view Shell.update (\capabilities post -> Shell.start Modes.defaults (Modes.bindings >> Monad.openPage Modes.history.name) capabilities repl post)
    takeMVar outcome

theHistoryViewIsAPageOfItsOwn :: Property
theHistoryViewIsAPageOfItsOwn = ioProperty do
    blank <- withShell Nothing \shell0 -> do
        ran <- shellStatement ("3 + 4") shell0 >>= awaitingText "╭"
        switched <- shellKeys (leaderKeys 'h') ran
        pure (cellRows ran, any ("7" `Text.isInfixOf`) (shownText ran), cellRows switched)
    history <- withShell (Just Modes.history) \shell0 -> do
        ran <- shellStatement ("3 + 4") shell0 >>= awaitingCells 1
        pure (cellRows ran, any ("╭" `Text.isInfixOf`) (shownText ran), any snd (shownRows shell0))
    pure $
        conjoin
            [ counterexample "a blank page has no cells, and a toast for what was shown" (case blank of (before, toasted, _) -> null before && toasted)
            , counterexample "space and h show the cells" (case blank of (_, _, shown) -> cellCommands shown == ["(3 + 4)"])
            , counterexample "the history view has the cell and no toast" (case history of (cells, toasted, _) -> cellCommands cells == ["(3 + 4)"] && not toasted)
            , counterexample "with no cells nothing is selected" (case history of (_, _, selected') -> not selected')
            ]

reversedText :: Shell -> Text
reversedText shell = Text.concat [cluster | row <- (compose shellWidth shellHeight (Shell.view shellWidth shellHeight shell.model).layers).rows, Glyph cluster style <- row, style.reversed]

selectingTheOutputOfACellCopiesIt :: Property
selectingTheOutputOfACellCopiesIt = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    ran <- shellStatement ("show 12345 ++ \" and more\"") shell0 >>= awaitingCells 1
    inWord <- shellKeys [pressedKey (KChar 'k') [MCtrl], pressedKey (KChar 'j') [], pressedKey (KChar 'k') [MCtrl], pressedKey (KChar 'e') []] ran
    copied <- shellKeys [pressedKey (KChar 'c') []] inWord
    pure $
        conjoin
            [ counterexample (show (reversedText inWord)) (Text.length (reversedText inWord) > 1 && reversedText inWord `Text.isInfixOf` "12345 and more")
            , counterexample (Text.unpack (Text.unlines (shownText copied))) (any ("chars copied" `Text.isInfixOf`) (shownText copied))
            ]

anAppCanAddAMode :: Property
anAppCanAddAMode = ioProperty $ withModes (countingPage : Modes.defaults) (Modes.bindings >> Monad.bind Normal "<Spc>z" (Monad.openPage countingPage.name) >> Monad.openPage Modes.history.name) \shell0 -> do
    ran <- shellStatement ("3 + 4") shell0 >>= awaitingCells 1
    opened <- shellKeys (leaderKeys 'z') ran
    pressed' <- shellKeys (typedText " (a") opened
    closed <- shellKeys (typedText "q") pressed'
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText opened))) (any ("statements: 1" `Text.isInfixOf`) (shownText opened) && null (cellRows opened))
            , counterexample (Text.unpack (Text.unlines (shownText pressed'))) (any ("a pressed" `Text.isInfixOf`) (shownText pressed') && not (any ("SPC" `Text.isInfixOf`) (shownText pressed')))
            , counterexample "closing gives the cursor back to the mode before" (cellCommands (cellRows closed) == ["(3 + 4)"])
            ]

aBindingCanAddAPageToTheShell :: Property
aBindingCanAddAPageToTheShell = ioProperty $ withModes Modes.defaults (Modes.bindings >> Monad.addPage countingPage >> Monad.bind Normal "<Spc>z" (Monad.openPage countingPage.name) >> Monad.openPage Modes.history.name) \shell0 -> do
    opened <- shellKeys (leaderKeys 'z') shell0
    pressed' <- shellKeys (typedText "a") opened
    pure (counterexample (Text.unpack (Text.unlines (shownText pressed'))) (any ("a pressed" `Text.isInfixOf`) (shownText pressed')))

chordsOf :: Text -> [(Key, [Modifier])]
chordsOf text = either (error . Text.unpack) (\(Keys.Keys chords) -> map Keys.unchord (toList chords)) (Keys.parseKeys text)

keysAreWrittenAsInVi :: Property
keysAreWrittenAsInVi =
    conjoin
        [ chordsOf "gg" === [(KChar 'g', []), (KChar 'g', [])]
        , chordsOf "<Spc>a" === [(KChar ' ', []), (KChar 'a', [])]
        , chordsOf "<C-s>" === [(KChar 's', [MCtrl])]
        , chordsOf "<M-x>" === [(KChar 'x', [MAlt])]
        , chordsOf "<Esc><CR><Tab><BS>" === [(KEsc, []), (KEnter, []), (KTab, []), (KBS, [])]
        , chordsOf "<S-Tab>" === [(KBackTab, [])]
        , chordsOf "<S-a>" === chordsOf "A"
        , chordsOf "<C-M-Left>" === [(KLeft, [MCtrl, MAlt])]
        , chordsOf "<m-c-left>" === chordsOf "<C-M-Left>"
        , chordsOf "<F5><lt><C-->" === [(KFunction 5, []), (KChar '<', []), (KChar '-', [MCtrl])]
        ]

keysAreShownAsTheyAreWritten :: Property
keysAreShownAsTheyAreWritten = conjoin [counterexample (Text.unpack written) (fmap Keys.showKeys (Keys.parseKeys written) === Right written) | written <- ["<Spc>a", "gg", "<C-s>", "<Esc>", "<CR>", "<Tab>", "<S-Tab>", "<M-x>", "<lt>", "<gt>", "<F12>", "<C-M-Left>", "<C-S-Home>"]]

malformedKeysAreAnErrorThatSaysWhatIsWrong :: Property
malformedKeysAreAnErrorThatSaysWhatIsWrong = ioProperty do
    raised <- try @ErrorCall (evaluate (Keys.showKeys "<C-s"))
    pure $
        conjoin
            [ Keys.parseKeys "<C-s" === Left "keys \"<C-s\": no > closes the <; write a literal one as <lt>"
            , Keys.parseKeys "a<Wat>" === Left "keys \"a<Wat>\": <Wat> is no key"
            , Keys.parseKeys "" === Left "keys \"\": no keys"
            , Keys.parseKeys "<>" === Left "keys \"<>\": <> is no key"
            , either (\(ErrorCall message) -> Left message) Right raised === Left "keys \"<C-s\": no > closes the <; write a literal one as <lt>"
            ]

countingPage :: Page.Page
countingPage = Page.Page{Page.name = "counting", Page.load = \_ -> pure (countingInstance (0 :: Int))}
  where
    countingInstance n =
        Page.Instance
            { Page.open = \_ _ -> pure (countingInstance n)
            , Page.handle = \_ _ input -> pure case input of
                Terminal.Custom (Page.Started{}) -> (countingInstance (n + 1), [])
                Terminal.Custom (Page.Posted event) | Just (number :: Int) <- fromDynamic event -> (countingInstance n, [Page.Say ("posted " <> Text.pack (show number))])
                Terminal.Custom Page.Reloaded -> (countingInstance n, [Page.Say "reloaded"])
                Terminal.Key (KChar 'q') [] -> (countingInstance n, [Page.Close])
                Terminal.Key (KChar c) [] -> (countingInstance n, [Page.Say (Text.pack [c] <> " pressed")])
                _ -> (countingInstance n, [])
            , Page.drawn = \_ width height -> Page.Drawn [Layer (Rectangle 0 1 width (height - 1)) ([Span plainStyle (Text.pack ("statements: " <> show n))] : replicate (height - 2) [Span plainStyle (Text.replicate width " ")])] [] Nothing thinCursor Nothing []
            , Page.window = Nothing
            , Page.place = Nothing
            , Page.meters = ""
            , Page.modal = True
            , Page.quiet = False
            }

statementShows :: String -> Text -> Shell -> IO Shell
statementShows text wanted shell = shellStatement (text) shell >>= awaitingText wanted

theMinibufferSeesReplumbAndTakesImportsAndBindings :: Property
theMinibufferSeesReplumbAndTakesImportsAndBindings = ioProperty $ withShell Nothing \shell0 -> do
    shell1 <- statementShows "exists \"/\"" "True" shell0
    shell2 <- statementShows "typeOf \"Data.Char.toUpper\"" "Char -> Char" shell1
    shell3 <- statementShows "Data.Map.size (Data.Map.fromList [(1 :: Int, 'x'), (2, 'y')])" "2" shell2
    shell4 <- statementShows "a = 20" "bound a" shell3
    shell5 <- statementShows "b <- pure 3" "bound b" shell4
    shell6 <- statementShows "let c = 400" "bound c" shell5
    shell7 <- statementShows "a + b + c" "423" shell6
    shell8 <- shellStatement ("import Data.Char") shell7
    _ <- statementShows "toUpper 'q'" "'Q'" shell8
    pure True

tabCompletesModulesInImportsAndPaths :: Property
tabCompletesModulesInImportsAndPaths = ioProperty $ withSystemTempDirectory "paths" \temporary -> do
    root <- Directory.canonicalizePath temporary
    Directory.createDirectoryIfMissing True (root </> "GIT" </> "hekhal" </> "src")
    writeFile (root </> "GIT" </> "hekhal" </> "inner.txt") ""
    writeFile (root </> "beta.txt") ""
    old <- lookupEnv "HOME"
    setEnv "HOME" root
    _ <- Directory.withCurrentDirectory root $ withShell Nothing \shell0 -> do
        let completing text wanted = shellKeys (typedText text <> [pressedKey KTab []]) shell0 >>= awaitingText wanted
        _ <- completing "(import Data.Ch" "(import Data.Char"
        _ <- completing "(exists \"be" "(exists \"beta.txt\""
        _ <- completing "(cd ~/GIT/hek" "(cd \"~/GIT/hekhal/\""
        _ <- completing "(cd \"~/GIT/hekhal/\"sr" "(cd \"~/GIT/hekhal/src/\""
        completing ("(cd \"" <> root <> "/GIT/he") ("GIT/hekhal/\"")
    maybe (pure ()) (setEnv "HOME") old
    pure True

tabCompletesFromTheDirectoryTheREPLIsIn :: Property
tabCompletesFromTheDirectoryTheREPLIsIn = ioProperty $ withSystemTempDirectory "paths" \temporary -> do
    root <- Directory.canonicalizePath temporary
    Directory.createDirectoryIfMissing True (root </> "sub" </> "deeper")
    writeFile (root </> "sub" </> "inner.txt") ""
    writeFile (root </> "top.txt") ""
    Directory.withCurrentDirectory root $ withShell Nothing \shell0 -> do
        shell1 <- statementShows "cd \"sub\"" "sub" shell0
        let completing text wanted = shellKeys (typedText text <> [pressedKey KTab []]) shell1 >>= awaitingText wanted
        _ <- completing "(exists \"in" "(exists \"inner.txt\""
        _ <- completing "(exists \"de" "(exists \"deeper/\""
        _ <- completing "(cd de" "(cd \"deeper/\""
        _ <- completing "(edit \"in" "(edit \"inner.txt\""
        pure True

tabCompletesGlobArguments :: Property
tabCompletesGlobArguments = ioProperty $ withSystemTempDirectory "paths" \temporary -> do
    root <- Directory.canonicalizePath temporary
    Directory.createDirectoryIfMissing True (root </> "alpha")
    writeFile (root </> "beta.txt") ""
    _ <- Directory.withCurrentDirectory root $ withShell Nothing \shell0 -> do
        let completing text wanted = shellKeys (typedText text <> [pressedKey KTab []]) shell0 >>= awaitingText wanted
        _ <- completing "(ls \"be" "(ls \"beta.txt\""
        _ <- completing "(rm \"be" "(rm \"beta.txt\""
        _ <- completing "(size \"be" "(size \"beta.txt\""
        _ <- completing "(find \"al" "(find \"alpha/\""
        _ <- completing "(grep \"x\" \"be" "(grep \"x\" \"beta.txt\""
        _ <- completing "(cp \"be" "(cp \"beta.txt\""
        _ <- completing "(view \"be" "(view \"beta.txt\""
        _ <- completing "(ls \"*.t" "(ls \"beta.txt\""
        completing "(edit \"be" "(edit \"beta.txt\""
    pure True

tabCompletesModuleNamesInStrings :: Property
tabCompletesModuleNamesInStrings = ioProperty $ withShell Nothing \shell0 -> do
    let completing text wanted = shellKeys (typedText text <> [pressedKey KTab []]) shell0 >>= awaitingText wanted
    _ <- completing "(modulesUnder \"Data.Ch" "(modulesUnder \"Data.Char\""
    _ <- completing "(typeOf \"Data.Char.toU" "(typeOf \"Data.Char.toUpper\""
    _ <- completing "(docOf \"Data.Char.isAl" "isAlpha"
    _ <- completing "(typeOf \"Data.Cha" "(typeOf \"Data.Char."
    pure True

tabCompletesQuotedNamesAndTheEmptyList :: Property
tabCompletesQuotedNamesAndTheEmptyList = ioProperty $ withShell Nothing \shell0 -> do
    let completing text wanted = shellKeys (typedText text <> [pressedKey KTab []]) shell0 >>= awaitingText wanted
    _ <- completing "(docOf 'lengt" "(docOf 'length"
    _ <- completing "(docOf ''[" "(docOf ''[]"
    _ <- completing "(docOf [" "(docOf []"
    pure True

aHaskellResultHasEachLineAtTheSameColumn :: Property
aHaskellResultHasEachLineAtTheSameColumn = ioProperty $ withShell (Just Modes.history) \shell0 -> REPL.withProcessOutput shell0.repl do
    ran <- shellStatement "docOf \"Data.Maybe\"" shell0 >>= awaitingCells 1
    let columnOf word = listToMaybe [Text.length (fst (Text.breakOn word row)) | row <- shownText ran, word `Text.isInfixOf` row, not ("putStrLn" `Text.isInfixOf` row)]
    pure $ counterexample (Text.unpack (Text.unlines (shownText ran))) (columnOf "module Data.Maybe" === columnOf "-- | The Maybe type, and")

runningScript :: [String] -> (String -> IO a) -> IO a
runningScript body action = withSystemTempDirectory "terminal-cell" \directory -> do
    let path = directory </> "script.sh"
    writeFile path (unlines ("#!/bin/sh" : body))
    Files.setFileMode path 0o755
    action ("[sh'|" <> path <> "|]")

rowStyles :: Text -> Shell -> Maybe [Style]
rowStyles word shell = listToMaybe [[style | Glyph _ style <- row] | row <- shownGlyphs shell, word `Text.isInfixOf` Text.concat [cluster | Glyph cluster _ <- row]]

shownGlyphs :: Shell -> [[Glyph]]
shownGlyphs shell = (compose shellWidth shellHeight (Shell.view shellWidth shellHeight shell.model).layers).rows

aProgramOnTheTerminalRedrawsItsCellInPlace :: Property
aProgramOnTheTerminalRedrawsItsCellInPlace = ioProperty $ runningScript ["printf 'tick 1\\rtick 2\\rtick 3\\ndone\\n'"] \command -> withShell (Just Modes.history) \shell0 -> do
    ran <- shellStatement (command) shell0 >>= awaitingCells 1
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText ran))) (any ("tick 3" `Text.isInfixOf`) (shownText ran) && any ("done" `Text.isInfixOf`) (shownText ran))
            , counterexample "what was overwritten is gone" (not (any (\row -> "tick 1" `Text.isInfixOf` row || "tick 2" `Text.isInfixOf` row) (shownText ran)))
            ]

aProgramOnTheTerminalHasColours :: Property
aProgramOnTheTerminalHasColours = ioProperty $ runningScript ["printf '\\033[31mred\\033[0m \\033[1;38;2;1;2;3mtrue\\033[0m plain\\n'"] \command -> withShell (Just Modes.history) \shell0 -> do
    ran <- shellStatement (command) shell0 >>= awaitingCells 1
    let styleOfWord word = listToMaybe [style | row <- shownGlyphs ran, (i, Glyph _ style) <- zip [0 ..] row, Text.isPrefixOf word (Text.concat [cluster | Glyph cluster _ <- drop i row])]
    pure $
        conjoin
            [ counterexample "red is palette red" (fmap (.foreground) (styleOfWord "red") == Just (Just (Indexed 1)))
            , counterexample "true colour is true colour, and bold" (fmap (\style -> (style.foreground, style.bold)) (styleOfWord "true") == Just (Just (RGB 1 2 3), True))
            , counterexample "plain is plain" (fmap (.foreground) (styleOfWord "plain") == Just Nothing)
            ]

aTerminalCellIsShownSelectedLikeAnyWidget :: Property
aTerminalCellIsShownSelectedLikeAnyWidget = ioProperty $ runningScript ["printf 'tick\\n'"] \command -> withShell (Just Modes.history) \shell0 -> do
    ran <- shellStatement (command) shell0 >>= awaitingCells 1
    both <- shellStatement ("3 + 4") ran >>= awaitingCells 2
    let ctrlK = pressedKey (KChar 'k') [MCtrl]
        tickRow shell = listToMaybe [row | row <- shownGlyphs shell, "tick" `Text.isInfixOf` Text.concat [cluster | Glyph cluster _ <- row]]
    onCell <- shellKeys [pressedKey (KChar 'j') []] both
    onCommand <- shellKeys [ctrlK] onCell
    onOutput <- shellKeys [pressedKey (KChar 'j') []] onCommand
    let reversedIn shell = fmap (\row -> ([style.reversed | Glyph _ style <- take 2 row], [style.reversed | Glyph _ style <- drop 2 (take 6 row)])) (tickRow shell)
    pure $
        conjoin
            [ counterexample "on the cell, the output and its gutter" (reversedIn onCell === Just ([True, True], replicate 4 True))
            , counterexample "on the command, not the output" (reversedIn onCommand === Just ([False, False], replicate 4 False))
            , counterexample "on the output, the output but not its gutter" (reversedIn onOutput === Just ([False, False], replicate 4 True))
            ]

aTerminalIsDrawnFocusedOrNotLikeAnyWidget :: Property
aTerminalIsDrawnFocusedOrNotLikeAnyWidget = ioProperty $ runningScript ["echo ready", "read line"] \command -> withShell (Just Modes.history) \shell0 -> do
    started <- shellStatement command shell0 >>= awaitingText "ready"
    whole <- shellKeys [pressedKey (KChar 'j') [MCtrl]] started
    wholeUnderPrompt <- shellKeys (typedText "(") whole
    onCell <- shellKeys [pressedKey (KChar 'j') [MCtrl]] whole
    onCellUnderPrompt <- shellKeys (typedText "(") onCell
    let shades shell = fmap (\row -> (map shadeOfStyle (take 2 row), map shadeOfStyle (take 5 (drop 2 row)))) (rowStyles "ready" shell)
    pure $
        conjoin
            [ counterexample "the program entered: a bar, the rows its own" (shades started === Just ([Reversed, Unshaded], replicate 5 Unshaded))
            , counterexample "the widget selected: its rows in reverse, its mark as it is" (shades whole === Just ([Unshaded, Unshaded], replicate 5 Reversed))
            , counterexample "the widget selected, the minibuffer open: its rows shaded, not in reverse" (shades wholeUnderPrompt === Just ([Unshaded, Unshaded], replicate 5 Shaded))
            , counterexample "the cell selected: its mark and rows in reverse" (shades onCell === Just (replicate 2 Reversed, replicate 5 Reversed))
            , counterexample "the cell selected, the minibuffer open: its mark and rows shaded" (shades onCellUnderPrompt === Just (replicate 2 Shaded, replicate 5 Shaded))
            ]

rowsWith :: Text -> Shell -> Int
rowsWith text shell = length (filter (text `Text.isInfixOf`) (shownText shell))

aRunningTerminalIsCollapsedLikeAnyOutput :: Property
aRunningTerminalIsCollapsedLikeAnyOutput = ioProperty $ runningScript ["for i in 1 2 3 4 5 6 7 8; do echo line$i; done", "read line"] \command -> withShell (Just Modes.history) \shell0 -> REPL.withProcessOutput shell0.repl do
    printed <- shellStatement "putStr (unlines [\"line\" ++ show i | i <- [1 .. 8 :: Int]])" shell0 >>= awaitingCells 1
    started <- shellStatement command printed >>= awaiting "both open" ((== 2) . rowsWith "line8")
    collapsed <- shellKeys [pressedKey (KChar 'j') [MCtrl], pressedKey KEnter []] started
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText started))) (map (`rowsWith` started) ["more lines", "line3", "line8"] === [0, 2, 2])
            , counterexample ("Enter on the terminal's output collapses it\n" <> Text.unpack (Text.unlines (shownText collapsed))) (map (`rowsWith` collapsed) ["3 more lines", "line3", "line8"] === [1, 1, 2])
            ]

everyProgramOfAStatementShowsInItsCell :: Property
everyProgramOfAStatementShowsInItsCell = ioProperty $ runningScript ["echo first"] \one -> runningScript ["echo second"] \two -> withShell (Just Modes.history) \shell0 -> do
    ran <- shellStatement ((one <> " >> " <> two)) shell0 >>= awaitingCells 1
    pure $ counterexample (Text.unpack (Text.unlines (shownText ran))) (conjoin [any ("first" `Text.isInfixOf`) (shownText ran), any ("second" `Text.isInfixOf`) (shownText ran)])

anAlternateScreenProgramLeavesNoOutputRow :: Property
anAlternateScreenProgramLeavesNoOutputRow = ioProperty $ runningScript ["printf '\\033[?1049h\\033[Hscreen\\033[?1049l'"] \command -> withShell (Just Modes.history) \shell0 -> do
    ran <- shellStatement (command) shell0 >>= awaitingCells 1
    pure $ counterexample (Text.unpack (Text.unlines (shownText ran))) (not (any ("\9492" `Text.isInfixOf`) (shownText ran)))

aTerminalStatementEndsWhateverItPrints :: Property
aTerminalStatementEndsWhateverItPrints = conjoin [ioProperty (endsShowing body shown) | (body, shown) <- bodies]
  where
    bodies =
        [ ([], Nothing)
        , (["printf x"], Just "x")
        , (["for i in $(seq 1 60); do echo line$i; done"], Just "line1")
        , (["sleep 1"], Nothing)
        , (["sleep 1", "echo late"], Just "late")
        ]
    endsShowing body shown = runningScript body \command -> withShell (Just Modes.history) \shell0 -> do
        ran <- shellStatement command shell0 >>= awaitingCells 1
        pure $ counterexample (Text.unpack (Text.unlines (shownText ran))) (maybe True (\word -> rowsWith word ran >= 1) shown)

outputOfOnlyBlankLinesShowsNoOutputRow :: Property
outputOfOnlyBlankLinesShowsNoOutputRow = ioProperty $ withShell (Just Modes.history) \shell0 -> REPL.withProcessOutput shell0.repl do
    ran <- shellStatement ("putStrLn \"\"") shell0 >>= awaitingCells 1
    let marks shell = length (filter ("\9492" `Text.isInfixOf`) (shownText shell))
    pure $ counterexample (Text.unpack (Text.unlines (shownText ran))) (marks ran === 0)

runningACommandReopensTheMinibuffer :: Property
runningACommandReopensTheMinibuffer = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    ran <- shellKeys (typedText "(3 + 4)") shell0 >>= awaitingCells 1
    next <- shellKeys (typedText "5") ran
    let statusLine shell = take 1 (shownText shell)
    pure $ counterexample (Text.unpack (Text.unlines (shownText next))) (any ("(5" `Text.isPrefixOf`) (statusLine next))

enteringACellWithARunningTerminalSelectsLikeAnyCell :: Property
enteringACellWithARunningTerminalSelectsLikeAnyCell = ioProperty $ runningScript ["echo ready", "read line", "echo got:$line"] \command -> withShell (Just Modes.history) \shell0 -> do
    started <- shellStatement (command) shell0 >>= awaitingText "ready"
    onCell <- shellKeys [pressedKey (KChar 'j') [MCtrl], pressedKey (KChar 'j') [MCtrl]] started
    entered <- shellKeys [pressedKey (KChar 'k') [MCtrl]] onCell
    zzTyped <- shellKeys (typedText "zz") entered
    onOutput <- shellKeys [pressedKey (KChar 'j') []] entered
    reentered <- shellKeys [pressedKey (KChar 'k') [MCtrl]] onOutput
    typedInto <- shellKeys (typedText "b" <> [pressedKey KEnter []]) reentered >>= awaitingText "got:b"
    let readyRow shell = listToMaybe [row | row <- shownGlyphs shell, "ready" `Text.isInfixOf` Text.concat [cluster | Glyph cluster _ <- row]]
        barOn shell = fmap (\row -> [style.reversed | Glyph _ style <- take 1 row]) (readyRow shell)
        bodyOn shell = fmap (\row -> and [style.reversed | Glyph _ style <- take 5 (drop 2 row)]) (readyRow shell)
    pure $
        conjoin
            [ counterexample ("entering the cell selects its command, not the program: no bar\n" <> Text.unpack (Text.unlines (shownText entered))) (barOn entered === Just [False])
            , counterexample ("entering the cell selects its command, not the program: the body is not selected\n" <> Text.unpack (Text.unlines (shownText entered))) (bodyOn entered === Just False)
            , counterexample ("entering the cell selects its command, not the program: keys are not typed to it\n" <> Text.unpack (Text.unlines (shownText zzTyped))) (not (any ("zz" `Text.isInfixOf`) (shownText zzTyped)))
            , counterexample "the program is entered by Control and k on its widget" (barOn reentered === Just [True] .&&. any ("got:b" `Text.isInfixOf`) (shownText typedInto))
            ]

aRunningCellIsOpenWithPaddingUntilItIsCollapsed :: Property
aRunningCellIsOpenWithPaddingUntilItIsCollapsed = ioProperty $ runningScript ["echo ready", "read line"] \command -> withShell (Just Modes.history) \shell0 -> do
    started <- shellStatement (command) shell0 >>= awaitingText "ready"
    collapsed <- shellKeys [pressedKey (KChar 'j') [MCtrl], pressedKey (KChar 'j') [MCtrl], pressedKey KEnter []] started
    let commandAt shell = listToMaybe [i | (i, row) <- zip [0 :: Int ..] (shownText shell), "[sh'|" `Text.isInfixOf` row]
    pure $ counterexample (Text.unpack (Text.unlines (shownText started))) (commandAt started === Just 2) .&&. counterexample (Text.unpack (Text.unlines (shownText collapsed))) (commandAt collapsed === Just 1)

typedKeysGoToTheProgramOnTheTerminalUntilTheLeaveKey :: Property
typedKeysGoToTheProgramOnTheTerminalUntilTheLeaveKey = ioProperty $ runningScript ["echo ready", "read line", "echo got:$line", "read line", "echo then:$line"] \command -> withShell (Just Modes.history) \shell0 -> do
    started <- shellStatement (command) shell0 >>= awaitingText "ready"
    echoed <- shellKeys (typedText "a (b" <> [pressedKey KEnter []]) started >>= awaitingText "got:a (b"
    left <- shellKeys [pressedKey (KChar 'j') [MCtrl]] echoed
    opened <- shellKeys (typedText "(") left
    closed <- shellKeys [pressedKey (KChar 'c') [MCtrl]] opened
    finished <- shellKeys ([pressedKey (KChar 'k') [MCtrl]] <> typedText "xy" <> [pressedKey KEnter []]) closed >>= awaitingCells 1
    let barOn shell = [row | row <- shownGlyphs shell, Glyph _ style : _ <- [row], style.reversed, "got:" `Text.isInfixOf` Text.concat [cluster | Glyph cluster _ <- row]]
    pure $
        conjoin
            [ counterexample ("the gutter of the program being typed to is a bar ") (not (null (barOn echoed)))
            , counterexample "and is not once typing has left it" (null (barOn left))
            , counterexample (Text.unpack (Text.unlines (shownText echoed))) (any ("got:a (b" `Text.isInfixOf`) (shownText echoed))
            , counterexample "the status line is still the status line while typing to the program" (all (not . Text.isPrefixOf "(") (take 1 (shownText echoed)))
            , counterexample (Text.unpack (Text.unlines (shownText opened))) (any (Text.isPrefixOf "(") (take 1 (shownText opened)))
            , counterexample (Text.unpack (Text.unlines (shownText finished))) (any ("then:xy" `Text.isInfixOf`) (shownText finished))
            ]

aTerminalWidgetIsSelectedAsAWholeOrEnteredLikeAText :: Property
aTerminalWidgetIsSelectedAsAWholeOrEnteredLikeAText = ioProperty $ runningScript ["echo ready", "read line", "echo got:$line", "read line", "echo then:$line", "read line", "echo more:$line"] \command -> withShell (Just Modes.history) \shell0 -> do
    inside <- shellStatement (command) shell0 >>= awaitingText "ready"
    typedInside <- shellKeys (typedText "a" <> [pressedKey KEnter []]) inside >>= awaitingText "got:a"
    whole <- shellKeys [pressedKey (KChar 'j') [MCtrl]] typedInside
    ignoredWhole <- shellKeys (typedText "zz") whole
    copied <- shellKeys [pressedKey (KChar 'c') []] whole
    movedOn <- shellKeys [pressedKey (KChar 'k') []] whole
    reentered <- shellKeys [pressedKey (KChar 'k') [MCtrl]] whole
    typedAgain <- shellKeys (typedText "b" <> [pressedKey KEnter []]) reentered >>= awaitingText "then:b"
    passed <- shellKeys [pressedKey (KChar 'k') [MCtrl], pressedKey (KChar '\\') [MCtrl]] typedAgain >>= awaitingText "more:"
    let gotRow shell = listToMaybe [row | row <- shownGlyphs shell, "got:a" `Text.isInfixOf` Text.concat [cluster | Glyph cluster _ <- row]]
        barOn shell = fmap (\row -> [style.reversed | Glyph _ style <- take 1 row]) (gotRow shell)
        bodyOn shell = fmap (\row -> and [style.reversed | Glyph _ style <- take 5 (drop 2 row)]) (gotRow shell)
    pure $
        conjoin
            [ counterexample "inside: the gutter is a bar, the text is the program's" (barOn typedInside === Just [True] .&&. bodyOn typedInside === Just False)
            , counterexample "inside: Control and k and backslash stay inside" (any ("more:" `Text.isInfixOf`) (shownText passed))
            , counterexample "whole: no bar, the text selected like any widget" (barOn whole === Just [False] .&&. bodyOn whole === Just True)
            , counterexample ("whole: keys are not typed to the program\n" <> Text.unpack (Text.unlines (shownText ignoredWhole))) (not (any ("zz" `Text.isInfixOf`) (shownText ignoredWhole)))
            , counterexample ("whole: c copies the text\n" <> Text.unpack (Text.unlines (shownText copied))) (any ("chars copied" `Text.isInfixOf`) (shownText copied) && not (any ("0 chars copied" `Text.isInfixOf`) (shownText copied)))
            , counterexample "whole: motions move on" (bodyOn movedOn === Just False .&&. barOn movedOn === Just [False])
            , counterexample "entered again by Control and k" (barOn reentered === Just [True] .&&. bodyOn reentered === Just False)
            , counterexample ("entered again: typing reaches the program\n" <> Text.unpack (Text.unlines (shownText typedAgain))) (any ("then:b" `Text.isInfixOf`) (shownText typedAgain))
            ]

controlCInterruptsTheProgramNotTheShell :: Property
controlCInterruptsTheProgramNotTheShell = ioProperty $ runningScript ["echo ready", "sleep 30"] \command -> withShell (Just Modes.history) \shell0 -> do
    started <- shellStatement (command) shell0 >>= awaitingText "ready"
    interrupted <- shellKeys [pressedKey (KChar 'c') [MCtrl]] started >>= awaitingCells 1
    pure (counterexample (Text.unpack (Text.unlines (shownText interrupted))) (length (cellRows interrupted) == 1))

controlCAfterLeavingTheCellStillInterruptsTheProgram :: Property
controlCAfterLeavingTheCellStillInterruptsTheProgram = ioProperty $ runningScript ["echo ready", "sleep 30"] \command -> withShell (Just Modes.history) \shell0 -> do
    started <- shellStatement (command) shell0 >>= awaitingText "ready"
    interrupted <- shellKeys [pressedKey (KChar 'j') [MCtrl], pressedKey (KChar 'c') [MCtrl]] started >>= awaitingCells 1
    pure (counterexample (Text.unpack (Text.unlines (shownText interrupted))) (length (cellRows interrupted) == 1))

controlCOnASelectedTerminalCellStopsTheCommand :: Property
controlCOnASelectedTerminalCellStopsTheCommand = ioProperty $ runningScript ["trap '' INT", "echo ready", "while true; do sleep 0.1; done"] \command -> withShell (Just Modes.history) \shell0 -> do
    started <- shellStatement command shell0 >>= awaitingText "ready"
    left <- shellKeys [pressedKey (KChar 'j') [MCtrl]] started
    stopped <- shellKeys [pressedKey (KChar 'c') [MCtrl]] left >>= awaiting "the command has stopped" (\shell -> not (any running (cellRows shell)))
    pure (counterexample (Text.unpack (Text.unlines (shownText stopped))) (length (cellRows stopped) == 1))

controlCNeverEndsTheShell :: Property
controlCNeverEndsTheShell = ioProperty $ runningScript ["echo ready", "sleep 30"] \command -> withShell (Just Modes.history) \shell0 -> do
    let controlC = pressedKey (KChar 'c') [MCtrl]
    idle <- shellKeys (replicate 3 controlC) shell0
    ran <- shellStatement "(1 + 1)" idle >>= awaitingCells 1
    afterwards <- shellKeys (replicate 3 controlC) ran
    started <- shellStatement command afterwards >>= awaitingText "ready"
    interrupted <- shellKeys (replicate 3 controlC) started >>= awaitingCells 2
    left <- shellStatement command interrupted >>= awaiting "the second is ready" (\shell -> length (filter ("ready" `Text.isInfixOf`) (shownText shell)) == 2)
    cancelled <- shellKeys (pressedKey (KChar 'j') [MCtrl] : replicate 3 controlC) left >>= awaitingCells 3
    pure (counterexample (Text.unpack (Text.unlines (shownText cancelled))) (length (cellRows cancelled) == 3 && length (cellRows afterwards) == 1))

controlCOnACellThatIsNotRunningDoesNothing :: Property
controlCOnACellThatIsNotRunningDoesNothing = ioProperty $ runningScript ["echo ready", "sleep 30"] \command -> withShell (Just Modes.history) \shell0 -> do
    finished <- shellStatement "(1 + 1)" shell0 >>= awaitingCells 1
    started <- shellStatement command finished >>= awaitingText "ready"
    onFinished <- shellKeys [pressedKey (KChar 'j') [MCtrl], pressedKey (KChar 'j') []] started
    pressedOn <- shellKeys [pressedKey (KChar 'c') [MCtrl]] onFinished
    stillRunning <- shellKeys [pressedKey (KChar 'k') []] pressedOn
    cancelled <- shellKeys [pressedKey (KChar 'c') [MCtrl]] stillRunning >>= awaitingCells 2
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText pressedOn))) (any running (cellRows pressedOn))
            , counterexample (Text.unpack (Text.unlines (shownText cancelled))) (not (any running (cellRows cancelled)))
            ]

closingTheWindowStopsWhatRunsInIt :: Property
closingTheWindowStopsWhatRunsInIt = conjoin [ioProperty (closedWith quoter) | quoter <- ["sh'", "sh"]]
  where
    closedWith quoter = withSystemTempDirectory "closing-window" \scratch -> do
        let script = scratch </> "script.sh"
            pidFile = scratch </> "pid"
            untilStarted = Directory.doesFileExist pidFile >>= \exists -> unless exists (threadDelay 10_000 >> untilStarted)
        writeFile script (unlines ["#!/bin/sh", "echo $$ > " <> pidFile <> ".new", "mv " <> pidFile <> ".new " <> pidFile, "sleep 30"])
        Files.setFileMode script 0o755
        withShell (Just Modes.history) \shell0 -> do
            (link, _, _, _) <- fakeTerminal scratch []
            closed <- newTVarIO False
            REPL.inSession shell0.repl (Scope.keep link{closing = readTVar closed >>= STM.check})
            started <- shellStatement ("[" <> quoter <> "|" <> script <> "|]") shell0
            pid <- timeout 10_000_000 untilStarted >>= maybe (fail "the script didn't start") (\() -> takeWhile isDigit <$> readFile pidFile)
            atomically (STM.writeTVar closed True)
            ended <- awaiting "the statement has ended" (not . any running . cellRows) started
            remains <- Directory.doesDirectoryExist ("/proc" </> pid)
            pure (counterexample (Text.unpack (Text.unlines (shownText ended))) (not remains))

overlappingCommandsKeepTheirOwnOutput :: Property
overlappingCommandsKeepTheirOwnOutput = ioProperty $ withSystemTempDirectory "overlapping" \scratch -> do
    let slow = scratch </> "slow.sh"
        fast = scratch </> "quick.sh"
        flag = scratch </> "flag"
    writeFile slow (unlines ["#!/bin/sh", "echo first-output", "while [ ! -e " <> flag <> " ]; do sleep 0.05; done"])
    writeFile fast (unlines ["#!/bin/sh", "echo second-output"])
    mapM_ (\script -> Files.setFileMode script 0o755) [slow, fast]
    withShell (Just Modes.history) \shell0 -> do
        first <- shellStatement ("[sh|" <> slow <> "|]") shell0 >>= awaiting "a spinner" (any running . cellRows)
        second <- shellStatement ("[sh'|" <> fast <> "|]") first >>= awaiting "the second has ended" (\shell -> any ("second-output" `Text.isInfixOf`) (shownText shell) && length (filter running (cellRows shell)) == 1)
        writeFile flag ""
        released <- awaitingCells 2 second
        pure $
            conjoin
                [ counterexample (Text.unpack (Text.unlines (shownText second))) (not (any ("second-output" `Text.isInfixOf`) (takeWhile (not . ("sh'|" `Text.isInfixOf`)) (dropWhile (not . ("sh|" `Text.isInfixOf`)) (shownText second)))))
                , counterexample (Text.unpack (Text.unlines (shownText released))) (any ("second-output" `Text.isInfixOf`) (shownText released))
                ]

aProgramOnTheAlternateScreenHasTheWholeWindow :: Property
aProgramOnTheAlternateScreenHasTheWholeWindow = ioProperty $ runningScript ["echo main-screen", "printf '\\033[?1049h\\033[2J\\033[HALT SCREEN'", "read line", "printf '\\033[?1049l'", "echo back:$line"] \command -> withShell (Just Modes.history) \shell0 -> do
    started <- shellStatement (command) shell0 >>= awaitingText "ALT SCREEN"
    returned <- shellKeys (typedText "hi" <> [pressedKey KEnter []]) started >>= awaitingCells 1
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText started))) (take 1 (shownText started) == ["ALT SCREEN"] && not (any ("main-screen" `Text.isInfixOf`) (shownText started)))
            , counterexample (Text.unpack (Text.unlines (shownText returned))) (any (" N " `Text.isInfixOf`) (take 1 (shownText returned)) && any ("main-screen" `Text.isInfixOf`) (shownText returned) && any ("back:hi" `Text.isInfixOf`) (shownText returned))
            ]

theCursorOfAProgramOnTheTerminalIsTheProgramsOwn :: Property
theCursorOfAProgramOnTheTerminalIsTheProgramsOwn = ioProperty $ runningScript ["printf '\\033[?1049h\\033[2J\\033[H\\033[1 qALT'", "read line", "printf '\\033[?1049l\\033[3 qmain'", "read line"] \command -> withShell (Just Modes.history) \shell0 -> do
    alternate <- shellStatement (command) shell0 >>= awaitingText "ALT"
    main' <- shellKeys [pressedKey KEnter []] alternate >>= awaitingText "main"
    ended <- shellKeys [pressedKey KEnter []] main' >>= awaitingCells 1
    let lookOf shell = (Shell.view shellWidth shellHeight shell.model).cursorLook
    pure $
        conjoin
            [ counterexample "steady block on the alternate screen" (lookOf alternate === CursorLook Block False)
            , counterexample "steady underline in the cell" (lookOf main' === CursorLook Underline False)
            , counterexample "a thin bar when it has ended" (lookOf ended === thinCursor)
            ]

theTerminalIsToldTheShapeOfTheCursor :: Property
theTerminalIsToldTheShapeOfTheCursor = conjoin [counterexample (show observed) (sequence' `ByteString.isInfixOf` observed) | (look, sequence') <- looks, let { observed = output look }] .&&. counterexample "a change of look alone is drawn" (isJust (transition Palette256 (Just screen) (Just (0, 0)) thinCursor screen (Just (0, 0)) (CursorLook Block False)))
  where
    looks = [(CursorLook Block True, "\ESC[1 q"), (CursorLook Block False, "\ESC[2 q"), (CursorLook Underline True, "\ESC[3 q"), (CursorLook Underline False, "\ESC[4 q"), (CursorLook Bar True, "\ESC[5 q"), (CursorLook Bar False, "\ESC[6 q")]
    screen = compose 4 1 [Layer (Rectangle 0 0 4 1) [[Span plainStyle "abcd"]]]
    output look = maybe "" (LazyByteString.toStrict . toLazyByteString) (transition Palette256 (Just screen) Nothing thinCursor screen (Just (0, 0)) look)

theProgramOnTheTerminalIsToldTheSizeOfTheWindow :: Property
theProgramOnTheTerminalIsToldTheSizeOfTheWindow = ioProperty $ runningScript ["trap 'echo size:$(stty size)' WINCH", "echo size:$(stty size)", "while :; do sleep 0.1; done"] \command -> withShell (Just Modes.history) \shell0 -> do
    started <- shellStatement (command) shell0 >>= awaitingText "size:24 78"
    resized <- shellKeys [Terminal.Resize 100 30] started >>= awaitingText "size:30 98"
    _ <- shellKeys [pressedKey (KChar 'c') [MCtrl]] resized >>= awaitingCells 1
    pure (counterexample (Text.unpack (Text.unlines (shownText resized))) True)

aFinishedTerminalOpensAndCollapsesLikeAnyOutput :: Property
aFinishedTerminalOpensAndCollapsesLikeAnyOutput = ioProperty $ runningScript ["seq 1 100"] \command -> withShell (Just Modes.history) \shell0 -> do
    opened <- shellStatement (command) shell0 >>= awaitingCells 1
    outputCollapsed <- shellKeys [pressedKey (KChar 'k') [MCtrl], pressedKey (KChar 'j') [], pressedKey KEnter []] opened
    outputOpened <- shellKeys [pressedKey KEnter []] outputCollapsed
    cellCollapsed <- shellKeys [pressedKey (KChar 'j') [MCtrl], pressedKey KEnter []] outputOpened
    let has line shell = line `elem` map (Text.strip . Text.dropWhile (`elem` ("│├└ " :: String))) (shownText shell)
        summarised shell = has "100 lines" shell && not (has "1" shell) && not (has "100" shell)
        whole shell = has "1" shell && has "20" shell && not (has "100 lines" shell)
    pure $
        conjoin
            [ counterexample ("open, with the lines that scrolled off\n" <> Text.unpack (Text.unlines (shownText opened))) (whole opened)
            , counterexample ("Enter on the output collapses it to its summary\n" <> Text.unpack (Text.unlines (shownText outputCollapsed))) (summarised outputCollapsed)
            , counterexample ("and opens it\n" <> Text.unpack (Text.unlines (shownText outputOpened))) (whole outputOpened)
            , counterexample ("Enter on the cell collapses it\n" <> Text.unpack (Text.unlines (shownText cellCollapsed))) (summarised cellCollapsed)
            ]

aFinishedTerminalIsTextToMoveInAndCopyFrom :: Property
aFinishedTerminalIsTextToMoveInAndCopyFrom = ioProperty $ runningScript ["seq 1 100"] \command -> withShell (Just Modes.history) \shell0 -> do
    finished <- shellStatement command shell0 >>= awaitingCells 1
    entered <- shellKeys [pressedKey (KChar 'k') [MCtrl], pressedKey (KChar 'j') [], pressedKey (KChar 'k') [MCtrl]] finished
    moved <- shellKeys [pressedKey (KChar 'e') []] entered
    let marks shell = [inReverse | (rowText, inReverse) <- shownRows shell, Text.strip (Text.dropWhile (`elem` ("\9492 " :: String)) rowText) `elem` ["1", "2"]]
    pure $ counterexample (Text.unpack (Text.unlines (shownText moved))) (map marks [entered, moved] === [[True, False], [True, True]])

anOpenRunningTerminalShowsAllItsRows :: Property
anOpenRunningTerminalShowsAllItsRows = ioProperty $ runningScript ["for i in 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30; do echo line$i; done", "read line"] \command -> withShell (Just Modes.history) \shell0 -> do
    started <- shellStatement command shell0 >>= awaiting "line30" (any ("line30" `Text.isInfixOf`) . shownText)
    let rowsOf shell = length (filter ("line" `Text.isPrefixOf`) (map Text.strip (shownText shell)))
    pure $ counterexample (Text.unpack (Text.unlines (shownText started))) (rowsOf started >= shellHeight - 3)

aBindingTakesTheKeysOfItsModeOnly :: Property
aBindingTakesTheKeysOfItsModeOnly = ioProperty $ withModes (countingPage : Modes.defaults) (Monad.bind Insert "<C-n>" (Monad.insert "N") >> Monad.bind Normal "<C-n>" (Monad.openPage countingPage.name) >> Monad.bind Normal "(" Monad.openPrompt) \shell0 -> do
    normal <- shellKeys [pressedKey (KChar 'n') [MCtrl]] shell0
    typing <- shellKeys [pressedKey (KChar '(') [], pressedKey (KChar 'n') [MCtrl]] shell0
    leftTyping <- shellKeys [pressedKey KEsc [], pressedKey (KChar 'n') [MCtrl]] typing
    let opened shell = any ("statements:" `Text.isInfixOf`) (shownText shell)
        statusRow shell = Text.take 20 (Text.concat (take 1 (shownText shell)))
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText normal))) (opened normal)
            , counterexample (Text.unpack (Text.unlines (shownText typing))) (not (opened typing) && "(N" `Text.isPrefixOf` statusRow typing)
            , counterexample (Text.unpack (Text.unlines (shownText leftTyping))) (not (opened leftTyping) && "(N" `Text.isPrefixOf` statusRow leftTyping && not ("(NN" `Text.isPrefixOf` statusRow leftTyping))
            ]

aBindingOfTheUserReplacesOneOfTheDefaults :: Property
aBindingOfTheUserReplacesOneOfTheDefaults = ioProperty do
    defaulted <- withShell Nothing \shell0 -> do
        ran <- shellStatement ("3 + 4") shell0 >>= awaitingText "╭"
        shellKeys (leaderKeys 'c') ran
    replaced <- withModes Modes.defaults (Modes.bindings >> Monad.bind Normal "<Spc>c" (Monad.openPage Modes.history.name)) \shell0 -> do
        ran <- shellStatement ("3 + 4") shell0 >>= awaitingText "╭"
        shellKeys (leaderKeys 'c') ran
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText defaulted))) (null (cellRows defaulted) && any ("╭" `Text.isInfixOf`) (shownText defaulted))
            , counterexample (Text.unpack (Text.unlines (shownText replaced))) (cellCommands (cellRows replaced) == ["(3 + 4)"])
            ]

aBindingCanGiveEveryPageAnEvent :: Property
aBindingCanGiveEveryPageAnEvent = ioProperty $ withModes (countingPage : Modes.defaults) (Monad.bind Normal "p" (Monad.post (toDyn (5 :: Int)))) \shell0 -> do
    posted' <- shellKeys [pressedKey (KChar 'p') []] shell0
    reloaded <- shellStep (Terminal.Custom Shell.Reconfigure) posted'.model >>= \model -> pure posted'{model}
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText posted'))) (any ("posted 5" `Text.isInfixOf`) (shownText posted'))
            , counterexample (Text.unpack (Text.unlines (shownText reloaded))) (any ("reloaded" `Text.isInfixOf`) (shownText reloaded))
            ]

shiftedKeysWithoutAShiftedMeaningActUnshifted :: Property
shiftedKeysWithoutAShiftedMeaningActUnshifted = ioProperty do
    let configuration = Monad.bind Normal "(" Monad.openPrompt >> Monad.bind Insert "<BS>" (Monad.insert "B") >> Monad.bind Insert "<S-Del>" (Monad.insert "D")
        shift key = pressedKey key [MShift]
    withModes Modes.defaults (Modes.bindings >> Monad.openPage Modes.history.name) \shell0 -> do
        written <- shellKeys (typedText "(ab" <> [shift (KChar ' ')] <> typedText "cd" <> [shift KBS]) shell0
        bound <- withModes Modes.defaults configuration \other0 -> shellKeys (typedText "(a" <> [shift KBS, shift KDel]) other0
        entered <- shellKeys (typedText "(a" <> [shift KEnter] <> typedText "b") shell0
        plainly <- shellKeys (typedText "(a" <> [pressedKey KEnter []] <> typedText "b") shell0
        let statusRow = Text.concat . take 1 . shownText
        pure $
            conjoin
                [ counterexample (Text.unpack (statusRow written)) ("(ab c " `Text.isPrefixOf` statusRow written)
                , counterexample (Text.unpack (statusRow bound)) ("(aBD" `Text.isPrefixOf` statusRow bound)
                , shownText entered === shownText plainly
                ]

aModalPageHearsShift :: Property
aModalPageHearsShift = ioProperty $ withModes (modalPage : Modes.defaults) (Monad.openPage modalPage.name) \shell0 -> do
    heardShift <- shellKeys [pressedKey KBS [MShift]] shell0
    pure $ counterexample (Text.unpack (Text.unlines (shownText heardShift))) (any ("[MShift]" `Text.isInfixOf`) (shownText heardShift))
  where
    modalPage = Page.Page{Page.name = "modal", Page.load = \_ -> pure modal}
    modal =
        Page.Instance
            { Page.open = \_ _ -> pure modal
            , Page.handle = \_ _ input -> pure case input of
                Terminal.Key _ modifiers -> (modal, [Page.Say (Text.pack (show modifiers))])
                _ -> (modal, [])
            , Page.drawn = \_ _ _ -> Page.Drawn [] [] Nothing thinCursor Nothing []
            , Page.window = Nothing
            , Page.place = Nothing
            , Page.meters = ""
            , Page.modal = True
            , Page.quiet = False
            }

theStatusLineShowsSpaceAsSpc :: Property
theStatusLineShowsSpaceAsSpc = ioProperty $ withShell Nothing \shell0 -> do
    waiting <- shellKeys (typedText " ") shell0
    done <- shellKeys (typedText " h") shell0
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText waiting))) (any ("<Spc>" `Text.isInfixOf`) (take 1 (shownText waiting)) && not (any ("SPC" `Text.isInfixOf`) (take 1 (shownText waiting))))
            , counterexample (Text.unpack (Text.unlines (shownText done))) (not (any ("<Spc>" `Text.isInfixOf`) (take 1 (shownText done))))
            ]

theGenerationAProgramBuildsForNixHasItsSearchIndexAndOneBuiltAsTheFileChangesDoesNot :: Property
theGenerationAProgramBuildsForNixHasItsSearchIndexAndOneBuiltAsTheFileChangesDoesNot = ioProperty $ withSystemTempDirectory "store" \store -> do
    let source = Text.pack "module RC where\nanswer = 42\n"
        built name builder = builder (store </> name) source >>= either (fail . Text.unpack . REPLFailure.render) pure
    indexed <- built "indexed" Config.buildIndexedRC
    plain <- built "plain" Config.buildRC
    (,) <$> Directory.doesFileExist (searchIndexFile indexed) <*> Directory.doesFileExist (searchIndexFile plain) <&> (=== (True, False))

theGenerationTheEnvironmentNamesIsLoadedOnlyForTheModuleItWasBuiltFrom :: Property
theGenerationTheEnvironmentNamesIsLoadedOnlyForTheModuleItWasBuiltFrom = ioProperty $ withSystemTempDirectory "config" \directory -> withSystemTempDirectory "state" \state -> withSystemTempDirectory "store" \store -> do
    oldConfig <- lookupEnv "XDG_CONFIG_HOME"
    oldState <- lookupEnv "XDG_STATE_HOME"
    setEnv "XDG_CONFIG_HOME" directory
    setEnv "XDG_STATE_HOME" state
    Directory.createDirectory (directory </> "hekhal")
    let rc = directory </> "hekhal" </> "rc.hs"
        source = "module RC where\nanswer = 42\n"
        loadedWith text = do
            writeFile rc text
            repl <- REPL.newREPL REPL.ioConfiguration
            reported <- newIORef []
            loaded <- (Config.locations Nothing >>= \place -> Config.loadRC place (\line -> modifyIORef reported (line :)) repl)
            announced <- any ("building " `Text.isPrefixOf`) <$> readIORef reported
            pure (either (Left . REPLFailure.render) Right loaded, announced)
    generation <- Config.buildRC store (Text.pack source) >>= either (fail . Text.unpack . REPLFailure.render) pure
    setEnv "HEKHAL_GENERATION" generation.directory
    same <- loadedWith source
    other <- loadedWith "module RC where\nanswer = 43\n"
    unsetEnv "HEKHAL_GENERATION"
    maybe (pure ()) (setEnv "XDG_CONFIG_HOME") oldConfig
    maybe (pure ()) (setEnv "XDG_STATE_HOME") oldState
    pure (same === (Right (), False) .&&. other === (Right (), True))

aGenerationBuiltForTheModuleReplacesTheOnesBeforeInTheStore :: Property
aGenerationBuiltForTheModuleReplacesTheOnesBeforeInTheStore = ioProperty $ withSystemTempDirectory "config" \directory -> withSystemTempDirectory "state" \state -> do
    oldConfig <- lookupEnv "XDG_CONFIG_HOME"
    oldState <- lookupEnv "XDG_STATE_HOME"
    setEnv "XDG_CONFIG_HOME" directory
    setEnv "XDG_STATE_HOME" state
    Directory.createDirectory (directory </> "hekhal")
    let store = state </> "hekhal" </> "generations"
        loaded answer = do
            writeFile (directory </> "hekhal" </> "rc.hs") ("module RC where\nanswer = " <> answer <> "\n")
            repl <- REPL.newREPL REPL.ioConfiguration
            outcome <- Config.locations Nothing >>= \place -> Config.loadRC place (\_ -> pure ()) repl
            names <- Directory.listDirectory store
            pure (either (Left . REPLFailure.render) Right outcome, names)
    Directory.createDirectoryIfMissing True (store </> "999999999-ended")
    Directory.createDirectoryIfMissing True (store </> "notes")
    (first, firstNames) <- loaded "42"
    (second, secondNames) <- loaded "43"
    maybe (pure ()) (setEnv "XDG_CONFIG_HOME") oldConfig
    maybe (pure ()) (setEnv "XDG_STATE_HOME") oldState
    let builtOnes names = [name | name <- names, name /= "notes"]
    pure (conjoin [first === Right (), second === Right (), ("notes" `elem` secondNames) === True, length (builtOnes firstNames) === 1, length (builtOnes secondNames) === 1, builtOnes firstNames =/= builtOnes secondNames])

anRCModuleWithoutMainBindsNothing :: Property
anRCModuleWithoutMainBindsNothing = ioProperty $ withSystemTempDirectory "config" \directory -> withSystemTempDirectory "state" \state -> do
    oldConfig <- lookupEnv "XDG_CONFIG_HOME"
    oldState <- lookupEnv "XDG_STATE_HOME"
    setEnv "XDG_CONFIG_HOME" directory
    setEnv "XDG_STATE_HOME" state
    Directory.createDirectory (directory </> "hekhal")
    writeFile (directory </> "hekhal" </> "rc.hs") "module RC where\nanswer = 42\n"
    repl <- REPL.newREPL REPL.ioConfiguration
    loaded <- (Config.locations Nothing >>= \place -> Config.loadRC place (\_ -> pure ()) repl)
    entry <- Config.rcMain repl
    maybe (pure ()) (setEnv "XDG_CONFIG_HOME") oldConfig
    maybe (pure ()) (setEnv "XDG_STATE_HOME") oldState
    pure (either (Left . REPLFailure.render) Right loaded === Right () .&&. either Left (Right . isJust) entry === Right False)

aProgramOnTheAlternateScreenIsPassedThroughToTheTerminal :: Property
aProgramOnTheAlternateScreenIsPassedThroughToTheTerminal = ioProperty $ withSystemTempDirectory "passthrough-state" \state -> runningScript ["printf '\\033[?1049h\\033[2J\\033[HALT SCREEN'", "read line", "printf '\\033]2;raw-title\\007\\033[?1049l'", "echo back:$line"] \command -> do
    setEnv "HEKHAL_STATE_HOME" state
    repl <- REPL.newREPL REPL.ioConfiguration
    (link, type', awaitShown, shownSoFar) <- fakeTerminal "/a" []
    outcome <- newEmptyMVar
    _ <- forkIO do
        typedStatement <- awaitShown "\ESC[?25l"
        type' (Bytes (ByteString.pack (map (fromIntegral . fromEnum) ("(" <> command <> ")"))))
        onAlternate <- awaitShown "ALT SCREEN"
        type' (Bytes "x\r")
        raw <- awaitShown "\ESC]2;raw-title\a"
        restored <- awaitShown "\ESC[?1002l"
        back <- awaitShown "back:x"
        written <- shownSoFar
        putMVar outcome (counterexample (show (typedStatement, onAlternate, raw, restored, back, written)) (and [typedStatement, onAlternate, raw, restored, back]))
        type' Hangup
    REPL.inSession repl (Scope.keep link)
    Terminal.runOn link Shell.view Shell.update (\capabilities post -> Shell.start Modes.defaults (Modes.bindings >> Monad.openPage Modes.history.name) capabilities repl post)
    takeMVar outcome

aProgramsRowAsWideAsItsTerminalIsOneRowOfItsCell :: Property
aProgramsRowAsWideAsItsTerminalIsOneRowOfItsCell = ioProperty $ runningScript ["printf '%078d\\n' 0", "printf '\\033[?25lTrack 1 / 3\\r\\nA: song (1%%)'", "printf '\\033[1K\\r\\033[A\\033[KTrack 1 / 3\\r\\nA: song (2%%)'", "printf '\\033[?25h\\r\\n'"] \command -> withShell (Just Modes.history) \shell0 -> do
    opened <- shellStatement (command) shell0 >>= awaitingCells 1
    collapsed <- shellKeys [pressedKey KEnter []] opened
    let count text shell = length (filter (text `Text.isInfixOf`) (shownText shell))
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText collapsed))) (count "3 lines" collapsed === 1)
            , counterexample (Text.unpack (Text.unlines (shownText opened))) (count "Track 1 / 3" opened === 1 .&&. count "A: song (2%)" opened === 1 .&&. count "A: song (1%)" opened === 0)
            ]

printedProgressOverwritesItselfAndEndsWithoutABlankLine :: Property
printedProgressOverwritesItselfAndEndsWithoutABlankLine = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    first <- shellStatement ("Replumb.Internal.Session.emit Replumb.Internal.Session.Standard \"older\\n\"") shell0 >>= awaitingCells 1
    second <- shellStatement ("mapM_ (\\i -> Replumb.Internal.Session.emit Replumb.Internal.Session.Standard (Data.String.fromString (\"Counting objects: \" ++ show i ++ \"%\\r\"))) [1 .. 3000 :: Int] >> Replumb.Internal.Session.emit Replumb.Internal.Session.Standard \"Counting objects: 100%, done.\\n\"") first >>= awaitingCells 2
    let rows = shownText second
        counting = [row | row <- rows, "Counting" `Text.isInfixOf` row]
        belowIt = drop 1 (dropWhile (not . ("Counting" `Text.isInfixOf`)) rows)
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines rows)) (map (Text.strip . Text.dropWhile (`elem` ("├└│ " :: String))) counting === ["Counting objects: 100%, done."])
            , counterexample "only the open cell's padding is below the output: then the next cell's command follows" (map Text.null (take 1 belowIt) == [True] && all ("(" `Text.isPrefixOf`) (take 1 (drop 1 belowIt)))
            ]

printedColoursAreDrawn :: Property
printedColoursAreDrawn = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    ran <- shellStatement ("Replumb.Internal.Session.emit Replumb.Internal.Session.Standard \"\\ESC[31mred\\ESC[0m plain \\ESC[1;38;2;1;2;3mtrue\\ESC[0m\\n\"") shell0 >>= awaitingCells 1
    let styleOfWord word = listToMaybe [style | row <- shownGlyphs ran, (i, Glyph _ style) <- zip [0 ..] row, Text.isPrefixOf word (Text.concat [cluster | Glyph cluster _ <- drop i row])]
    pure $
        conjoin
            [ counterexample (Text.unpack (Text.unlines (shownText ran))) (any ("red plain true" `Text.isInfixOf`) (shownText ran))
            , counterexample "red is palette red" (fmap (.foreground) (styleOfWord "red") === Just (Just (Indexed 1)))
            , counterexample "plain is plain" (fmap (.foreground) (styleOfWord "plain") === Just Nothing)
            , counterexample "true colour and bold" (fmap (\style -> (style.foreground, style.bold)) (styleOfWord "true") === Just (Just (RGB 1 2 3), True))
            ]

aStatementThatPrintsNothingHasNoOutputWidget :: Property
aStatementThatPrintsNothingHasNoOutputWidget = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    ran <- shellStatement ("import Data.Char") shell0 >>= awaitingCells 1
    pure (counterexample (Text.unpack (Text.unlines (shownText ran))) (not (any (any (`elem` ("\9492\9500" :: String)) . Text.unpack . Text.take 1) (shownText ran))))

aCharacterSplitBetweenTwoChunksOfOutputIsOneCharacter :: Property
aCharacterSplitBetweenTwoChunksOfOutputIsOneCharacter = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    ran <- shellStatement ("Replumb.Internal.Session.emit Replumb.Internal.Session.Standard \"a\\226\\130\" >> Replumb.Internal.Session.emit Replumb.Internal.Session.Standard \"\\172b\\n\"") shell0 >>= awaitingCells 1
    pure (counterexample (Text.unpack (Text.unlines (shownText ran))) (any ("a\8364b" `Text.isInfixOf`) (shownText ran)))

aStreamIsWhatATerminalWithNoScreenShows :: Property
aStreamIsWhatATerminalWithNoScreenShows =
    conjoin
        [ shown ["a\rb"] === "b"
        , shown ["abc\rx"] === "xbc"
        , shown ["abc\r\ESC[Kx"] === "x"
        , shown ["abc\ESC[1Kx", "\n"] === "   x\n"
        , shown ["one\ntwo\n"] === "one\ntwo\n"
        , shown ["a\tb\bc"] === "a       c"
        , shown ["\ESC]0;title\BELtext\ESC(B"] === "text"
        , counterexample "an escape sequence cut in two by the chunks" (shown ["\ESC[3", "1mred\ESC", "[0m"] === shown ["\ESC[31mred\ESC[0m"])
        , counterexample "what is rendered reads back as it was" (fst (Stream.lineOf (shown ["\ESC[1;31mhot\ESC[0m cold \ESC[38;5;200mpink"])) === "hot cold pink")
        , counterexample "styles by column" (map (snd (Stream.lineOf (shown ["\ESC[31ma\ESC[44mb\ESC[0mc"]))) [0, 1, 2] === [plainStyle{foreground = Just (Indexed 1)}, plainStyle{foreground = Just (Indexed 1), background = Just (Indexed 4)}, plainStyle])
        ]
  where
    shown chunks = Stream.render (foldl (flip Stream.write) Stream.empty chunks)

aStatementThatPrintsALotEndsAndShowsItsStart :: Property
aStatementThatPrintsALotEndsAndShowsItsStart = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    ran <- shellStatement "mapM_ (\\n -> Replumb.Internal.Session.emit Replumb.Internal.Session.Standard (Data.String.fromString (unlines (map show [n * 1000 + 1 .. n * 1000 + 1000])))) [0 .. 99 :: Int]" shell0 >>= awaitingCells 1
    pure (counterexample (Text.unpack (Text.unlines (shownText ran))) (any ("└ 1" `Text.isInfixOf`) (shownText ran)))

aStatementPrintsOnWhileTheWindowDraws :: Property
aStatementPrintsOnWhileTheWindowDraws = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    done <- newEmptyMVar :: IO (MVar ())
    _ <- REPL.bind shell0.repl "done" done
    _ <- REPL.execStatement shell0.repl (\_ -> REPL.Runner id) mempty STM.retry (Code.plain "import Control.Concurrent.MVar")
    begun <- shellStatement "mapM_ (\\n -> Replumb.Internal.Session.emit Replumb.Internal.Session.Standard (Data.String.fromString (show n <> \"\\n\"))) [1 .. 300 :: Int] >> putMVar done ()" shell0
    printed <- timeout 20_000_000 (takeMVar done)
    ran <- if isJust printed then shellKeys (replicate 40 (pressedKey (KChar 'f') [MCtrl])) =<< awaitingCells 1 begun else pure begun
    pure (counterexample "it waited for the window" (isJust printed) .&&. counterexample (Text.unpack (Text.unlines (shownText ran))) (any ("300" `Text.isInfixOf`) (shownText ran)))

-- | The process's standard output is one handle, which a statement holds while it writes.
aStatementStoppedWhilePrintingLeavesTheOthersTheirOutput :: Property
aStatementStoppedWhilePrintingLeavesTheOthersTheirOutput = ioProperty $ withShell (Just Modes.history) \shell0 -> REPL.withProcessOutput shell0.repl do
    done <- newEmptyMVar :: IO (MVar ())
    _ <- REPL.bind shell0.repl "done" done
    _ <- REPL.execStatement shell0.repl (\_ -> REPL.Runner id) mempty STM.retry (Code.plain "import Control.Concurrent.MVar")
    printing <- shellStatement "mapM_ print [1 :: Int ..]" shell0
    threadDelay 2_000_000
    stopped <- shellKeys [pressedKey (KChar 'c') [MCtrl]] printing
    _ <- shellStatement "print 1 >> putMVar done ()" stopped
    counterexample "the second statement could not print" . isJust <$> timeout 20_000_000 (takeMVar done)

aNameTooLongForTheStatusLineIsCutWithAnEllipsis :: Property
aNameTooLongForTheStatusLineIsCutWithAnEllipsis =
    counterexample (show shown) ("a-very-long-agent…" `Text.isInfixOf` shown)
  where
    shown = Text.concat [text | Span _ text <- StatusLine.statusRow 55 StatusLine.Parts{StatusLine.path = ["a-very-long-agent-name"], StatusLine.meters = "", StatusLine.mode = "N", StatusLine.showcmd = "", StatusLine.scroll = "Top"}]

aStreamKeepsTheFirstAndLastLinesOfWhatItIsWritten :: Property
aStreamKeepsTheFirstAndLastLinesOfWhatItIsWritten =
    conjoin
        [ counterexample "lines" (take 2 renderedLines === ["line 1", "line 2"] .&&. take 2 (drop 1000 renderedLines) === ["\ESC[0;2m… 4000 lines left out …", "line 5001"] .&&. last renderedLines === "")
        , counterexample "line count" (length renderedLines === 2002)
        , counterexample "a long line" (Text.length (Stream.render (Stream.write (Text.replicate 100000 "x") Stream.empty)) === 10000)
        ]
  where
    renderedLines = Text.lines (Stream.render (foldl (\stream n -> Stream.write ("line " <> Text.pack (show n) <> "\n") stream) Stream.empty [1 .. 6000 :: Int])) <> [""]

aStatementOfAnotherWindowIsNotACellOfThisOne :: Property
aStatementOfAnotherWindowIsNotACellOfThisOne = ioProperty $ withSystemTempDirectory "shell-state" \state -> do
    let aWindow = withModesIn state Modes.defaults (Modes.bindings >> Monad.openPage Modes.history.name)
    aWindow \first -> aWindow \second -> do
        first1 <- shellStatement ("3 + 4") first >>= awaitingCells 1
        second1 <- shellStatement ("5 + 6") second >>= awaitingCells 1
        pure $
            conjoin
                [ counterexample (Text.unpack (Text.unlines (shownText first1))) (cellCommands (cellRows first1) == ["(3 + 4)"])
                , counterexample (Text.unpack (Text.unlines (shownText second1))) (cellCommands (cellRows second1) == ["(5 + 6)"])
                ]

theMinibufferRecallsWhatAnotherWindowRan :: Property
theMinibufferRecallsWhatAnotherWindowRan = ioProperty $ withSystemTempDirectory "shell-state" \state -> do
    let aWindow = withModesIn state Modes.defaults (Modes.bindings >> Monad.openPage Modes.history.name)
    aWindow \first -> aWindow \second -> do
        _ <- shellStatement ("3 + 4") first >>= awaitingCells 1
        recalled <- shellKeys (typedText "(" <> [pressedKey KUp []]) second
        pure (counterexample (Text.unpack (Text.unlines (shownText recalled))) (any ("(3 + 4" `Text.isInfixOf`) (take 3 (shownText recalled))))

chdirPreviewsGoAsDeepAsTheScreenShows :: Property
chdirPreviewsGoAsDeepAsTheScreenShows = ioProperty $ withSystemTempDirectory "deep" \temporary -> do
    root <- Directory.canonicalizePath temporary
    Directory.withCurrentDirectory root $ withShell (Just Modes.history) \shell0 -> do
        Directory.createDirectoryIfMissing True (root </> "alpha" </> "sub" </> "deeper")
        writeFile (root </> "alpha" </> "sub" </> "deeper" </> "bottom.txt") ""
        let key c = pressedKey (KChar c) []
            shows' text shell = any (text `Text.isInfixOf`) (shownText shell)
        opened <- shellKeys (leaderKeys 'c') shell0
        inside <- shellKeys [key 'l'] opened
        deeper <- shellKeys [key 'l', key 'l'] opened
        pure $
            conjoin
                [ counterexample (Text.unpack (Text.unlines (shownText opened))) (all (`shows'` opened) ["╭ alpha ", "sub/", "╭ sub ", "deeper/"])
                , counterexample (Text.unpack (Text.unlines (shownText inside))) (all (`shows'` inside) ["alpha/", "╭ sub ", "deeper/"])
                , counterexample (Text.unpack (Text.unlines (shownText deeper))) (all (`shows'` deeper) ["╭ sub ", "╭ deeper ", "bottom.txt"])
                ]

tabListsPathsAsLsDoes :: Property
tabListsPathsAsLsDoes = ioProperty $ withSystemTempDirectory "tab-ls" \temporary -> do
    root <- Directory.canonicalizePath temporary
    Directory.createDirectoryIfMissing True (root </> "beta")
    Directory.createDirectoryIfMissing True (root </> "alpha")
    writeFile (root </> "Zed") ""
    writeFile (root </> "apple") ""
    writeFile (root </> ".hidden") ""
    writeFile (root </> "run.sh") "#!/bin/sh\n"
    Directory.setPermissions (root </> "run.sh") (Directory.setOwnerExecutable True (Directory.emptyPermissions{Directory.readable = True}))
    Directory.withCurrentDirectory root $ withShell Nothing \shell0 -> do
        listed <- shellKeys (typedText "(cd \"" <> [pressedKey KTab []]) shell0 >>= awaitingText "run.sh*"
        let styleOf text shell = listToMaybe [style | (row, glyphs) <- screenRows shell, text `Text.isInfixOf` row, Glyph _ style <- take 1 (drop (Text.length (fst (Text.breakOn text row))) glyphs)]
            rows = map (\n -> findIndex (\row -> n `Text.isInfixOf` row && not ("(cd" `Text.isInfixOf` row)) (shownText listed)) ["alpha/", "beta/", "Zed", "apple", "run.sh*"]
        pure $
            conjoin
                [ counterexample (Text.unpack (Text.unlines (shownText listed))) (all isJust rows)
                , counterexample ("directories first, then by code point, as a listing orders them: " <> show rows) (and (zipWith (<) rows (drop 1 rows)))
                , counterexample "the colours of ls" (fmap (\s -> (s.foreground, s.bold)) (styleOf "beta/" listed) == Just (Just (Indexed 4), True) && fmap (.foreground) (styleOf "run.sh" listed) == Just (Just (Indexed 2)))
                , counterexample "hidden entries are not offered" (not (any (".hidden" `Text.isInfixOf`) (shownText listed)))
                ]

anEmptyHistoryShowsNothingSelected :: Property
anEmptyHistoryShowsNothingSelected = ioProperty $ withShell (Just Modes.history) \shell0 -> do
    typing <- shellKeys [pressedKey (KChar '(') []] shell0
    let selectionDrawn shell = [() | (_, glyphs) <- screenRows shell, Glyph _ style <- glyphs, style.reversed || style.shaded]
    pure $
        conjoin
            [ counterexample "focused" (null (selectionDrawn shell0))
            , counterexample "with the minibuffer open, which unfocuses the history" (null (selectionDrawn typing))
            ]
