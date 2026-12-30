-- | hekhal's own app: a status line, the minibuffer that runs statements, and pages opened by key bindings. The status line is at the top and statements run in the REPL (`Hekhal.Page`; `Hekhal.Shell.Pages` has the ones that come with it: the filesystem as Miller columns, and the history of statements as cells). What a statement shows is a toast, unless the page the cursor is in shows it. The minibuffer is above the first row of a page that lists statements: moving up from the first row enters it (a key pressed, not held), and moving down from it leaves it. Control and c never ends the app. Keys are bound with `Hekhal.Monad.bind`, by the app's configuration and by the user's RC module's `main`.
module Hekhal.Shell (
    app,
    main,
    Model,
    Event (Reconfigure),
    start,
    update,
    view,
) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad (foldM, unless, void, when)
import Data.Functor ((<&>))
import Data.IntSet qualified as IntSet
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time qualified as Time
import Replumb.Code qualified as Code
import Replumb.Complete qualified as Complete
import Replumb.Display qualified as Display
import Replumb.Files qualified as Files
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.Scope qualified as Scope
import System.Directory (getHomeDirectory)

import Dub.Key (Key (..), Modifier (..))
import Hekhal.Clipboard qualified as Clipboard
import Hekhal.Environment qualified as Environment
import Hekhal.Floating (drawFloating, toastFloat)
import Hekhal.Internal.Config qualified as Config
import Hekhal.Internal.Keymap (Keymap, Lookup (..))
import Hekhal.Internal.Keymap qualified as Keymap
import Hekhal.Internal.Message qualified as Message
import Hekhal.Internal.Monad (HekhalM, Request (..), asked)
import Hekhal.Internal.Terminal.Window (environmentOfWindow)
import Hekhal.Keys (Chord, chord, showChord, unchord)
import Hekhal.Monad (Mode (..), bind, openPage, openPrompt)
import Hekhal.Page
import Hekhal.Prompt qualified as Prompt
import Hekhal.Shell.Pages qualified as Pages
import Hekhal.StatusLine qualified as StatusLine
import Hekhal.Terminal (Capabilities, Input (..))
import Hekhal.Terminal.Widget (Path)
import Hekhal.View
import Hekhal.Window (Window (extending), commandPending, inserting, modeName, showcmd, unmoved)

-- | The app's state: its pages, which are open, its key bindings, the prompt, and what the shell knows of the REPL.
data Model = Model
    { pages :: Map PageName Instance
    , active :: [PageName]
    -- ^ The pages that are open, the one the cursor is in first.
    , configuration :: HekhalM ()
    , keymap :: Keymap (HekhalM ())
    , configured :: Keymap (HekhalM ())
    -- ^ The keymap before the RC module's `main`, which a reload goes back to.
    , typed :: [Chord]
    -- ^ The keys typed that start a binding but aren't one yet.
    , prompt :: Prompt.Prompt
    , workingDirectory :: FilePath
    -- ^ The REPL's.
    , home :: FilePath
    , statements :: Int
    , running :: STM.TVar Int
    -- ^ How many statements run.
    , cancelled :: STM.TVar IntSet.IntSet
    -- ^ The statements asked to stop.
    , ticking :: STM.TVar Bool
    -- ^ Whether the thread that turns the spinners runs, which it does while a statement does.
    , turns :: !Int
    -- ^ How many times the spinners have turned.
    , toast :: Maybe (Int, Text)
    , toasts :: Int
    , size :: (Int, Int)
    , repl :: REPL.REPL IO
    , capabilities :: Capabilities
    , post :: Event -> IO ()
    }

-- | What the app's threads tell it.
data Event
    = Prompting Prompt.Event
    | Evaluated Int Time.NominalDiffTime Prompt.Evaluation
    | Printing Int (STM.TVar Unread)
    | Turn
    | Stray Text
    | Said Text
    | Given Happening
    | Reconfigure
    | ToastExpired Int
    | Quit

-- | What a statement printed that its window has not taken yet, newest first, and how long it is.
data Unread = Unread !Int [(REPL.Stream, Text)]

-- | The program every hekhal executable shares: the shell with the pages that come with it, opening in the history. The user's RC module's `main` adds to it (`addPage`, `bind`).
main :: IO ()
main = Environment.run (Just (app Pages.defaults (Pages.bindings >> openPage Pages.history.name)))

-- | The app with the pages, whose configuration binds the keys that open them, and what else the program has to say (`openPage` at its start). The shell's own bindings come first, then the configuration's, then the user's, so that a later binding of the same keys replaces an earlier one.
app :: [Page] -> HekhalM () -> Environment.App
app pages configuration =
    Environment.App
        { Environment.start = start pages configuration
        , Environment.update = update
        , Environment.view = view
        , Environment.reloaded = \model -> importsScope model.repl (model.post . Said) >> model.post Reconfigure
        }

-- | The app's state with its pages started and its keys bound, in the REPL, which `exit` at its first scope ends the app with.
start :: [Page] -> HekhalM () -> Capabilities -> REPL.REPL IO -> (Event -> IO ()) -> IO Model
start pages configuration capabilities repl post = do
    importsScope repl (post . Said)
    REPL.inSession repl (Scope.onSessionEnd (post Quit))
    REPL.textSink (-1) (const (post . Stray)) >>= REPL.strayOutput repl
    Complete.Path directory <- REPL.inSession repl Files.pwd
    home <- REPL.inSession repl (maybe getHomeDirectory pure . lookup "HOME" =<< environmentOfWindow)
    running <- STM.newTVarIO 0
    ticking <- STM.newTVarIO False
    cancelled <- STM.newTVarIO IntSet.empty
    started <- traverse (\page -> (,) page.name <$> page.load Context{repl, directory, capabilities, post = post . Given . Posted}) pages
    let model = Model{prompt = Prompt.new "shell", pages = Map.fromList started, active = [], keymap = Keymap.empty, configured = Keymap.empty, typed = [], workingDirectory = directory, statements = 0, turns = 0, toast = Nothing, toasts = 0, size = (80, 24), ..}
    bound <- perform' (bind Normal "(" openPrompt >> configuration) model
    reconfigured bound{configured = bound.keymap} >>= announced

-- | What the shell has in scope in its session, which loading the RC module leaves behind.
importsScope :: REPL.REPL IO -> (Text -> IO ()) -> IO ()
importsScope repl say = REPL.execStatement repl (\_ -> REPL.Runner id) mempty STM.retry (Code.plain scope) >>= either (say . REPLFailure.render) (const (pure ()))
  where
    scope = Text.unlines ["import Replumb", "import Replumb.Introspection", "import Hekhal.Clipboard (copy)"]

announced :: Model -> IO Model
announced model = case model.toast of
    Just (_, text) -> model{toast = Nothing} <$ model.post (Said text)
    Nothing -> pure model

reconfigured :: Model -> IO Model
reconfigured model = do
    rcMain <- Config.rcMain model.repl
    let back = model{keymap = model.configured}
    case rcMain of
        Left why -> pure (toasted back why)
        Right Nothing -> pure back
        Right (Just action) -> perform' action back

perform' :: HekhalM () -> Model -> IO Model
perform' action model = do
    (requests, failure) <- asked action
    done <- foldM (flip requested) model requests
    pure (maybe done (toasted done) failure)

requested :: Request -> Model -> IO Model
requested request model = case request of
    Bind mode keys action -> pure model{keymap = Keymap.bind mode keys action model.keymap}
    Type text -> foldM (\m c -> delivered (Key (keyOf c) (modifiersOf c)) (keyOf c) (modifiersOf c) m) model (Text.unpack text)
    Open name@(PageName text) -> case Map.lookup name model.pages of
        Nothing -> pure (toasted model (Message.noSuchPage text))
        Just _ -> opened name model
    AddPage page -> do
        directory <- REPL.inSession model.repl Files.pwd
        let Complete.Path here = directory
        loaded <- page.load Context{repl = model.repl, directory = here, capabilities = model.capabilities, post = model.post . Given . Posted}
        pure model{pages = Map.insert page.name loaded model.pages, active = filter (/= page.name) model.active}
    Post dynamic -> everyPage (Custom (Posted dynamic)) model
    OpenPrompt
        | Prompt.isOpen model.prompt -> pure model
        | otherwise -> (\prompt -> model{prompt}) <$> Prompt.open model.prompt
  where
    keyOf c = if c == '\n' then KEnter else KChar c
    modifiersOf c = [MAlt | c == '\n']

opened :: PageName -> Model -> IO Model
opened key model = case Map.lookup key model.pages of
    Nothing -> pure model
    Just instance' ->
        Exception.try @Exception.SomeException (uncurry instance'.open model.size) <&> \case
            Left failure -> toasted model (Text.pack (Exception.displayException failure))
            Right now -> model{pages = Map.insert key now model.pages, active = if take 1 model.active == [key] then model.active else key : model.active}

shownDirectory :: Model -> Text
shownDirectory model = case Text.stripPrefix (Text.pack model.home) directory of
    Just rest | Text.null rest || "/" `Text.isPrefixOf` rest -> "~" <> rest
    _ -> directory
  where
    directory = Text.pack model.workingDirectory

-- | The model after an input, which is nothing once the app is to end.
update :: Input Event -> Model -> IO (Maybe Model)
update input model = do
    result <- updated input model
    case result of
        Just new | Just (n, _) <- new.toast, fmap fst model.toast /= Just n -> void (forkIO (threadDelay toastMicroseconds >> new.post (ToastExpired n)))
        _ -> pure ()
    pure result

toastMicroseconds :: Int
toastMicroseconds = 4_000_000

updated :: Input Event -> Model -> IO (Maybe Model)
updated input model = case input of
    Resize width height -> Just <$> everyPage (Resize width height) model{size = (width, height)}
    Key key modifiers -> Just <$> pressed Key key modifiers model
    KeyRepeat key modifiers -> Just <$> pressed KeyRepeat key modifiers model
    KeyRelease key modifiers -> Just <$> inActive (KeyRelease key modifiers) model
    Wheel _ _ rows | Prompt.floatOpen model.prompt -> do
        prompt <- Prompt.wheel (model.post . Prompting) (freeWidth (fst model.size) model) (snd model.size) rows model.prompt
        pure (Just model{prompt})
    Wheel column row rows -> Just <$> inActive (Wheel column row rows) model
    Custom Quit -> pure Nothing
    Custom event -> Just <$> heard event model

heard :: Event -> Model -> IO Model
heard event model = case event of
    Prompting promptEvent -> do
        prompt <- Prompt.heard (model.post . Prompting) promptEvent model.prompt
        pure model{prompt}
    Evaluated index took evaluation -> do
        let toasting = case (evaluation.result, quietly model) of
                (Left why, False) -> Just why
                (Right (Just output), False) -> Just (Display.plain output)
                _ -> Nothing
            finished = model{prompt = Prompt.finish evaluation.depth model.prompt}
        moved <- if evaluation.directory /= model.workingDirectory then everyPage (Custom (Moved evaluation.directory)) finished{workingDirectory = evaluation.directory} else pure finished
        said <- everyPage (Custom (Finished index took evaluation.result)) moved
        pure (maybe said (toasted said) toasting)
    Printing index unread -> do
        Unread _ written <- STM.atomically (STM.swapTVar unread (Unread 0 []))
        foldM (\now chunk -> everyPage (Custom (Printed index (fst (NonEmpty.head chunk)) (foldMap snd chunk))) now) model (NonEmpty.groupBy (\(one, _) (other, _) -> one == other && one /= REPL.Value) (reverse written))
    Turn -> everyPage (Custom (Spun (model.turns + 1))) model{turns = model.turns + 1}
    Stray text -> do
        now <- Time.getZonedTime
        let index = model.statements
        started <- everyPage (Custom (Started index "stray output" now)) model{statements = index + 1}
        everyPage (Custom (Finished index 0 (Right (Just (Display.Plain text))))) started
    Said text -> pure (toasted model text)
    Given happening -> everyPage (Custom happening) model
    Reconfigure -> reconfigured model >>= everyPage (Custom Reloaded)
    ToastExpired n -> pure (if fmap fst model.toast == Just n then model{toast = Nothing} else model)
    Quit -> pure model

toasted :: Model -> Text -> Model
toasted model text = model{toast = Just (model.toasts + 1, text), toasts = model.toasts + 1}

quietly :: Model -> Bool
quietly model = maybe False (.quiet) (activeInstance model)

activeInstance :: Model -> Maybe Instance
activeInstance model = case model.active of
    key : _ -> Map.lookup key model.pages
    [] -> Nothing

toPage :: Input Happening -> PageName -> Model -> IO Model
toPage input key model = case Map.lookup key model.pages of
    Nothing -> pure model
    Just instance' -> do
        (now, effects) <- uncurry instance'.handle model.size input
        foldM (flip (perform key)) model{pages = Map.insert key now model.pages} effects

everyPage :: Input Happening -> Model -> IO Model
everyPage input model = foldM (flip (toPage input)) model (Map.keys model.pages)

inActive :: Input Happening -> Model -> IO Model
inActive input model = case model.active of
    key : _ -> toPage input key model
    [] -> pure model

perform :: PageName -> Effect -> Model -> IO Model
perform key effect model = case effect of
    Say text -> pure (toasted model text)
    Copy text -> copied text model
    Run text -> run text model
    Cancel index -> STM.atomically (STM.modifyTVar' model.cancelled (IntSet.insert index)) >> pure model
    Raise -> opened key model{prompt = Prompt.close model.prompt}
    Close -> pure model{active = case model.active of first : rest | first == key -> rest; other -> other}

copied :: Text -> Model -> IO Model
copied text model = do
    void (forkIO (REPL.inSession model.repl (Clipboard.copy text) >>= either (model.post . Said) pure))
    pure (toasted model (Message.charsCopied (Text.length text)))

pressed :: (Key -> [Modifier] -> Input Happening) -> Key -> [Modifier] -> Model -> IO Model
pressed input key modifiers model = case bindingMode model of
    Nothing
        | Just plain <- unshifted, not modal -> pressed input key plain model
        | otherwise -> delivered (input key modifiers) key modifiers model{typed = []}
    Just mode -> case Keymap.look mode (NonEmpty.prependList model.typed (chord key modifiers :| [])) model.keymap of
        Bound action -> perform' action model{typed = []}
        Prefix -> pure model{typed = model.typed <> [chord key modifiers]}
        Unbound
            | Just plain <- unshifted -> pressed input key plain model
            | otherwise -> foldM (\m c -> uncurry (\k ms -> delivered (Key k ms) k ms m) (unchord c)) model{typed = []} model.typed >>= delivered (input key modifiers) key modifiers
  where
    -- Shift means nothing of its own on these keys, so one that nothing is bound to acts without it, unless a modal page takes every key.
    unshifted
        | MShift `elem` modifiers && key `elem` [KBS, KDel, KEsc, KEnter, KChar ' '] = Just (filter (/= MShift) modifiers)
        | otherwise = Nothing
    modal = not (Prompt.isOpen model.prompt) && maybe False (.modal) (activeInstance model)

bindingMode :: Model -> Maybe Mode
bindingMode model
    | Prompt.isOpen model.prompt = if Prompt.inserting model.prompt then Just Insert else Nothing
    | maybe False (.modal) (activeInstance model) = Nothing
    | otherwise = case activeInstance model >>= (.window) of
        Just window
            | inserting window -> Just Insert
            | commandPending window -> Nothing
        _ -> Just Normal

delivered :: Input Happening -> Key -> [Modifier] -> Model -> IO Model
delivered input key modifiers model
    | Prompt.scrolls key modifiers model.prompt = inActive input model
    | Prompt.isOpen model.prompt = do
        pressedPrompt <- Prompt.press (model.post . Prompting) model.repl (freeWidth (fst model.size) model) (snd model.size) key modifiers model.prompt
        let model' = model{prompt = pressedPrompt.prompt}
        yanked <- maybe (pure model') (`copied` model') pressedPrompt.copied
        case pressedPrompt.submitted of
            Nothing -> pure yanked
            Just text -> do
                ran <- run text yanked
                if maybe False (.quiet) (activeInstance ran)
                    then (\prompt -> ran{prompt}) <$> Prompt.open ran.prompt
                    else pure ran
    | otherwise = do
        moved <- inActive input model
        if climbedPast input model moved then (\prompt -> moved{prompt}) <$> Prompt.enter moved.prompt else pure moved

climbedPast :: Input Happening -> Model -> Model -> Bool
climbedPast input before after = case (input, activeInstance before, activeInstance after) of
    (Key key [], Just was, Just now)
        | key == KUp || key == KChar 'k'
        , was.quiet && not was.modal
        , Just from <- was.window
        , Just to <- now.window ->
            not (inserting from) && not from.extending && unmoved from to
    _ -> False

run :: Text -> Model -> IO Model
run text model = do
    now <- Time.getZonedTime
    let index = model.statements
    STM.atomically (STM.modifyTVar' model.running (+ 1))
    spinnerNeeded <- STM.atomically (STM.stateTVar model.ticking (\already -> (not already, True)))
    when spinnerNeeded (void (forkIO (turnSpinners model)))
    void . forkIO $ do
        unread <- STM.newTVarIO (Unread 0 [])
        before <- Time.getCurrentTime
        evaluation <- Prompt.evaluate model.repl index (STM.readTVar model.cancelled >>= STM.check . IntSet.member index) (printed index unread model) text `Exception.finally` STM.atomically (STM.modifyTVar' model.running (subtract 1))
        after <- Time.getCurrentTime
        model.post (Evaluated index (Time.diffUTCTime after before) evaluation)
    everyPage (Custom (Started index text now)) model{statements = index + 1}

-- | Gives the window what the statement at the index printed. What is printed while it draws is one chunk when it next looks, and a statement that is far ahead of it waits, until it is stopped: it may hold the process's standard output, which every window's statements write to.
printed :: Int -> STM.TVar Unread -> Model -> STM.STM () -> REPL.Stream -> Text -> IO ()
printed index unread model stopped stream text = do
    first <- STM.atomically do
        Unread size before <- STM.readTVar unread
        STM.check (size < 65536) `STM.orElse` stopped
        STM.writeTVar unread (Unread (size + Text.length text) ((stream, text) : before))
        pure (null before)
    when first (model.post (Printing index unread))

turnSpinners :: Model -> IO ()
turnSpinners model = do
    threadDelay 100_000
    idle <- STM.atomically do
        n <- STM.readTVar model.running
        when (n == 0) (STM.writeTVar model.ticking False)
        pure (n == 0)
    unless idle (model.post Turn >> turnSpinners model)

partsOf :: Model -> Text -> StatusLine.Parts
partsOf model scroll =
    StatusLine.Parts
        { path = fromMaybe (Text.splitOn "/" (shownDirectory model)) (activeInstance model >>= (.place))
        , meters = maybe "" (.meters) (activeInstance model)
        , mode = maybe (maybe "N" modeName window) id (Prompt.modeName model.prompt)
        , showcmd = Text.concat (map showChord model.typed) <> maybe "" showcmd window
        , scroll
        }
  where
    window = activeInstance model >>= (.window)

freeWidth :: Int -> Model -> Int
freeWidth width model = min width (max 40 (StatusLine.freeWidth width (partsOf model Message.scrolledToBottom)))

-- | What the app shows in the size.
view :: Int -> Int -> Model -> View Path
view width height model = View{layers = statusLayer : concatMap (.painted) beneath <> maybe [] (.painted) shown <> overlay, areas = maybe [] (.placed) shown, cursor, cursorLook, images = [picture{above = picture.above <> map (.rectangle) overlay} | picture <- maybe [] (.images) shown]}
  where
    overlay = Prompt.drawn free width height model.prompt <> toastLayer
    free = freeWidth width model
    shown = (\instance' -> instance'.drawn (not (Prompt.isOpen model.prompt)) width height) <$> activeInstance model
    beneath = [instance'.drawn False width height | key <- reverse (drop 1 model.active), instance' <- maybe [] pure (Map.lookup key model.pages)]
    cursor
        | Prompt.isOpen model.prompt = Prompt.cursorAt free model.prompt
        | otherwise = shown >>= (.cursorAt)
    cursorLook
        | Prompt.isOpen model.prompt = thinCursor
        | otherwise = maybe thinCursor (.cursorLook) shown
    statusLayer = Layer (Rectangle 0 0 width 1) [StatusLine.statusRow width (partsOf model (maybe "" StatusLine.scrollPosition (shown >>= (.scrolled))))]
    toastLayer = [fst (drawFloating (toastFloat width height text)) | Just (_, text) <- [model.toast]]
