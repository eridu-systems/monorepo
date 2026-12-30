-- | Chromium's windows, by its DevTools protocol. A window is a tab and those that it opened: what is seen and acted on is the newest that is left.
module Merkavah.Computer.Browser (withBrowser) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Aeson (FromJSON, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteArray.Encoding qualified as Encoding
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Merkavah.Computer.Browser.Keys (event)
import Merkavah.Computer.Browser.Page (ask, page)
import Merkavah.Computer.Keys (Key (ArrowLeft, F), Modifier (..), Stroke (..))
import Merkavah.Computer.Surface (Doing, Grip (..), Pointer (..), Surface (..), clicking, settled)
import Merkavah.Computer.Words (Kind (..), Thing (..))
import Merkavah.DevTools (Chromium (..), DevTools (..), Event (..), withDevTools)
import Merkavah.DevTools qualified as DevTools
import System.Timeout qualified as Timeout

-- | What Chromium has told of its tabs.
data Known = Known
    { tabs :: [Tab]
    -- ^ The newest first.
    , starting :: Set Text
    -- ^ The sessions of the tabs that 'begin' has yet to prepare.
    , openers :: Map Text Text
    -- ^ Of tabs that are gone too.
    , frames :: Map Text Text
    -- ^ The sessions of the frames that are processes of their own.
    , questions :: Map Text Question
    -- ^ What a tab's scripts ask in a box, which stops them, by the tab's session.
    , loading :: Map Text (Set Text)
    -- ^ The requests of each session, and the frames that load, until they end.
    }

data Tab = Tab {target, session :: Text}

-- | A box of @alert@, @confirm@ or @prompt@.
data Question = Question {kind, message :: Text}

-- | A Chromium with its profile in the directory, and what opens an address as a window of a name. The logins that last as long as a browser runs are there when it runs again.
withBrowser :: Chromium -> FilePath -> ((Text -> Doing (Text, Surface)) -> IO a) -> IO a
withBrowser chromium profile action = do
    known <- STM.newTVarIO Known{tabs = [], starting = Set.empty, openers = Map.empty, frames = Map.empty, questions = Map.empty, loading = Map.empty}
    started <- STM.newTQueueIO
    withDevTools chromium{arguments = "--restore-last-session" : chromium.arguments} profile (heard known started) \devTools -> do
        -- It answers once it has started, which a busy machine takes long for.
        agent <- orThrow (ExceptT (DevTools.ask devTools Nothing "Browser.getVersion" []) >>= except . DevTools.result "userAgent")
        let preparing = Monad.forever (STM.atomically (STM.readTQueue started) >>= Concurrent.forkIO . begin known devTools (Text.replace "Headless" "" agent))
        Async.withAsync preparing \_ -> do
            orThrow do
                before <- ask devTools Nothing "Target.getTargets" [] >>= except . DevTools.result @[Info] "targetInfos"
                _ <- ask devTools Nothing "Browser.setDownloadBehavior" ["behavior" .= ("deny" :: Text)]
                _ <- ask devTools Nothing "Target.setAutoAttach" attaching
                -- Without a tab Chromium forgets the logins that last as long as it runs, so it always has this one.
                _ <- ask devTools Nothing "Target.createTarget" ["url" .= ("about:blank" :: Text)]
                -- The tabs that it had when it last ran.
                Monad.forM_ [info.target | info <- before, info.kind == "page"] \target -> ask devTools Nothing "Target.closeTarget" ["targetId" .= target]
            action (opening known devTools) `Exception.finally` devTools.close
  where
    orThrow doing = runExceptT doing >>= either (ioError . userError . Text.unpack) pure

-- | Everything that Chromium opens stops at its start until 'begin' has prepared it.
attaching :: [Aeson.Types.Pair]
attaching = ["autoAttach" .= True, "waitForDebuggerOnStart" .= True, "flatten" .= True]

data Info = Info {target, kind :: Text, opener :: Maybe Text}

instance FromJSON Info where
    parseJSON = Aeson.withObject "target" \info -> Info <$> info .: "targetId" <*> info .: "type" <*> info .:? "openerId"

-- | A target that Chromium has attached to, and its session.
data Started = Started {info :: Info, session :: Text}

heard :: STM.TVar Known -> STM.TQueue Started -> Event -> IO ()
heard known started happened = STM.atomically case (happened.method, happened.session) of
    ("Target.attachedToTarget", _) | Just start <- parameter (\fields -> Started <$> fields .: "targetInfo" <*> fields .: "sessionId") -> do
        STM.writeTQueue started start
        Monad.when (start.info.kind == "page") $ change \now -> now{tabs = Tab{target = start.info.target, session = start.session} : now.tabs, starting = Set.insert start.session now.starting, openers = maybe id (Map.insert start.info.target) start.info.opener now.openers}
    ("Target.detachedFromTarget", _) | Just session <- parameter (.: "sessionId") -> change \now -> now{tabs = filter ((/= session) . (.session)) now.tabs, frames = Map.filter (/= session) now.frames, questions = Map.delete session now.questions, loading = Map.delete session now.loading}
    ("Page.javascriptDialogOpening", Just session) | Just question <- parameter (\fields -> Question <$> fields .: "type" <*> fields .: "message") -> change \now -> now{questions = Map.insert session question now.questions}
    ("Page.javascriptDialogClosed", Just session) -> change \now -> now{questions = Map.delete session now.questions}
    ("Network.requestWillBeSent", Just session)
        | Just (request, kind) <- parameter (\fields -> (,) <$> fields .: "requestId" <*> fields .: "type")
        , kind `elem` ["Document", "Script", "XHR", "Fetch" :: Text] ->
            requests session (Set.insert request)
    (ended, Just session) | ended `elem` ["Network.loadingFinished", "Network.loadingFailed"] -> mapM_ (requests session . Set.delete) (parameter (.: "requestId"))
    -- A page is still being made when all its requests are done.
    ("Page.frameStartedLoading", Just session) -> mapM_ (requests session . Set.insert) (parameter (.: "frameId"))
    ("Page.frameStoppedLoading", Just session) -> mapM_ (requests session . Set.delete) (parameter (.: "frameId"))
    _ -> pure ()
  where
    change = STM.modifyTVar' known
    parameter :: (Aeson.Object -> Aeson.Types.Parser a) -> Maybe a
    parameter parser = Aeson.Types.parseMaybe (Aeson.withObject "parameters" parser) happened.parameters
    requests session with = change \now -> now{loading = Map.insert session (with (Map.findWithDefault Set.empty session now.loading)) now.loading}

begin :: STM.TVar Known -> DevTools -> Text -> Started -> IO ()
begin known devTools agent Started{info, session} = Monad.void (Exception.try @Exception.IOException prepared)
  where
    prepared = do
        Monad.when (info.kind == "page") do
            asked "Page.enable" []
            asked "Emulation.setDeviceMetricsOverride" ["width" .= fst size, "height" .= snd size, "deviceScaleFactor" .= (1 :: Int), "mobile" .= False]
            -- Tabs behind others go on as if they were in front.
            asked "Emulation.setFocusEmulationEnabled" ["enabled" .= True]
        Monad.when (info.kind `elem` ["page", "iframe"]) do
            asked "Network.enable" []
            -- Sites refuse a browser that says it is headless.
            asked "Network.setUserAgentOverride" ["userAgent" .= agent]
            asked "Target.setAutoAttach" attaching
        Monad.when (info.kind == "iframe") (change \now -> now{frames = Map.insert info.target session now.frames})
        ran <- send "Runtime.runIfWaitingForDebugger" []
        _ <- Timeout.timeout 15_000_000 ran
        change \now -> now{starting = Set.delete session now.starting}
    change = STM.atomically . STM.modifyTVar' known
    -- What a page opens answers none of these before it runs.
    send = devTools.send (Just session)
    asked method = Monad.void . send method

-- | A picture of this size is shown to a model pixel for pixel.
size :: (Int, Int)
size = (1280, 800)

opening :: STM.TVar Known -> DevTools -> Text -> Doing (Text, Surface)
opening known devTools address = do
    name <- ask devTools Nothing "Target.createTarget" ["url" .= ("about:blank" :: Text)] >>= except . DevTools.result "targetId"
    _ <- liftIO (Timeout.timeout 10_000_000 (STM.atomically (STM.readTVar known >>= STM.check . (\now -> or [not (Set.member tab.session now.starting) | tab <- now.tabs, tab.target == name]))))
    let surface = surfaceOf known devTools name
    surface.settling (surface.go address)
    pure (name, surface)

surfaceOf :: STM.TVar Known -> DevTools -> Text -> Surface
surfaceOf known devTools name = surface
  where
    surface = Surface{heading, things, picture, pointer, stroke, go, settling, close}
    now = liftIO (STM.readTVarIO known)
    own state = filter (isOwn state . (.target)) state.tabs
    isOwn state target = target == name || maybe False (isOwn state) (Map.lookup target state.openers)
    newest = now >>= maybe (throwE "this window is closed: open another") pure . Maybe.listToMaybe . own
    question tab = Map.lookup tab.session . (.questions) <$> now
    -- The newest tab, unless a box is open there.
    free = do
        tab <- newest
        question tab >>= mapM_ (const (throwE "the page asks something first: click \"OK\" or \"Cancel\""))
        pure tab
    asked tab = ask devTools (Just tab.session)
    evaluated :: (FromJSON value) => Tab -> Text -> Doing value
    evaluated tab expression = asked tab "Runtime.evaluate" ["expression" .= expression, "returnByValue" .= True] >>= except . (\given -> DevTools.result "result" given >>= DevTools.result "value")

    heading = do
        tab <- newest
        question tab >>= \case
            Just _ -> pure "The page asks:"
            Nothing -> (\(title, address) -> Text.unwords (Text.words title <> ["<" <> address <> ">"])) <$> evaluated tab "[document.title, location.href]"
    things = do
        tab <- newest
        question tab >>= maybe (now >>= \state -> page devTools (clicking surface) state.frames tab.session) (pure . box tab)
    box tab Question{kind, message} =
        Thing{kind = Block, name = "", states = [], grip = nowhere, children = line Plain message nowhere : [line (Field "field" "") "Answer" (answering True) | kind == "prompt"] <> [line (Control "button") "OK" (answering True)] <> [line (Control "button") "Cancel" (answering False) | kind /= "alert"]}
      where
        line kind' name' grip = Thing{kind = Block, name = "", states = [], grip = nowhere, children = [Thing{kind = kind', name = name', states = [], grip, children = []}]}
        answering accept = nowhere{click = answer ["accept" .= (accept :: Bool)], fill = \words' -> answer ["accept" .= accept, "promptText" .= words']}
        answer = Monad.void . asked tab "Page.handleJavaScriptDialog"
        nowhere = Grip{point = pure Nothing, click = pure (), fill = const (pure ())}
    picture = do
        tab <- free
        _ <- asked tab "Page.bringToFront" []
        encoded <- asked tab "Page.captureScreenshot" ["format" .= ("webp" :: Text), "quality" .= (90 :: Int)] >>= except . DevTools.result "data"
        either (throwE . Text.pack) pure (Encoding.convertFromBase Encoding.Base64 (Text.Encoding.encodeUtf8 encoded))

    pointer (x, y) kind = do
        tab <- free
        let mouse what more = input tab "Input.dispatchMouseEvent" (["type" .= (what :: Text), "x" .= x, "y" .= y] <> more)
            left = ["button" .= ("left" :: Text), "clickCount" .= (1 :: Int)]
        case kind of
            Moved -> mouse "mouseMoved" []
            Dragged -> mouse "mouseMoved" (("buttons" .= (1 :: Int)) : left)
            Pressed -> mouse "mousePressed" left
            Released -> mouse "mouseReleased" left
            Wheeled amount -> mouse "mouseWheel" ["deltaX" .= (0 :: Int), "deltaY" .= amount]
    stroke = \case
        Stroke [Alt] ArrowLeft -> do
            tab <- free
            history <- asked tab "Page.getNavigationHistory" []
            current <- except (DevTools.result "currentIndex" history)
            entries <- except (DevTools.result "entries" history)
            case drop (current - 1) entries of
                entry : _ | current > 0 -> except (DevTools.result @Int "id" entry) >>= \number -> Monad.void (asked tab "Page.navigateToHistoryEntry" ["entryId" .= number])
                _ | tab.target /= name -> Monad.void (ask devTools Nothing "Target.closeTarget" ["targetId" .= tab.target])
                _ -> throwE "there is nothing to go back to"
        Stroke [] (F 5) -> free >>= \tab -> Monad.void (asked tab "Page.reload" [])
        one -> do
            tab <- free
            input tab "Input.dispatchKeyEvent" (["type" .= ("keyDown" :: Text)] <> event one)
            -- The key may have closed the tab, or opened a box.
            state <- now
            Monad.when (any ((== tab.session) . (.session)) state.tabs && not (Map.member tab.session state.questions)) do
                input tab "Input.dispatchKeyEvent" (["type" .= ("keyUp" :: Text)] <> filter ((/= "text") . fst) (event one))
    -- Chromium answers input that opens a box only once the box is gone.
    input tab method parameters = ExceptT (either Monad.void Right <$> Async.race (runExceptT (asked tab method parameters)) (STM.atomically (STM.readTVar known >>= STM.check . Map.member tab.session . (.questions))))

    go address
        | any (`Text.isPrefixOf` address) ["https://", "http://"] = do
            tab <- free
            given <- asked tab "Page.navigate" ["url" .= address]
            either (const (pure ())) (\why -> throwE (address <> ": " <> why)) (DevTools.result @Text "errorText" given)
        | "://" `Text.isInfixOf` address = throwE "only http and https addresses open here"
        | otherwise = go ("https://" <> address)
    settling doing = do
        before <- Set.unions . (.loading) <$> now
        doing
        settled surface do
            state <- now
            pure (or [Set.member tab.session state.starting || not (Map.findWithDefault Set.empty tab.session state.loading `Set.isSubsetOf` before) | tab <- take 1 (own state)])
    close = now >>= mapM_ (\tab -> ask devTools Nothing "Target.closeTarget" ["targetId" .= tab.target]) . own
