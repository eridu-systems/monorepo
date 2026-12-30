{-# LANGUAGE NoFieldSelectors #-}

-- | The environment an app runs in: hekhal's own program. It builds the user's RC module and then runs the app it was given, which has the terminal until it ends, an empty view if there is none. Nothing writes to the terminal while hekhal owns it: what the build says is a notice, and the app's view has the notice at the bottom. An app is a library's value, and hekhal knows no app.
module Hekhal.Environment (
    App (..),
    Delivery (..),
    Environment,
    Warm,
    run,
    start,
    warm,
    update,
    view,
) where

import Control.Applicative (many, (<|>))
import Control.Concurrent qualified as Concurrent
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Dynamic (Dynamic, Typeable, fromDynamic, toDyn)
import Data.Foldable (traverse_)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Monoid (Last (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import Dub.Key (Key (..), Modifier (..))
import Hekhal.Internal.Client qualified as Client
import Hekhal.Internal.Config qualified as Config
import Hekhal.Internal.Message qualified as Message
import Hekhal.Internal.Server qualified as Server
import Hekhal.Internal.Terminal.Link qualified as Link
import Hekhal.Terminal (Capabilities, Input (..))
import Hekhal.Terminal qualified as Terminal
import Hekhal.Terminal.Widget (Path)
import Hekhal.View
import Options.Applicative qualified as Options
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.Scope qualified as Scope
import System.Environment (getExecutablePath)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, takeFileName, (<.>), (</>))
import System.IO (stderr)

-- | An app, which is given the environment's interpreter, in IO, whose scope is the user's RC module's: what the minibuffer runs.
data App = forall model event. (Typeable event) => App
    { start :: Capabilities -> REPL.REPL IO -> (event -> IO ()) -> IO model
    , update :: Input event -> model -> IO (Maybe model)
    , view :: Int -> Int -> model -> View Path
    , reloaded :: model -> IO ()
    -- ^ Runs after the RC module has been loaded again, which discards what the app bound in the interpreter.
    }

-- | What the app's thread posted, what the RC module's build said, or how the build ended: what went wrong, if anything.
data Delivery = Delivery Dynamic | Building Text | Loaded (Maybe Text)

data Running = Running
    { feed :: Input Dynamic -> IO (Maybe Running)
    , rebind :: IO ()
    , draw :: Int -> Int -> View Path
    }

-- | An interpreter that is loading the RC module, and loads it again whenever its file changes: what a window needs of its process before its terminal is known. What the builds said, since the last one began, is kept for the window that starts later.
data Warm = Warm {repl :: REPL.REPL IO, place :: Config.Locations, history :: STM.TVar [Delivery], news :: STM.TChan Delivery}

-- | An app's window on the terminal: what opened it, the REPL its code runs in, and what is running.
data Environment = Environment
    { opening :: Maybe App
    , capabilities :: Capabilities
    , repl :: REPL.REPL IO
    , post :: Delivery -> IO ()
    , size :: (Int, Int)
    , notice :: Maybe Text
    , loading :: Bool
    , running :: Maybe Running
    }

-- | Starts the interpreter and loads the RC module (the file given, if one is) in the background, and again each time its file changes.
warm :: Maybe FilePath -> IO Warm
warm rc = do
    repl <- REPL.newREPL REPL.ioConfiguration
    place <- Config.locations rc
    building <- Concurrent.newMVar ()
    history <- STM.newTVarIO []
    news <- STM.newBroadcastTChanIO
    let publish delivery = STM.atomically do
            STM.modifyTVar' history \earlier -> case (delivery, earlier) of
                (Building _, Loaded _ : _) -> [delivery]
                _ -> delivery : earlier
            STM.writeTChan news delivery
        rebuild = Concurrent.forkIO (Concurrent.withMVar building \_ -> Exception.try @Exception.SomeException (Config.loadRC place (publish . Building) repl) >>= publish . Loaded . either (Just . Text.pack . Exception.displayException) (either (Just . REPLFailure.render) (const Nothing)))
    _ <- rebuild
    Config.watchRC place (() <$ rebuild)
    pure Warm{..}

data Mode = Window | Local | Serve | BuildRC FilePath FilePath

-- | The mode, and the RC module's file. Of several `--rc` the last counts, as an installed program's wrapper gives one before the user's.
options :: Options.Parser (Mode, Maybe FilePath)
options = (,) <$> mode <*> (getLast . foldMap (Last . Just) <$> many (Options.strOption (Options.long "rc" <> Options.metavar "PATH" <> Options.help "The RC module; alone it implies --local, as a server has one module for all its windows")))
  where
    mode =
        Options.flag' Local (Options.long "local" <> Options.help "Run in this process, without a server")
            <|> Options.flag' Serve (Options.long "server" <> Options.help "Serve the windows, on the socket that the first window or a socket unit passes")
            <|> Options.flag' BuildRC (Options.long "build-rc" <> Options.help "Only build the RC module FILE, into the directory OUTPUT") <*> Options.strArgument (Options.metavar "FILE") <*> Options.strArgument (Options.metavar "OUTPUT")
            <|> pure Window

-- | Runs the app, if there is one, in the terminal of the program: with `--local`, the one it is in; with `--server`, the clients' terminals, one window for each, in threads of one process that has the interpreter loaded the RC module before the first client came, so that a window opens as soon as it is asked for; with no argument, a client of the server, which is started if there is none, and with no runtime directory to put its socket in, `--local`. A window is a session of the server's interpreter (`REPL.newSession`) with its client's directory and environment, which its statements and the programs they run have; what a window does ends only that window. The server is a service's process under systemd (ending the service ends every window) or one that a client started. A program that is not linked with `-threaded` is refused, as a program that waits for another would block every thread of the window.
run :: Maybe App -> IO ()
run opening
    | not Concurrent.rtsSupportsBoundThreads = refuse Message.needsThreadedRuntime
    | otherwise = do
        (mode, rc) <- Options.execParser (Options.info (options Options.<**> Options.helper) (Options.progDesc "Open a window, of the server that is started if there is none"))
        case mode of
            Window | isNothing rc -> getExecutablePath >>= Client.socketPath >>= maybe (locally rc) attached
            Window -> locally rc
            Local -> locally rc
            Serve -> Server.listener >>= maybe (refuse Message.notStartedAsServer) (serving rc)
            BuildRC source output -> Text.IO.readFile source >>= Config.buildIndexedRC output >>= either (refuse . REPLFailure.render) (const (pure ()))
  where
    serving rc socket = do
        executable <- getExecutablePath
        -- with no runtime directory no other server can be found, or retire this one
        retired <- Client.socketPath executable >>= maybe (pure STM.retry) \path -> Server.claim (takeDirectory path </> takeFileName executable <.> "newest")
        loading <- warm rc
        REPL.withProcessOutput loading.repl (Server.serve retired socket (window loading))
    -- Windows share the process: a window's directory and environment are its session's, never set on the process, and what System.Environment reads is the server's.
    window loading link = do
        own <- REPL.newSession loading.repl link.directory (Map.fromList link.environment)
        REPL.inSession own (Scope.keep link) >> Terminal.runOn link view update (start opening (inSessionOf own loading))
    locally rc = warm rc >>= \loading -> REPL.withProcessOutput loading.repl (Link.withTTY \link -> REPL.inSession loading.repl (Scope.keep link) >> Terminal.runOn link view update (start opening loading))
    attached path = getExecutablePath >>= Client.run path
    refuse reason = Text.IO.hPutStrLn stderr reason >> exitFailure
    inSessionOf repl Warm{place, history, news} = Warm{repl, place, history, news}

-- | The environment that opens the app, once the terminal's capabilities are known.
start :: Maybe App -> Warm -> Capabilities -> (Delivery -> IO ()) -> IO Environment
start opening Warm{repl, history, news} capabilities post = do
    (past, coming) <- STM.atomically ((,) <$> (reverse <$> STM.readTVar history) <*> STM.dupTChan news)
    let replayed = case reverse past of
            latest@(Loaded _) : _ -> [latest]
            _ -> past
    _ <- Concurrent.forkIO (traverse_ post replayed >> Monad.forever (STM.atomically (STM.readTChan coming) >>= post))
    pure Environment{size = (80, 24), notice = Nothing, loading = True, running = Nothing, ..}

open :: Environment -> App -> IO Environment
open environment App{start = startApp, update = updateApp, view = viewApp, reloaded = reloadedApp} = do
    let running model =
            Running
                { feed = \input -> maybe (pure (Just (running model))) (\input' -> fmap running <$> updateApp input' model) (traverse fromDynamic input)
                , rebind = reloadedApp model
                , draw = \width height -> viewApp width height model
                }
    model <- startApp environment.capabilities environment.repl (environment.post . Delivery . toDyn)
    let (width, height) = environment.size
    opened <- updateApp (Resize width height) model
    pure environment{running = running <$> opened}

-- | The environment after the input, or nothing once the app has ended.
update :: Input Delivery -> Environment -> IO (Maybe Environment)
update input environment = case (input, environment.running) of
    (Resize width height, _) -> forwarded environment{size = (width, height)}
    (Custom (Building progress), _) -> pure (Just environment{notice = Just progress})
    (Custom (Loaded result), _) -> loaded result
    (Key (KChar 'c') [MCtrl], _) | environment.loading -> pure Nothing
    _ | environment.loading -> pure (Just environment)
    (Custom (Delivery dynamic), Just running) -> feeding running (Custom dynamic)
    (Custom _, _) -> pure (Just environment)
    (_, Just running) | Just input' <- traverse (const Nothing) input -> feeding running input'
    (Key key modifiers, Nothing) | key == KChar 'q' || (key == KChar 'c' && modifiers == [MCtrl]) -> pure Nothing
    _ -> pure (Just environment{notice = Nothing})
  where
    loaded result
        | not environment.loading = do
            Monad.when (isNothing result) (traverse_ (.rebind) environment.running)
            pure (Just environment{notice = Just (fromMaybe Message.reloadedRC result)})
        | otherwise = opened environment{loading = False, notice = result}
    opened ready = case environment.opening of
        Just app ->
            Exception.try @Exception.SomeException (open ready app) >>= \case
                Right running -> pure (Just running)
                Left failure -> pure (Just ready{notice = Just (Text.pack (Exception.displayException failure))})
        Nothing -> pure (Just ready)
    forwarded environment' = case environment'.running of
        Just running -> feeding running (uncurry Resize environment'.size)
        Nothing -> pure (Just environment')
    feeding running input' =
        running.feed input' >>= \case
            Just running' -> pure (Just environment{running = Just running'})
            Nothing -> pure Nothing

-- | The app's view, or nothing, with the notice on the rows at the bottom.
view :: Int -> Int -> Environment -> View Path
view width height environment = base{layers = base.layers <> maybe [] noticeLayer environment.notice}
  where
    base = maybe View{layers = [], areas = [], cursor = Nothing, cursorLook = thinCursor, images = []} (\running -> running.draw width height) environment.running
    noticeLayer text =
        let rows = drop (length (Text.lines text) - height) (Text.lines text)
         in [Layer (Rectangle 0 (height - length rows) width (length rows)) [[Span plainStyle row] | row <- rows]]
