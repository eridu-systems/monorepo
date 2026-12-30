-- | Programs with windows, each on a hidden Wayland screen of its own: sway, drawn without a GPU.
module Merkavah.Computer.Screen (withScreens) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar qualified as MVar
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (except, throwE)
import DBus qualified
import DBus.Client qualified as DBus.Client
import Data.Aeson ((.!=), (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.Aeson.Types qualified as Aeson.Types
import Data.Bifunctor (first)
import Data.ByteString qualified as ByteString
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Text.IO.Utf8 qualified as Text.IO
import Merkavah.Computer.Keys (Key (..), Modifier (..), Stroke (..))
import Merkavah.Computer.Screen.Accessibility qualified as Accessibility
import Merkavah.Computer.Screen.Devices (Devices (..), withDevices)
import Merkavah.Computer.Surface (Doing, Grip (..), Surface (..), clicking, settled)
import Merkavah.Computer.Words (Kind (..), Thing (..))
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as Socket.ByteString
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.IO qualified as IO
import System.IO.Temp qualified as Temp
import System.Posix.Signals qualified as Signals
import System.Process qualified as Process
import System.Timeout qualified as Timeout

-- | What opens a command line as a window of a name, given the directory of sway, grim, dbus and at-spi2-core. All of them end with the action.
withScreens :: FilePath -> ((Text -> Doing (Text, Surface)) -> IO a) -> IO a
withScreens tools action = do
    screens <- IORef.newIORef []
    let opening command = do
            opened <- liftIO MVar.newEmptyMVar
            closed <- liftIO MVar.newEmptyMVar
            screen <- liftIO (Async.async (withScreen tools command \surface -> MVar.putMVar opened surface >> MVar.takeMVar closed))
            number <- liftIO (IORef.atomicModifyIORef' screens \before -> (screen : before, length before + 1))
            surface <- liftIO (Async.race (Async.waitCatch screen) (MVar.takeMVar opened)) >>= either (throwE . either (Text.pack . Exception.displayException) (const "it closed")) pure
            surface.settling (awaited surface 100)
            pure (Text.pack (show number), surface{close = liftIO (MVar.tryPutMVar closed () >> Monad.void (Async.waitCatch screen))})
    action opening `Exception.finally` (IORef.readIORef screens >>= Async.mapConcurrently_ Async.cancel)
  where
    -- Its first window, for 20 seconds at most.
    awaited :: Surface -> Int -> Doing ()
    awaited surface tries = do
        heading <- surface.heading
        Monad.when (Text.null heading && tries > 0) (liftIO (Concurrent.threadDelay 200_000) >> awaited surface (tries - 1))

size :: (Int, Int)
size = (1280, 800)

withScreen :: FilePath -> Text -> (Surface -> IO a) -> IO a
withScreen tools command action =
    Temp.withSystemTempDirectory "screen" \directory -> do
        inherited <- Map.fromList <$> Environment.getEnvironment
        let bus = "unix:path=" <> directory <> "/bus"
            environment =
                Map.toList $
                    Map.fromList
                        [ ("XDG_RUNTIME_DIR", directory)
                        , ("WAYLAND_DISPLAY", "wayland-1")
                        , ("SWAYSOCK", directory <> "/sway")
                        , ("DBUS_SESSION_BUS_ADDRESS", bus)
                        , ("AT_SPI_BUS_ADDRESS", bus)
                        , ("QT_LINUX_ACCESSIBILITY_ALWAYS_ON", "1")
                        , ("GDK_BACKEND", "wayland")
                        , ("QT_QPA_PLATFORM", "wayland")
                        , ("GSK_RENDERER", "cairo")
                        , ("LIBGL_ALWAYS_SOFTWARE", "1")
                        , ("GSETTINGS_BACKEND", "memory")
                        , ("WLR_BACKENDS", "headless")
                        , ("WLR_RENDERER", "pixman")
                        ]
                        <> foldr Map.delete inherited ["DISPLAY", "GTK_A11Y", "NO_AT_BRIDGE", "DBUS_STARTER_ADDRESS", "NIRI_SOCKET"]
            running name arguments = withProgram environment (directory <> "/" <> name <> ".log") (tools <> "/bin/" <> name) arguments
            drawn = Process.withCreateProcess (Process.proc (tools <> "/bin/grim") ["-"]){Process.env = Just environment, Process.std_out = Process.CreatePipe} \_ output _ process ->
                maybe (pure "") ByteString.hGetContents output <* Process.waitForProcess process
        Text.IO.writeFile (directory <> "/bus.conf") (busSettings tools directory)
        Text.IO.writeFile (directory <> "/sway.conf") swaySettings
        running "dbus-daemon" ["--nofork", "--config-file=" <> directory <> "/bus.conf"] \_ -> do
            appears (directory <> "/bus")
            address <- maybe (ioError (userError "the bus has no address")) pure (DBus.parseAddress bus)
            Exception.bracket (DBus.Client.connect address) DBus.Client.disconnect \client -> do
                listening client bus
                running "sway" ["--config", directory <> "/sway.conf"] \_ -> do
                    appears (directory <> "/wayland-1")
                    withDevices (directory <> "/wayland-1") size \devices -> do
                        let output = directory <> "/program.log"
                        withProgram environment output "/bin/sh" ["-c", Text.unpack command] \program ->
                            action (surfaceOf client devices (treeOf (directory <> "/sway")) drawn (gone program output))
  where
    gone program output = Process.getProcessExitCode program >>= mapM \_ -> Text.takeEnd 1000 . Text.strip . Text.Encoding.decodeUtf8Lenient <$> ByteString.readFile output

-- | Tells programs on the bus that somebody wants to know what their windows say, and where, as at-spi's launcher does. Those that use AccessKit ask.
listening :: DBus.Client.Client -> String -> IO ()
listening client bus = do
    DBus.Client.export client "/org/a11y/bus" DBus.Client.defaultInterface{DBus.Client.interfaceName = "org.a11y.Bus", DBus.Client.interfaceMethods = [DBus.Client.autoMethod "GetAddress" (pure bus :: IO String)]}
    DBus.Client.export client "/org/a11y/bus" DBus.Client.defaultInterface{DBus.Client.interfaceName = "org.a11y.Status", DBus.Client.interfaceProperties = [DBus.Client.readOnlyProperty name (pure True) | name <- ["IsEnabled", "ScreenReaderEnabled"]]}
    Monad.void (DBus.Client.requestName client "org.a11y.Bus" [])

appears :: FilePath -> IO ()
appears path = Timeout.timeout 10_000_000 go >>= maybe (ioError (userError (path <> " doesn't appear"))) pure
  where
    go = Directory.doesPathExist path >>= \there -> Monad.unless there (Concurrent.threadDelay 20_000 >> go)

-- | Runs it, and all that it starts, for as long as the action takes.
withProgram :: [(String, String)] -> FilePath -> FilePath -> [String] -> (Process.ProcessHandle -> IO a) -> IO a
withProgram environment output program arguments action =
    IO.withFile output IO.WriteMode \handle -> IO.withFile "/dev/null" IO.ReadMode \nothing ->
        Exception.bracket (start nothing handle) end \(process, _) -> action process
  where
    start nothing handle = do
        (_, _, _, process) <- Process.createProcess (Process.proc program arguments){Process.env = Just environment, Process.std_in = Process.UseHandle nothing, Process.std_out = Process.UseHandle handle, Process.std_err = Process.UseHandle handle, Process.create_group = True}
        (process,) <$> Process.getPid process
    end (process, group) = do
        mapM_ (signalled Signals.sigTERM) group
        _ <- Timeout.timeout 2_000_000 (Process.waitForProcess process)
        mapM_ (signalled Signals.sigKILL) group
        Monad.void (Process.waitForProcess process)
    signalled signal group = Monad.void (Exception.try @Exception.IOException (Signals.signalProcessGroup signal group))

-- | A window, as sway has it.
data Placed = Placed {title :: Text, left, top :: Int, focused :: Bool}

-- | Sway's tree of what is on its screen, as JSON, by its IPC.
treeOf :: FilePath -> IO ByteString.ByteString
treeOf path =
    Exception.bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close \socket -> do
        Socket.connect socket (Socket.SockAddrUnix path)
        Socket.ByteString.sendAll socket ("i3-ipc\0\0\0\0" <> getTree)
        header <- received socket 14
        received socket (ByteString.foldr (\byte above -> above * 256 + fromIntegral byte) 0 (ByteString.take 4 (ByteString.drop 6 header)))
  where
    getTree = "\4\0\0\0"
    received socket count
        | count <= 0 = pure ""
        | otherwise = do
            part <- Socket.ByteString.recv socket count
            Monad.when (ByteString.null part) (ioError (userError "the screen has ended"))
            (part <>) <$> received socket (count - ByteString.length part)

placed :: Aeson.Value -> Aeson.Types.Parser [Placed]
placed = Aeson.withObject "node" \node -> do
    below <- (<>) <$> node .:? "nodes" .!= [] <*> node .:? "floating_nodes" .!= []
    inside <- concat <$> mapM placed below
    if not (Aeson.KeyMap.member "pid" node)
        then pure inside
        else do
            place <- node .: "rect"
            window <- Placed . Maybe.fromMaybe "" <$> node .:? "name" <*> place .: "x" <*> place .: "y" <*> node .: "focused"
            pure (window : inside)

surfaceOf :: DBus.Client.Client -> Devices -> IO ByteString.ByteString -> IO ByteString.ByteString -> IO (Maybe Text) -> Surface
surfaceOf client devices tree drawn gone = surface
  where
    surface = Surface{heading, things, picture, pointer, stroke, go, settling, close = pure ()}
    windows = do
        shown <- liftIO tree >>= except . first Text.pack . (Aeson.Types.parseEither placed Monad.<=< Aeson.eitherDecodeStrict)
        ended <- if null shown then liftIO gone else pure Nothing
        pure (maybe (Right shown) Left ended)
    current shown = List.find (.focused) shown `orElse` Maybe.listToMaybe shown
    orElse this that = maybe that Just this
    heading = either (const "The program has ended.") (maybe "" (\window -> if Text.null window.title then "(a window without a title)" else window.title) . current) <$> windows
    things = windows >>= either (pure . block . map (line . ("It said: " <>)) . someLines) thingsOf
    someLines said = if Text.null said then ["nothing"] else Text.lines said
    block children = Thing{kind = Block, name = "", states = [], grip = nowhere, children}
    line words' = block [Thing{kind = Plain, name = words', states = [], grip = nowhere, children = []}]
    thingsOf shown = do
        told <- liftIO (Accessibility.windows client)
        let inside (title, thing) = block ([line ("# " <> title) | length told > 1] <> [gripOf (List.find ((== title) . (.title)) shown `orElse` current shown) <$> thing])
        pure (block (map inside told))
    nowhere = Grip{point = pure Nothing, click = throwE "it can't be clicked", fill = const (throwE "it can't be written in")}
    gripOf window object = Grip{point, click, fill}
      where
        point = fmap (\(x, y) -> (x + maybe 0 (.left) window, y + maybe 0 (.top) window)) <$> liftIO (Accessibility.middle client object)
        byPointer = point >>= maybe (throwE "the program doesn't tell how to click it: click its pixel in `look`") (clicking surface)
        click = liftIO (Accessibility.press client object) >>= \pressed -> Monad.unless pressed byPointer
        fill text =
            liftIO (Accessibility.put client object text) >>= \case
                Accessibility.There -> pure ()
                Accessibility.Chosen strokes -> mapM_ stroke strokes
                Accessibility.Refused why -> throwE why
                Accessibility.Untold -> typed text
        typed text = do
            taken <- liftIO (Accessibility.focus client object)
            Monad.unless taken byPointer
            stroke (Stroke [Ctrl] (Character 'a'))
            stroke (Stroke [] BackSpace)
            Monad.forM_ (Text.unpack text) \character -> stroke (Stroke [] (if character == '\n' then Return else Character character))
    picture = liftIO drawn
    pointer place kind = liftIO (devices.pointer place kind)
    stroke = liftIO . devices.stroke
    go _ = throwE "a program has no address: `run` opens another"
    settling doing = doing >> settled surface (pure False)

swaySettings :: Text
swaySettings =
    Text.unlines
        [ "output * resolution " <> Text.pack (show (fst size)) <> "x" <> Text.pack (show (snd size))
        , "default_border none"
        , "default_floating_border none"
        , "xwayland disable"
        ]

-- | One bus is the session's and AT-SPI's: at-spi's own launcher needs systemd.
busSettings :: FilePath -> FilePath -> Text
busSettings tools directory =
    Text.unlines
        [ "<!DOCTYPE busconfig PUBLIC \"-//freedesktop//DTD D-Bus Bus Configuration 1.0//EN\" \"http://www.freedesktop.org/standards/dbus/1.0/busconfig.dtd\">"
        , "<busconfig><type>session</type><auth>EXTERNAL</auth>"
        , "<listen>unix:path=" <> Text.pack directory <> "/bus</listen>"
        , "<servicedir>" <> Text.pack tools <> "/share/dbus-1/accessibility-services</servicedir>"
        , "<policy context=\"default\"><allow send_destination=\"*\" eavesdrop=\"true\"/><allow eavesdrop=\"true\"/><allow own=\"*\"/></policy>"
        , "</busconfig>"
        ]
