-- | Programs on hidden screens, over the socket, as an agent uses them.
module ScreenSpec (tests) where

import Control.Concurrent.Async qualified as Async
import Control.Exception qualified as Exception
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Merkavah.Computer (Act (..), Place (..))
import Merkavah.Computer qualified as Computer
import Merkavah.Computer.Screen (withScreens)
import Merkavah.Computer.Serve (serve)
import Network.Socket qualified as Socket
import System.Environment qualified as Environment
import System.IO.Temp qualified as Temp
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | What opens a command line, and a directory for its files.
withDaemon :: (FilePath -> (Text -> IO Computer.Window) -> IO a) -> IO a
withDaemon action = do
    tools <- Environment.getEnv "MERKAVAH_SCREEN_TOOLS"
    Temp.withSystemTempDirectory "computer" \directory ->
        Exception.bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close \listener -> do
            let path = directory <> "/socket"
            Socket.bind listener (Socket.SockAddrUnix path)
            Socket.listen listener 5
            withScreens tools \opening -> Async.withAsync (serve 60 listener opening) \_ ->
                action directory \command -> Computer.ask path Computer.open command >>= either (HUnit.assertFailure . Text.unpack) (pure . Computer.Window path)

act :: Computer.Window -> Act -> IO Text
act window what = Computer.ask window.socket Computer.act (window.name, what) >>= either (HUnit.assertFailure . Text.unpack) (pure . (.after))

says :: Computer.Window -> IO Text
says window = Computer.ask window.socket Computer.text window.name >>= either (HUnit.assertFailure . Text.unpack) pure

has :: Text -> Text -> IO ()
has text part = HUnit.assertBool (show text) (part `Text.isInfixOf` text)

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Screen"
        [ HUnit.testCase "a form is filled in by words, and what the program did stays" do
            withDaemon \directory open -> do
                window <- open ("zenity --forms --title Rations --text 'A form' --add-entry Title --add-entry Jars --add-password Seal --add-combo City --combo-values 'Ur|Uruk|Kish' > " <> Text.pack directory <> "/out")
                said <- says window
                said `has` "Rations"
                _ <- act window (Fill "Title" "barley, 5 < 6 é")
                filled <- act window (Fill "Jars" "30")
                filled `has` "barley, 5 < 6 é"
                _ <- act window (Fill "Seal" "7clay")
                chosen <- act window (Fill "City" "Kish")
                chosen `has` "[choice City: Kish"
                ended <- act window (Click "OK")
                ended `has` "The program has ended."
                Text.IO.readFile (directory <> "/out") >>= (@?= "barley, 5 < 6 é|30|7clay|Kish\n")
        , HUnit.testCase "menus, boxes, keys and pixels of an editor" do
            withDaemon \directory open -> do
                let file = directory <> "/notes.txt"
                Text.IO.writeFile file "old\n"
                window <- open ("env GSETTINGS_BACKEND=memory XDG_CONFIG_HOME=" <> Text.pack directory <> " XDG_DATA_HOME=" <> Text.pack directory <> " mousepad " <> Text.pack file)
                says window >>= (`has` "old")
                _ <- act window (Click (At 640 400))
                typed <- act window (Press "<Ctrl-a>three jars<Return>of beer<Return>")
                typed `has` "three jars ⏎ of beer"
                menu <- act window (Click "File")
                menu `has` "[item Save]"
                _ <- act window (Click "Save")
                Text.IO.readFile file >>= (@?= "three jars\nof beer\n")
                _ <- act window (Click "Search")
                _ <- act window (Click "Find and Replace...")
                found <- act window (Fill "Search for" "three")
                found `has` "[field Search for: three"
                _ <- act window (Fill "Replace with" "nine")
                _ <- act window (Click "Replace all in")
                replaced <- act window (Click "Replace All")
                replaced `has` "nine jars ⏎ of beer"
                picture <- Computer.ask window.socket Computer.look window.name
                either (const "") (ByteString.take 4) picture @?= "\x89PNG"
        , HUnit.testCase "a program that tells of its window by AccessKit is used by its words, too" do
            withDaemon \directory open -> do
                window <- open ("env XDG_STATE_HOME=" <> Text.pack directory <> " hk --try-window")
                says window >>= (`has` "Make the window larger and smaller.")
                filled <- act window (Fill "you" "nine sacks")
                filled `has` "[field you: nine sacks, focused]"
        , HUnit.testCase "a page in Chromium gets every key as it was typed" do
            withDaemon \directory open -> do
                Text.IO.writeFile (directory <> "/page.html") "<textarea autofocus aria-label=Seen></textarea>"
                window <- open ("chromium --no-sandbox --kiosk --ozone-platform=wayland --force-renderer-accessibility --no-first-run --disable-gpu --user-data-dir=" <> Text.pack directory <> "/profile file://" <> Text.pack directory <> "/page.html")
                let every = Text.pack ['!' .. '~'] <> " é水ż é"
                filled <- act window (Fill "Seen" every)
                filled `has` ("[field Seen: " <> every)
        , HUnit.testCase "a program that asks whether somebody wants to know what its windows say is told so" do
            tools <- Environment.getEnv "MERKAVAH_SCREEN_TOOLS"
            withDaemon \_ open -> do
                said <- open (Text.pack tools <> "/bin/dbus-send --session --print-reply --dest=org.a11y.Bus /org/a11y/bus org.freedesktop.DBus.Properties.Get string:org.a11y.Status string:IsEnabled 2>&1; exit 1") >>= says
                said `has` "boolean true"
        , HUnit.testCase "a program that doesn't start says why" do
            withDaemon \_ open -> do
                open "echo no barley >&2; exit 3" >>= says >>= (@?= "The program has ended.\nIt said: no barley\n")
        ]
