-- | Programs on a terminal of the shell's, which replumb's `[sh'|…|]` runs. The terminal they run on (`terminal`) is a pseudoterminal of ours whose output goes through an emulator, so that what a program draws, with carriage returns, colours, a cursor that moves, even a whole screen, is a screen the shell can show, and what is typed goes to the program. The shell hears of a program that starts (`Appeared`) and of its output (`Changed`), and reads the screen with `snapshot`.
module Hekhal.Internal.Shell.Attached (
    Attached,
    Event (..),
    Snapshot (..),
    terminal,
    begin,
    press,
    wheel,
    resize,
    snapshot,
    capture,
    release,
    takeScrollback,
) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar (MVar, modifyMVar_, newEmptyMVar, newMVar, readMVar, tryPutMVar, withMVar)
import Control.Concurrent.STM (TQueue, atomically, newTQueueIO, readTQueue, writeTQueue)
import Control.Exception (IOException, bracket, finally, try)
import Control.Monad (forever, unless, void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (fold)
import Data.IORef (IORef, atomicModifyIORef', atomicWriteIORef, newIORef, readIORef, writeIORef)
import Data.Maybe (isJust)
import Data.Text qualified as Text
import Replumb.Command qualified as Command
import Replumb.REPL (Sink (..))
import Replumb.Scope qualified as Scope
import System.IO (Handle, hClose, hFlush)
import System.Posix.IO (closeFd, fdToHandle)
import System.Timeout (timeout)

import Dub.Key (Key (..), Modifier (..))
import Hekhal.Internal.Terminal.Emulator (Emulator)
import Hekhal.Internal.Terminal.Emulator qualified as Emulator
import Hekhal.Internal.Terminal.Foreground qualified as Foreground
import Hekhal.Internal.Terminal.Link (Link)
import Hekhal.Internal.Terminal.Pty qualified as Pty
import Hekhal.Terminal.Screen (compose, transition)
import Hekhal.View (Layer (..), Rectangle (..), Span (..), Style (..), thinCursor)

-- | A program running on a terminal: the emulator that shows what it writes, and the pseudoterminal that it reads and writes through.
data Attached = Attached
    { emulator :: Emulator
    , sizeIt :: Int -> Int -> IO ()
    , started :: MVar ()
    , write :: ByteString -> IO ()
    , unseen :: IORef Bool
    , step :: MVar ()
    , typing :: IORef Bool
    , passing :: IORef Bool
    , link :: Maybe Link
    }

-- | What the shell is told: a program is about to start, for the statement whose sink's identity (`Replumb.Scope.statementOutput`) is the number, if it has one, which waits for `begin` to say how big its terminal is, and the terminal of one has new output.
data Event = Appeared (Maybe Int) Attached | Changed

-- | What a program's terminal shows at a moment: how it is, and the rows to show of its screen: those down to the last that has anything in it or the cursor, or all of them on the alternate screen, which is the whole window's.
data Snapshot = Snapshot {status :: Emulator.Status, rows :: [[Span]]}

-- | The terminal that commands run on, given to replumb (`Replumb.Command.useTerminal`): each runs on a new pseudoterminal, and `post` is told of it. It says @xterm-256color@, which libvterm is, and true colour.
terminal :: (Event -> IO ()) -> Command.Terminal
terminal post = Command.Terminal{variables = [("TERM", "xterm-256color"), ("COLORTERM", "truecolor")], within}
  where
    within run = bracket (Pty.open >>= \(master, slave) -> (,slave) <$> fdToHandle master) (hClose . fst) \(handle, slave) -> do
        emulator <- Emulator.new 24 80
        started <- newEmptyMVar
        written <- newTQueueIO
        alive <- newMVar True
        unseen <- newIORef False
        step <- newMVar ()
        typing <- newIORef True
        passing <- newIORef False
        link <- Scope.kept :: IO (Maybe Link)
        let attached = Attached{link, emulator, sizeIt = \rows columns -> withMVar alive (\open -> when open (Pty.resize slave rows columns)) >> Emulator.resize emulator rows columns, started, write = atomically . writeTQueue written, unseen, step, typing, passing}
        writing <- forkIO (writeFrom written handle)
        statement <- fmap (.identity) <$> Scope.statementOutput
        post (Appeared statement attached)
        void (timeout 5_000_000 (readMVar started))
        reading <- Async.async (readInto post attached handle)
        (run slave `finally` (modifyMVar_ alive (const (pure False)) >> closeFd slave)) `finally` (void (timeout 1_000_000 (Async.wait reading)) >> Async.cancel reading >> killThread writing)

readInto :: (Event -> IO ()) -> Attached -> Handle -> IO ()
readInto post attached handle = do
    chunk <- try @IOException (ByteString.hGetSome handle 65536)
    case chunk of
        Right bytes
            | not (ByteString.null bytes) -> do
                told <- withMVar attached.step \_ -> do
                    replies <- Emulator.feed attached.emulator bytes
                    unless (ByteString.null replies) (attached.write replies)
                    status <- Emulator.status attached.emulator
                    passing <- readIORef attached.passing
                    wantsIt <- readIORef attached.typing
                    case () of
                        _
                            | passing && status.alternate -> forwarded attached (forwardable bytes) >> pure False
                            | passing -> forwarded attached (forwardable (beforeLeaving bytes)) >> giveBack attached >> pure True
                            | status.alternate && wantsIt -> passThrough attached >> pure True
                            | otherwise -> pure True
                alreadyTold <- atomicModifyIORef' attached.unseen (\seen -> (told || seen, seen))
                when (told && not alreadyTold) (post Changed)
                threadDelay 10_000
                readInto post attached handle
        _ -> withMVar attached.step (\_ -> giveBack attached) >> post Changed

-- The terminal is on the alternate screen already, so the switches go, and the cursor stays steady.
forwardable :: ByteString -> ByteString
forwardable bytes = foldl replaced bytes (steadyCursor <> [(ByteString.append "\ESC[?" (ByteString.append mode (ByteString.singleton final)), "") | mode <- ["1049", "1047", "47", "12"], final <- [104, 108]])
  where
    steadyCursor = [(ByteString.concat ["\ESC[", shape, " q"], ByteString.concat ["\ESC[", steady, " q"]) | (shape, steady) <- [("", "2"), ("0", "2"), ("1", "2"), ("3", "4"), ("5", "6")]]
    replaced input (pattern', replacement) = case ByteString.breakSubstring pattern' input of
        (before, rest) | ByteString.null rest -> before
        (before, rest) -> before <> replacement <> replaced (ByteString.drop (ByteString.length pattern') rest) (pattern', replacement)

beforeLeaving :: ByteString -> ByteString
beforeLeaving bytes = case [ByteString.length before | pattern' <- ["\ESC[?1049l", "\ESC[?1047l", "\ESC[?47l"], let (before, rest) = lastBreak pattern' bytes, not (ByteString.null rest)] of
    [] -> bytes
    lengths -> ByteString.take (maximum lengths) bytes
  where
    lastBreak pattern' input = case ByteString.breakSubstring pattern' input of
        (before, rest) | ByteString.null rest -> (before, rest)
        (before, rest) -> let (more, rest') = lastBreak pattern' (ByteString.drop (ByteString.length pattern') rest) in if ByteString.null rest' then (before, rest) else (before <> pattern' <> more, rest')

passThrough :: Attached -> IO Bool
passThrough attached = do
    status <- Emulator.status attached.emulator
    rows <- screenRows attached.emulator status.rows
    let paint colors = fold (transition colors Nothing Nothing thinCursor (compose status.columns status.rows [Layer (Rectangle 0 0 status.columns status.rows) rows]) (if status.cursorVisible then Just (status.cursorColumn, status.cursorRow) else Nothing) status.cursorLook)
    engaged <- case attached.link of
        Just link -> Foreground.passThrough link paint >> pure True
        Nothing -> pure False
    writeIORef attached.passing engaged
    pure engaged

forwarded :: Attached -> ByteString -> IO ()
forwarded attached bytes = mapM_ (`Foreground.forward` bytes) attached.link

giveBack :: Attached -> IO ()
giveBack attached = do
    passing <- readIORef attached.passing
    when passing (mapM_ Foreground.giveBack attached.link >> writeIORef attached.passing False)

-- | What is typed goes to the program again: if it is on the alternate screen, the real terminal is passed through to it.
capture :: Attached -> IO ()
capture attached = withMVar attached.step \_ -> do
    writeIORef attached.typing True
    status <- Emulator.status attached.emulator
    passing <- readIORef attached.passing
    when (status.alternate && not passing) (void (passThrough attached))

-- | What is typed doesn't go to the program: the real terminal is the app's again.
release :: Attached -> IO ()
release attached = withMVar attached.step \_ -> writeIORef attached.typing False >> giveBack attached

writeFrom :: TQueue ByteString -> Handle -> IO ()
writeFrom queue handle = forever do
    bytes <- atomically (readTQueue queue)
    outcome <- try @IOException (ByteString.hPut handle bytes >> hFlush handle)
    either (const (pure ())) pure outcome

-- | Says how big the program's terminal is, in columns and rows, which lets it start: the program reads its size when it starts.
begin :: Attached -> Int -> Int -> IO ()
begin attached columns rows = resize attached columns rows >> void (tryPutMVar attached.started ())

-- | Gives the program's terminal a new size, which the program hears of.
resize :: Attached -> Int -> Int -> IO ()
resize attached columns rows = attached.sizeIt rows columns

-- | Sends the program a key, as its terminal has asked for keys to be sent; Control and j is a line feed, which the emulator would send as an escape sequence.
press :: Attached -> Key -> [Modifier] -> IO ()
press attached key modifiers
    | (key, modifiers) == (KChar 'j', [MCtrl]) = attached.write "\n"
    | otherwise = Emulator.press attached.emulator key modifiers >>= attached.write

-- | Turns the wheel over the program, at a column and a row of its terminal.
wheel :: Attached -> Int -> Int -> Int -> IO ()
wheel attached column row rows = Emulator.wheel attached.emulator column row rows >>= attached.write

-- | What the terminal shows now.
-- | What the terminal shows now. The shell is told of new output once until it has looked.
snapshot :: Attached -> IO Snapshot
snapshot attached = do
    atomicWriteIORef attached.unseen False
    status <- Emulator.status attached.emulator
    shown <- screenRows attached.emulator status.rows
    pure Snapshot{status, rows = if status.alternate then shown else take (usedRows status shown) shown}

screenRows :: Emulator -> Int -> IO [[Span]]
screenRows emulator count = go 0
  where
    go row
        | row >= count = pure []
        | otherwise = (:) <$> Emulator.screenRow emulator row <*> go (row + 1)

usedRows :: Emulator.Status -> [[Span]] -> Int
usedRows status rows = max 1 (max (status.cursorRow + 1) (lastUsed + 1))
  where
    lastUsed = last (-1 : [i | (i, row) <- zip [0 ..] rows, any drawn row])
    drawn span' = not (Text.all (== ' ') span'.text) || isJust span'.style.background || span'.style.inverse

-- | The lines that scrolled off the top of the screen, the oldest first, which are then no longer kept.
takeScrollback :: Attached -> IO [[Span]]
takeScrollback attached = Emulator.takeScrollback attached.emulator
