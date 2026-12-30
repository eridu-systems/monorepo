-- | Answers what "Computer" asks, for windows of any kind.
module Merkavah.Computer.Serve (serve) where

import Codec.Serialise (Serialise)
import Codec.Serialise qualified as Serialise
import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar qualified as MVar
import Control.Exception qualified as Exception
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT, throwE)
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.IORef qualified as IORef
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Clock (getMonotonicTime)
import Merkavah.Computer (Change (..), Method (..))
import Merkavah.Computer qualified as Computer
import Merkavah.Computer.Surface (Doing, Surface (..), perform, say)
import Network.HTTP.Types qualified as HTTP.Types
import Network.Socket (Socket)
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp

-- | A window, and what it said when it was last asked. Whoever acts on it has the text for as long.
data Held = Held {surface :: Surface, said :: MVar.MVar Text}

-- | Serves windows, given what opens one under a name, until nothing has been asked for so many seconds.
serve :: Double -> Socket -> (Text -> Doing (Text, Surface)) -> IO ()
serve patience listener opening = do
    windows <- IORef.newIORef Map.empty
    asked <- getMonotonicTime >>= IORef.newIORef
    asking <- IORef.newIORef (0 :: Int)
    let answering :: IO a -> IO a
        answering = Exception.bracket_ (count 1) (count (-1) >> getMonotonicTime >>= IORef.writeIORef asked)
        count change = IORef.atomicModifyIORef' asking \now -> (now + change, ())
        held :: Text -> (Held -> Doing answer) -> Doing answer
        held name action = liftIO (IORef.readIORef windows) >>= maybe (throwE "this window is closed: open another") action . Map.lookup name
        methods =
            Map.fromList
                [ on Computer.open \text -> do
                    (name, surface) <- opening text
                    said <- liftIO (MVar.newMVar "")
                    name <$ liftIO (IORef.atomicModifyIORef' windows \open -> (Map.insert name Held{surface, said} open, ()))
                , on Computer.text \name -> held name \window -> (.after) <$> changing window (\_ -> pure ())
                , on Computer.look \name -> held name (.surface.picture)
                , on Computer.act \(name, act) -> held name \window -> changing window (\before -> window.surface.settling (perform window.surface before act))
                , on Computer.close \name -> held name \window -> do
                    liftIO (IORef.atomicModifyIORef' windows \open -> (Map.delete name open, ()))
                    window.surface.close
                ]
        application request respond = answering do
            body <- Wai.consumeRequestBodyStrict request
            case Map.lookup (Text.concat (Wai.pathInfo request)) methods of
                Nothing -> respond (Wai.responseLBS HTTP.Types.status404 [] "")
                Just method -> method body >>= respond . Wai.responseLBS HTTP.Types.status200 []
        unused = do
            idle <- (-) <$> getMonotonicTime <*> IORef.readIORef asked
            busy <- IORef.readIORef asking
            if busy == 0 && idle >= patience then pure () else Concurrent.threadDelay 1_000_000 >> unused
    Async.race_ unused (Warp.runSettingsSocket Warp.defaultSettings listener application)

on :: (Serialise question, Serialise answer) => Method question answer -> (question -> Doing answer) -> (Text, ByteString.Lazy.ByteString -> IO ByteString.Lazy.ByteString)
on (Method method) answer = (method, \body -> Serialise.serialise <$> either (const (pure (Left "a question of another version"))) (attempt . answer) (Serialise.deserialiseOrFail body))
  where
    attempt doing = either (Left . Text.pack . Exception.displayException @Exception.IOException) id <$> Exception.try (runExceptT doing)

changing :: Held -> (Text -> Doing ()) -> Doing Change
changing window doing = do
    outcome <- liftIO (MVar.modifyMVar window.said \before -> either (\why -> (before, Left why)) (\after -> (after, Right Change{before, after})) <$> runExceptT (doing before >> say window.surface))
    either throwE pure outcome
