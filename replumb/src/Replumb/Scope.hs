{-# LANGUAGE Trustworthy #-}

-- | Scopes of the session. Entering one saves the session's directory and variables for commands ("Replumb.Internal.Session"); 'exit' puts them back as they were, undoing what has changed since: packages from "Replumb.Nix", @cd@. They nest, and are the session's, not a thread's or a statement's: a statement that enters or leaves one does it for the statements after it. The process's environment is no part of a session, which many share: @setEnv@ changes it for all of them, and nothing here undoes it.
module Replumb.Scope (
    enter,
    exit,
    scopeDepth,
    onSessionEnd,
    keep,
    kept,
    statementOutput,
    variable,
    setVariables,
) where

import Control.Monad qualified as Monad
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.IO.Class qualified as MonadIO
import Data.IORef qualified as IORef
import Data.Map.Strict qualified as Map
import Data.Typeable (Typeable)
import Replumb.Internal.Session qualified as Session

-- | What leaving the session's last scope does.
onSessionEnd :: (MonadIO m) => IO () -> m ()
onSessionEnd action = MonadIO.liftIO (Session.currentSession >>= \session -> IORef.writeIORef session.ended action)

-- | Saves the session as it is, and puts the layer before its.
enter :: (MonadIO m) => Session.Layer -> m ()
enter added = MonadIO.liftIO do
    session <- Session.currentSession
    layer <- Session.sessionLayer
    frame <- Session.Frame layer <$> Session.workingDirectory
    IORef.modifyIORef' session.frames (frame :)
    Session.replaceSessionLayer (added <> layer)

-- | Leaves the latest scope, or where there is none, does what the host installed.
exit :: (MonadIO m) => m ()
exit = MonadIO.liftIO do
    session <- Session.currentSession
    IORef.readIORef session.frames >>= \case
        [] -> Monad.join (IORef.readIORef session.ended)
        Session.Frame{layer, workingDirectory} : earlier -> do
            IORef.writeIORef session.frames earlier
            Session.replaceSessionLayer layer
            Session.changeDirectory workingDirectory

-- | How many scopes the session is in: the session itself is the first.
scopeDepth :: (MonadIO m) => m Int
scopeDepth = MonadIO.liftIO (Session.currentSession >>= \session -> (+ 1) . length <$> IORef.readIORef session.frames)

-- | Keeps the value in the session, for a host's statements and threads to find with 'kept', one value of each type: what a host's window has that its statements need.
keep :: (MonadIO m, Typeable a) => a -> m ()
keep = MonadIO.liftIO . Session.keep

-- | The value of the type that the session keeps, if it does.
kept :: (MonadIO m, Typeable a) => m (Maybe a)
kept = MonadIO.liftIO Session.kept

-- | The output sink of the statement the calling thread belongs to, if it has one: how a host tells which statement started what a thread of it does.
statementOutput :: (MonadIO m) => m (Maybe Session.Sink)
statementOutput = MonadIO.liftIO (fmap (>>= (.output)) Session.current)

-- | A variable of the session's own environment, which @lookupEnv@ doesn't see where a process has many sessions.
variable :: (MonadIO m) => String -> m (Maybe String)
variable name = MonadIO.liftIO (Map.lookup name <$> Session.variables)

-- | Has the commands of this statement and later ones in the scope see the variables, over those of the same names.
setVariables :: (MonadIO m) => Map.Map String String -> m ()
setVariables added = MonadIO.liftIO (Session.sessionLayer >>= Session.replaceSessionLayer . (Session.Layer{directories = [], environment = added} <>))
