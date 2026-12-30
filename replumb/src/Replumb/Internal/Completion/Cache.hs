{-# LANGUAGE NoOverloadedStrings #-}

-- | What completion works out from the session's scope, kept until the scope changes: the completer that compiling a literal's place gives, and the lists of names and modules. The scope is what the session imports and has bound (every name that GHC makes is new, so rebinding changes it too); loading a generation changes the packages as well, which 'forget' says.
module Replumb.Internal.Completion.Cache (
    Cache,
    newCache,
    forget,
    remembered,
) where

import Control.Monad.IO.Class (liftIO)
import Data.Dynamic (Dynamic, fromDynamic, toDyn)
import Data.IORef qualified as IORef
import Data.Map.Strict qualified as Map
import Data.Typeable (Typeable)
import Data.Word (Word64)
import GHC (Ghc, getContext)
import GHC.Core.InstEnv (instEnvElts, instanceDFunId)
import GHC.Driver.Env (hsc_IC)
import GHC.Driver.Monad (getSession)
import GHC.Runtime.Context (InteractiveContext (ic_instances, ic_tythings))
import GHC.Types.Name (NamedThing (getName), nameUnique)
import GHC.Types.Unique (getKey)
import GHC.Types.Var (varName)
import GHC.Utils.Outputable (ppr, showSDocUnsafe)

data Scope = Scope [String] [Word64] [Word64]
    deriving (Eq)

-- | Values by what they were worked out for, valid while the scope is the one they were worked out in.
newtype Cache = Cache (IORef.IORef (Maybe Scope, Map.Map String Dynamic))

-- | An empty cache.
newCache :: IO Cache
newCache = Cache <$> IORef.newIORef (Nothing, Map.empty)

-- | Drops everything, for a change of scope that the session doesn't show.
forget :: Cache -> IO ()
forget (Cache ref) = IORef.writeIORef ref (Nothing, Map.empty)

-- | The value under the key, worked out by the action if the scope has changed since any was kept or there is none.
remembered :: (Typeable a) => Cache -> String -> Ghc a -> Ghc a
remembered (Cache ref) key work = do
    now <- currentScope
    (kept, values) <- liftIO (IORef.readIORef ref)
    case fromDynamic =<< Map.lookup key values of
        Just value | kept == Just now -> pure value
        _ -> do
            value <- work
            liftIO (IORef.modifyIORef' ref \(was, earlier) -> (Just now, Map.insert key (toDyn value) (if was == Just now then earlier else Map.empty)))
            pure value

currentScope :: Ghc Scope
currentScope = do
    context <- getContext
    interactive <- hsc_IC <$> getSession
    pure
        ( Scope
            (map (showSDocUnsafe . ppr) context)
            (map (getKey . nameUnique . getName) (ic_tythings interactive))
            (map (getKey . nameUnique . varName . instanceDFunId) (instEnvElts (fst (ic_instances interactive))))
        )
