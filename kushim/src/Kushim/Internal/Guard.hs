-- | SQLite's authorizer, which it asks about each thing that a statement does as it compiles it.
module Kushim.Internal.Guard (guarded) where

import Control.Exception (bracket_)
import Control.Monad (void)
import Database.SQLite.Simple.Internal (Connection, connectionHandle)
import Database.SQLite3.Bindings.Types (CDatabase)
import Database.SQLite3.Direct (Database (..))
import Foreign.C (CInt (..))
import Foreign.Ptr (FunPtr, Ptr, nullFunPtr, nullPtr)

-- | Has the statements of the action do nothing but read, and that only the ledger's tables and JSON (@cbits\/authorize.c@).
guarded :: Connection -> IO a -> IO a
guarded connection = bracket_ (set authorize) (set nullFunPtr)
  where
    Database handle = connectionHandle connection
    set authorizer = void (setAuthorizer handle authorizer nullPtr)

foreign import ccall "&kushim_authorize" authorize :: FunPtr ()

foreign import ccall "sqlite3_set_authorizer" setAuthorizer :: Ptr CDatabase -> FunPtr () -> Ptr () -> IO CInt
