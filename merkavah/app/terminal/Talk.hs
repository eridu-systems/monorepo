-- | Talking to one of the agents on the user's ledger.
module Talk (talk) where

import Control.Monad (when)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Kushim (Mark (..))
import Kushim qualified
import Merkavah.Run (ledgerPath, withOwnLedger)
import Merkavah.Setup.Conversation (called)
import Merkavah.Terminal (chat)
import System.Posix.User (getEffectiveUserName)

-- | Talks to the agent of this name, once there is one.
talk :: Text -> IO ()
talk agent = do
    person <- Text.pack <$> getEffectiveUserName
    place <- ledgerPath
    withOwnLedger place \ledger -> do
        there <- Kushim.transact ledger (Kushim.lookup branch)
        others <- map (.name) . Map.keys <$> Kushim.transact ledger Kushim.marks
        when (isNothing there) (Text.putStrLn ("Waiting for " <> agent <> " to start …" <> if null others then "" else " Those there are: " <> Text.intercalate ", " others <> "."))
        Kushim.transact ledger (Kushim.lookup branch >>= maybe Kushim.retry (const (pure ()))) >> chat ledger person (called branch) branch
  where
    branch = Mark agent
