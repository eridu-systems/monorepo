-- | The agents in a window: with `init` it begins with what sets them up, and with `on BRANCH` it has one conversation, whose agent stops when it is closed. Neither keeps the window's past.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, newMVar, putMVar, readMVar, swapMVar, takeMVar, threadDelay)
import Control.Exception (finally)
import Control.Monad (join)
import Data.Aeson (FromJSON, ToJSON)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Hekhal
import Hekhal.Widget (Here (..), Place, Some (..), Widget (..), action)
import Kushim (Mark (..))
import Merkavah.Pages (Branch (..), agents, linkTo)
import Merkavah.Run (ledgerPath, withOwnLedger)
import Merkavah.Setup qualified as Setup
import Merkavah.Setup.Conversation qualified as Conversation
import Merkavah.Setup.Program (Directories, directories)
import Setup (settingUp)
import System.Directory (XdgDirectory (XdgState), getXdgDirectory)
import System.Environment (getArgs)
import System.IO (hFlush, stdout)
import System.Posix.Signals (Handler (Ignore), installHandler, sigHUP)
import System.Posix.User (getEffectiveUserName)

main :: IO ()
main = do
    -- the terminal that it was opened from may be closed
    _ <- installHandler sigHUP Ignore Nothing
    here <- directories
    me <- Text.pack <$> getEffectiveUserName
    ledger <- ledgerPath
    let linkOf agent = linkTo Branch{ledger = Text.pack ledger, mark = Mark agent}
        common = defaultHekhal <> agents Conversation.called me [ledger] <> telling
    getArgs >>= \case
        ["init"] -> conversing here \begin -> windowed Nothing (common <> settingUp here (linkOf . (.name) <$> begin))
        ["on", branch] -> Conversation.withAgentOn here (Mark (Text.pack branch)) (windowed Nothing (common <> writing <> startAt (linkOf (Text.pack branch))))
        _ -> do
            directory <- getXdgDirectory XdgState "merkavah-window"
            begun <- Setup.agents (const True)
            windowed (Just directory) (common <> startAt (case begun of [agent] -> linkOf agent; _ -> "agents"))

-- | Gives what begins a conversation, whose agent runs until the action ends.
conversing :: Directories -> (IO Mark -> IO a) -> IO a
conversing here use = do
    over <- newEmptyMVar
    ended <- newMVar (pure ())
    let begin = do
            branch <- ledgerPath >>= \place -> withOwnLedger place Conversation.new
            done <- newEmptyMVar
            _ <- forkIO (Conversation.withAgentOn here branch (readMVar over) `finally` putMVar done ())
            branch <$ swapMVar ended (takeMVar done)
    use begin `finally` (putMVar over () >> join (readMVar ended))

data Opened = Opened
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Opened) where
    shown _ = Some Here
    actions _ = action "agents" [follow "agents"]

-- | Tells who started it once it is open. The first frame, which can fail too, is drawn by then.
telling :: Config
telling = key "<Spc>a" "agents" <> window Page{start = Opened, world = \_ -> threadDelay 500_000 >> putStrLn "open" >> hFlush stdout}
