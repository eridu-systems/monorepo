-- | The commands that a person has for their agents.
module Main (main) where

import Ask (ask)
import Control.Concurrent.Async (wait, withAsync)
import Control.Monad (join, unless)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import Kushim (Mark (..))
import Kushim qualified
import Merkavah.Import (importAgent)
import Merkavah.Run (ledgerPath, withOwnLedger)
import Merkavah.Setup (Plan (..), agents, carryOut, lookAt, questions)
import Merkavah.Setup.Conversation qualified as Conversation
import Merkavah.Setup.Fetching (fetch)
import Merkavah.Setup.Program (Directories (..), compile, directories, run)
import Merkavah.Setup.Service (Systemd (..))
import Merkavah.Setup.Service qualified as Service
import Options.Applicative
import System.Directory (doesFileExist)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import Talk (talk)
import Window (coming, opened)

main :: IO ()
main =
    join . execParser . info ((commands <|> open <$> switch (long "continue" <> short 'c' <> help "Go on with the last conversation in this directory")) <**> helper) $
        progDesc "An agent in this directory. It is the program main.hs in ~/.config/merkavah. Without a command, a new conversation with it begins."
  where
    commands =
        hsubparser . foldMap (\(name, does, description) -> command name (info does (progDesc description))) $
            [ ("init", pure setup, "Set up your agent, or take this version for the one there is, in a window if there is a display")
            , ("chat", chat <$> strArgument (metavar "AGENT"), "Talk to an agent, here in the terminal. /code shows the code that it ran, and Ctrl-D leaves, and the agent goes on.")
            , ("check", pure (check (putStrLn "It compiles.")), "Compile main.hs, and say what is wrong with it")
            , ("restart", pure (check restarted), "Compile main.hs, and start the agents anew if it does")
            , ("run", pure run, "Run the agents, as their service does")
            , ("import", importing, "Append the events and folds of an agent of Merkavah 2 to a branch of its own. Run again, it appends what came since.")
            ]
    importing =
        bringOver
            <$> strArgument (metavar "DIRECTORY" <> help "The agent's .merkavah, or a copy of it, which is only read")
            <*> strArgument (metavar "LEDGER" <> help "The ledger's file")
            <*> strOption (long "branch" <> value "main" <> showDefault <> help "The branch")

open :: Bool -> IO ()
open goesOn = do
    here <- directories
    active <- Service.active
    isSetUp <- doesFileExist (here.configuration </> "main.hs")
    if
        | not isSetUp -> setup
        | not active -> converse here goesOn
        | otherwise -> do
            shows' <- opened here []
            unless shows' $
                agents (const True) >>= \case
                    [agent] -> talk agent
                    several -> Text.IO.putStrLn ("`merkavah chat AGENT` talks to one of them: " <> Text.intercalate ", " several)

-- | Talks to an agent that is there for this conversation alone.
converse :: Directories -> Bool -> IO ()
converse here goesOn = do
    compile here >>= either (\why -> Text.IO.putStrLn why >> exitFailure) (const (pure ()))
    place <- ledgerPath
    branch <- withOwnLedger place \ledger -> if goesOn then Conversation.latest ledger else Just <$> Conversation.new ledger
    case branch of
        Nothing -> Text.IO.putStrLn "There is no conversation in this directory yet. `merkavah` begins one." >> exitFailure
        Just branch' -> do
            shows' <- opened here ["on", Text.unpack branch'.name]
            unless shows' (Conversation.withAgentOn here branch' (talk branch'.name))

-- | Asks what there is to ask, and then begins a conversation. With a configuration that is there already, it only takes this version.
setup :: IO ()
setup = do
    here <- directories
    shows' <- opened here ["init"]
    if shows'
        then Text.IO.putStrLn "A window has opened, where all goes on. This terminal isn't needed any more."
        else do
            showing <- newIORef (const (pure ()))
            withAsync (fetch "rest" (\arrived -> readIORef showing >>= ($ arrived))) \fetching -> do
                (computer, plan) <- lookAt here >>= ask questions
                writeIORef showing (coming "Merkavah itself")
                wait fetching >>= orLeave
                putStrLn ""
                carryOut computer plan >>= orLeave
                case plan.new of
                    Nothing -> Text.IO.putStrLn "This version is the one in use now. `merkavah` begins a conversation."
                    Just _ -> do
                        Text.IO.putStrLn "Say what you want done, in this directory. `/code` shows the code that it ran. Ctrl-D ends the conversation, and the agent stops. `merkavah`, in any directory, begins a new one there.\n"
                        converse here False
  where
    orLeave = either (\why -> Text.IO.putStrLn ("\n" <> why <> "\n\nOnce that is put right, `merkavah init` goes on.") >> exitFailure) pure

chat :: Text -> IO ()
chat agent = do
    active <- Service.active
    unless active (Text.IO.putStrLn "Your agents don't run as a service now, so nobody answers unless `merkavah run` runs in another terminal.\n")
    talk agent

restarted :: IO ()
restarted = do
    systemd <- Service.systemd
    if systemd == Available then Service.restart else Text.IO.putStrLn (Service.missing systemd) >> exitFailure

bringOver :: FilePath -> FilePath -> Text -> IO ()
bringOver directory file branch = do
    (events, folds) <- Kushim.withLedger file \ledger -> importAgent directory ledger (Mark branch)
    putStrLn (show events <> " events, " <> show folds <> " folds")

check :: IO () -> IO ()
check next = directories >>= compile >>= either (\why -> Text.IO.putStrLn why >> exitFailure) (const next)
