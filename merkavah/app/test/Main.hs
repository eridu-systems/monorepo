-- | The @merkavah-app-spec@ suite: what is asked, after what was answered.
module Main (main) where

import Control.Monad (void)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Kushim (Entry (..), Mark (..), ofKind)
import Kushim qualified
import Merkavah.Agent (awaitOn)
import Merkavah.Run (tell)
import Merkavah.Setup
import Merkavah.Setup.Asking
import Merkavah.Setup.Conversation qualified as Conversation
import Merkavah.Setup.Program (Directories (..))
import Merkavah.Setup.Provider (Accepted (..), Local (..))
import Merkavah.Setup.Service (Confinement (..), Systemd (..))
import Merkavah.Setup.Staying (Staying (..), staying)
import System.Directory (getPermissions, setOwnerExecutable, setPermissions)
import System.Environment (setEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

main :: IO ()
main =
    defaultMain $
        testGroup
            "merkavah-app"
            [ testCase "what is there comes first, and is ticked" do
                ticked usual @?= [("Anthropic", False), ("OpenAI", False), ("OpenRouter", False), ("Another", False)]
                ticked usual{keys = ["OPENAI_API_KEY"], locals = [ollama]} @?= [("OpenAI", True), ("Ollama", True), ("Anthropic", False), ("OpenRouter", False), ("Another", False)]
            , testCase "a key for each that wants one" do
                next usual [Several ["Anthropic", "OpenAI"]] @?= "Your key for Anthropic"
                next usual{accepted = Map.fromList [anthropic]} [Several ["Anthropic", "OpenAI"]] @?= "Your key for OpenAI"
                next usual{accepted = Map.fromList [anthropic]} [Several ["Anthropic"]] @?= "nothing"
            , testCase "a key that is there is tried by itself, and another asked for if it doesn't do" do
                let there = usual{keys = ["ANTHROPIC_API_KEY"]}
                next there [Several ["Anthropic"]] @?= "Asking Anthropic …"
                next there{refused = Map.fromList [("Anthropic", "No credit.")]} [Several ["Anthropic"]] @?= "Your key for Anthropic"
            , testCase "a program on this computer wants nothing more" $ next usual{locals = [ollama]} [Several ["Ollama"]] @?= "nothing"
            , testCase "another has an address and a model" do
                next usual [Several ["Another"]] @?= "Where is it?"
                next usual [Several ["Another"], One "http://there/v1/"] @?= "Which model of theirs?"
                next usual [Several ["Another"], One "http://there/v1/", One "small"] @?= "Your key for small"
            , testCase "an agent that is there is only taken on" $ next usual{hasAgents = True} [] @?= "nothing"
            , testCase "to stay takes systemd" $ Text.take 27 (said staying known{systemd = Absent} []) @?= "This Linux runs without it."
            , testCase "a rule for AppArmor takes the password, and once it helps nothing more is asked of it" do
                let forbidden = known{confinement = Ignored, wantsRule = True, asksPassword = True}
                    yes = One "Yes, write the rule"
                said staying forbidden [] @?= "May your agent be shut in?"
                said staying forbidden [yes] @?= "Your password"
                said staying forbidden{asksPassword = False} [yes] @?= "Writing the rule …"
                said staying forbidden [One "No"] @?= "Start your agent without shutting it in?"
                said staying forbidden{triedRule = True, confinement = Confined} [yes] @?= "nothing"
                said staying forbidden{triedRule = True} [yes] @?= "Start your agent without shutting it in?"
            , testCase "in a conversation it is Merkavah, and a fork has its own name" do
                map (Conversation.called . Mark) ["work-1228-0835", "my-work-1228-0835-2", "scout", "scout-2", "main"] @?= ["Merkavah", "Merkavah", "scout", "scout-2", "main"]
            , testCase "an agent that dies says so on its branch, and is started again by who speaks there" $ withSystemTempDirectory "conversation" \directory -> do
                let program = directory </> "merkavah"
                    ledgerFile = directory </> "ledger.db"
                writeFile program ("#!/bin/sh\necho \"$MERKAVAH_BRANCH is lost\"\nexit 3\n")
                getPermissions program >>= setPermissions program . setOwnerExecutable True
                setEnv "MERKAVAH_PROGRAM" program
                setEnv "MERKAVAH_LEDGER" ledgerFile
                Kushim.withLedger ledgerFile \ledger -> do
                    branch <- Conversation.new ledger
                    let deaths count = snd <$> awaitOn ledger branch ((\found -> if length found == count then Just (map (.event.text) found) else Nothing) <$> Kushim.query (ofKind ".died"))
                        words' = "Your agent stopped by itself, with exit code 3.\n\nThe last that it wrote:\n" <> branch.name <> " is lost\n\nSay something, and it starts again."
                    seen <- timeout 20_000_000 $ Conversation.withAgentOn here{cache = directory} branch do
                        first <- deaths 1
                        void (tell ledger branch "ada" "Are you there?")
                        (first,) <$> deaths 2
                    seen @?= Just ([words'], [words', words'])
            ]
  where
    here = Directories "/c" "/p" "/s" "/k" "/m"
    usual = Computer{here, person = "ada", hasAgents = False, anthropic = "https://api.anthropic.com", keys = [], locals = [], accepted = mempty, refused = mempty}
    known = Staying{here, systemd = Available, confinement = Confined, wantsRule = False, asksPassword = False, triedRule = False}
    ollama = Local{called = "Ollama", url = "http://127.0.0.1:11434/v1", models = ["llama"]}
    anthropic = ("Anthropic", Accepted{url = "https://api.anthropic.com/v1", model = "claude-opus-5-6", key = Just "/p/anthropic-key"})

ticked :: Computer -> [(Text, Bool)]
ticked computer = case questions computer of
    Tick _ options _ -> [(option.called, isThere) | (option, isThere) <- options]
    _ -> []

next :: Computer -> [Answer] -> Text
next = said questions

-- | What is asked, said or done after these answers.
said :: (world -> Asking world a) -> world -> [Answer] -> Text
said asking world answers = case answered answers (asking world) of
    Answered _ -> "nothing"
    Choose question _ -> question.asks
    Tick question _ _ -> question.asks
    Write question _ _ -> question.asks
    Hide question _ -> question.asks
    Do what _ -> what
    Leave why -> why
