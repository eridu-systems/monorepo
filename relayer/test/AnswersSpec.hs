-- | The file of the model's answers that Gemini conversations are seeded with.
module AnswersSpec (tests) where

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.Bits ((.&.))
import Data.Time qualified as Time
import Fixture
import Relayer.Antigravity.Answers qualified as Answers
import Relayer.Antigravity.Conversation (Row (..))
import Relayer.Prefix qualified as Prefix
import System.FilePath ((</>))
import System.IO.Temp qualified as Temp
import System.Posix.Files qualified as Files
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "answers"
        [ HUnit.testCase "an answer is found once the file is opened again, by its prefix alone, and only the owner can read the file" $ withFile \file -> do
            [_, asked, answered] <- prefixesOf [user "one", assistant "two"]
            Answers.withAnswers file \answers -> Answers.keep answers (at 0) [asked, answered] rows
            Answers.withAnswers file \answers -> do
                Answers.find answers answered >>= (@?= rows)
                Answers.find answers asked >>= (@?= [])
            mode <- Files.fileMode <$> Files.getFileStatus file
            mode .&. 0o777 @?= 0o600
        , HUnit.testCase "an answer that is unused is forgotten, and a later answer of its conversation is a use of it" $ withFile \file -> do
            [_, first, second, third, fourth] <- prefixesOf [user "one", assistant "two", user "three", assistant "four"]
            [_, _, other] <- prefixesOf [user "another", assistant "answer"]
            Answers.withAnswers file \answers -> do
                Answers.keep answers (at 0) [first, second] rows
                Answers.keep answers (at 1) [other] rows
                Answers.keep answers (at 10) [first, second, third, fourth] rows
                Answers.forgetUnusedSince answers (at 5)
                mapM (Answers.find answers) [second, fourth, other] >>= (@?= [rows, rows, []])
        ]

withFile :: (FilePath -> IO a) -> IO a
withFile action = Temp.withSystemTempDirectory "relayer-answers" \directory -> action (directory </> "answers.db")

rows :: [Row]
rows = [Row{stepType = 15, status = 3, errorDetails = Nothing, payload = "\0\255"}, Row{stepType = 132, status = 7, errorDetails = Just "why", payload = "two"}]

at :: Double -> Time.UTCTime
at offset = Time.addUTCTime (realToFrac offset) (Time.UTCTime (Time.fromGregorian 2026 12 21) 0)

prefixesOf :: [Aeson.Value] -> IO [Prefix.Hash]
prefixesOf messages = either fail (pure . init . Prefix.prefixes) (Aeson.Types.parseEither Aeson.parseJSON (geminiConversation (messages <> [user "last"])))
