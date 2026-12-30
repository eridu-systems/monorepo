-- | Tests of what statements leave on the heap.
module MemorySpec (tests) where

import Data.Either qualified as Either
import Data.Text qualified as Text
import GHC.Stats qualified as Stats
import Support
import System.Mem qualified as Mem
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit qualified as HUnit

-- | The heap that statements leave behind, measured alone after every other test, as live bytes are the process's (the suite runs with @-T@).
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "statement heap"
        [ HUnit.testCase "live bytes stay flat over 200 statements of each kind" $ withLoaded rc \Loaded{repl} -> do
            let statement kind number = do
                    outcome <- statementIn repl uninterrupted (kind.text number)
                    HUnit.assertBool (kind.name <> ": " <> either show show outcome) (Either.isRight outcome == kind.succeeds)
                growth kind = do
                    times 20 (statement kind)
                    before <- liveBytes
                    times 200 (statement kind . (+ 20))
                    after <- liveBytes
                    pure (kind.name, after - before)
            grown <- traverse growth kinds
            HUnit.assertBool (unlines [name <> ": " <> show (bytes `div` 1024) <> " KB" | (name, bytes) <- grown]) (all ((< bound) . snd) grown)
        ]

data Kind = Kind {name :: String, succeeds :: Bool, text :: Int -> Text.Text}

kinds :: [Kind]
kinds =
    [ Kind{name = "plain expression", succeeds = True, text = \number -> number' number <> " * 2"}
    , Kind
        { name = "qualified import"
        , succeeds = True
        , text = \number -> let alias = "Map" <> number' (number `mod` 7) in "import Data.Map qualified as " <> alias <> "\n" <> alias <> ".size (" <> alias <> ".fromList [(" <> number' number <> ", ())])"
        }
    , Kind{name = "plain expression after imports", succeeds = True, text = \number -> number' number <> " + 1"}
    , Kind{name = "failing type check", succeeds = False, text = \number -> "True + " <> number' number}
    ]
  where
    number' = Text.pack . show

bound :: Int
bound = 4 * 1024 * 1024

liveBytes :: IO Int
liveBytes = do
    Mem.performMajorGC
    fromIntegral . Stats.gcdetails_live_bytes . Stats.gc <$> Stats.getRTSStats

times :: Int -> (Int -> IO ()) -> IO ()
times count action = go 1
  where
    go number
        | number > count = pure ()
        | otherwise = action number >> go (number + 1)
