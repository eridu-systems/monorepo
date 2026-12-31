-- | Tests of what statements leave on the heap.
module MemorySpec (tests) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.STM qualified as STM
import Control.Monad qualified as Monad
import Data.Either qualified as Either
import Data.Text qualified as Text
import GHC.Stats qualified as Stats
import Replumb.REPL.Failure qualified as REPLFailure
import Support
import System.Mem qualified as Mem
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit qualified as HUnit

-- | The heap that statements leave behind, measured one after another, as live bytes are the process's (the suite runs with @-T@).
tests :: Tasty.TestTree
tests =
    Tasty.dependentTestGroup
        "statement heap"
        Tasty.AllFinish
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
        , HUnit.testCase "a function that a statement bound outlives collections" $ withLoaded rc \Loaded{repl} -> do
            let statement text = statementIn repl uninterrupted text >>= \outcome -> HUnit.assertBool (show outcome) (Either.isRight outcome)
            statement "weigh <- (\\sack -> sack `seq` pure (\\() -> sack)) (Text.replicate 1000 \"barley\")"
            Monad.replicateM_ 5 Mem.performMajorGC
            statement "Text.length (weigh ())"
        , HUnit.testCase "what an interrupted statement had made is given back" do
            withLoaded rc \Loaded{repl} -> do
                let live = Monad.replicateM_ 3 (Mem.performMajorGC >> Concurrent.threadDelay 100000) >> Stats.gcdetails_live_bytes . Stats.gc <$> Stats.getRTSStats
                before <- live
                -- as bytecode, as an object, and before there is a value
                Monad.forM_ ["sum (reverse (enumFrom (1 :: Integer)))", "sum (reverse [1 :: Integer ..])", "print (sum (reverse (enumFrom (1 :: Integer))))"] \endless -> do
                    interrupted <- (\elapsed -> STM.readTVar elapsed >>= STM.check) <$> STM.registerDelay 1500000
                    statementIn repl interrupted endless >>= \case
                        Left REPLFailure.Interrupted -> pure ()
                        other -> HUnit.assertFailure ("not interrupted: " <> show other)
                    after <- live
                    HUnit.assertBool (show (endless, before, after)) (after < before + 50000000)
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
