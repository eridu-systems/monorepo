-- | Which agents get no answer from their model.
module RefusalsSpec (tests) where

import Control.Monad (void)
import Data.Time (LocalTime (..), TimeOfDay (..), ZonedTime (..), fromGregorian, utc)
import Kushim (Ledger, Mark)
import Kushim qualified
import Merkavah.Event
import Merkavah.Inference (Effort (..), Stop (..))
import Merkavah.Moment (Moment (..), instant)
import Merkavah.Refusals
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "agents without an answer"
        [ testCase "a fold that is refused again and again is one, from ten minutes on and until it is written" $ withLedger \ledger -> do
            let fold = "nammu/folds/kudur-1"
            answered' ledger "nammu" 0 (Stopped Finished)
            Kushim.transact ledger do
                Kushim.lookup "nammu" >>= mapM_ (Kushim.mark fold)
                void (Kushim.extend fold (began fold.name "nammu" (minute 1)))
            mapM_ (\at -> answered' ledger fold at (Rejected "too tall")) [1 .. 12]
            at' ledger 10 >>= (@?= [])
            at' ledger 12 >>= (@?= [Refusals{branch = fold, since = minute 1, why = "too tall"}])
            answered' ledger fold 13 (Stopped Finished)
            at' ledger 14 >>= (@?= [])
        , testCase "an agent whose requests fail is one, until something comes of a request or it is ended" $ withLedger \ledger -> do
            sent <- asks ledger "nammu" 0
            fails ledger "nammu" sent 0
            at' ledger 30 >>= (@?= [])
            fails ledger "nammu" sent 20
            -- a reader's mark is there too
            Kushim.transact ledger (Kushim.lookup "nammu" >>= mapM_ (Kushim.mark "nammu/wake/told"))
            at' ledger 30 >>= (@?= [Refusals{branch = "nammu", since = minute 0, why = "overloaded"}])
            at' ledger (20 + 24 * 60) >>= (@?= [])
            append ledger "nammu" (thinking sent (minute 31) "Counting")
            at' ledger 32 >>= (@?= [])
            fails ledger "nammu" sent 33
            length <$> at' ledger 34 >>= (@?= 1)
            append ledger "nammu" (ended (minute 35))
            at' ledger 36 >>= (@?= [])
        ]
  where
    withLedger action = withSystemTempDirectory "refusals" \directory -> Kushim.withLedger (directory </> "ledger.db") action
    at' ledger count = Kushim.transact ledger (refusals (instant (minute count)))
    append ledger branch = void . Kushim.transact ledger . Kushim.extend branch
    asks ledger branch at = Kushim.transact ledger (Kushim.extend branch (request (minute at) "claude" Low [] 0 []))
    fails ledger branch sent at = append ledger branch (failed sent (minute at) "overloaded")
    answered' :: Ledger -> Mark -> Int -> Ending -> IO ()
    answered' ledger branch at ending = asks ledger branch at >>= \sent -> append ledger branch (answered sent (minute at) ending Nothing Nothing)

-- | So many minutes after nine.
minute :: Int -> Moment
minute count = Moment (ZonedTime (LocalTime (fromGregorian 2026 12 (24 + days)) (TimeOfDay hours minutes 0)) utc)
  where
    (days, (hours, minutes)) = (`divMod` 60) <$> (9 * 60 + count) `divMod` (24 * 60)
