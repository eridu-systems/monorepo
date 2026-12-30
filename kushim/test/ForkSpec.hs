-- | Tests of forks, and of reading as of a ref.
module ForkSpec (tests) where

import Control.Exception (try)
import Control.Monad (forM)
import Data.Text qualified as Text
import Kushim (LedgerError (..), Ref (..), Where (..))
import Kushim qualified
import Support hiding (withTestLedger)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (forAll, ioProperty, testProperty, withMaxSuccess, (===))

tests :: Opening -> TestTree
tests withTestLedger =
    testGroup
        "forks"
        [ testCase "at a ref, a query sees it and what came before it on its branch" $ withTestLedger \ledger -> do
            let append name text = transact ledger (Kushim.extend name (note text))
                asOf ref = texts <$> transact ledger (Kushim.at ref >> Kushim.query mempty)
            first <- append "main" "first"
            second <- append "main" "second"
            transact ledger (Kushim.mark "fork" first)
            forked <- append "fork" "forked"
            third <- append "main" "third"
            again <- append "fork" "again"
            asOf first >>= (@?= ["first"])
            asOf second >>= (@?= ["first", "second"])
            asOf third >>= (@?= ["first", "second", "third"])
            asOf forked >>= (@?= ["first", "forked"])
            asOf again >>= (@?= ["first", "forked", "again"])
            transact ledger (Kushim.query mempty) >>= (@?= ["first", "second", "forked", "third", "again"]) . texts
        , testCase "what a query gives at a ref doesn't change, whatever is appended" $ withTestLedger \ledger -> do
            let condition = Kushim.newest 2 mempty
            ref <- transact ledger (last <$> mapM (Kushim.extend "main" . note) ["a", "b", "c"])
            let asOf = transact ledger (Kushim.at ref >> Kushim.query condition)
            before <- asOf
            texts before @?= ["b", "c"]
            transact ledger (Kushim.mark "fork" ref >> mapM_ (\name -> Kushim.extend name (note (Text.pack (show name)))) ["main", "fork", "main"])
            asOf >>= (@?= before)
        , testCase "at counts from where it is in the transaction, and the last one holds" $ withTestLedger \ledger -> do
            first <- transact ledger (Kushim.extend "main" (note "first"))
            second <- transact ledger (Kushim.extend "main" (note "second"))
            seen <- transact ledger do
                everything <- Kushim.query mempty
                Kushim.at first
                early <- Kushim.query mempty
                Kushim.at second
                late <- Kushim.query mempty
                pure (map texts [everything, early, late])
            seen @?= [["first", "second"], ["first"], ["first", "second"]]
        , testCase "a condition can ask for the marks, also at a ref" $ withTestLedger \ledger -> do
            first <- transact ledger (Kushim.extend "main" (note "first"))
            transact ledger (Kushim.mark "fork" first)
            forked <- transact ledger (Kushim.extend "fork" (note "forked"))
            _ <- transact ledger (Kushim.extend "main" (note "second"))
            let marked = Where "position IN (SELECT position FROM mark)" []
            transact ledger (Kushim.query marked) >>= (@?= ["forked", "second"]) . texts
            transact ledger (Kushim.at forked >> Kushim.query marked) >>= (@?= ["forked"]) . texts
        , testCase "a branch that left its line many times is seen whole and in order" $ withTestLedger \ledger -> do
            ends <- forM [1 .. 30 :: Int] \turn -> do
                kept <- transact ledger (Kushim.extend "main" (note (Text.pack (show turn))))
                _ <- transact ledger (Kushim.extend "main" (note "left"))
                kept <$ transact ledger (Kushim.mark "main" kept)
            let numbers = map (Text.pack . show)
                asOf condition = texts <$> transact ledger (Kushim.at (last ends) >> Kushim.query condition)
            asOf mempty >>= (@?= numbers [1 .. 30 :: Int])
            asOf (Kushim.newest 25 mempty) >>= (@?= numbers [6 .. 30 :: Int])
            asOf (Kushim.oldest 3 mempty) >>= (@?= numbers [1 .. 3 :: Int])
        , testCase "at a ref that isn't there throws" $ withTestLedger \ledger -> do
            let nowhere = Ref (Text.replicate 64 "0")
            try (transact ledger (Kushim.at nowhere)) >>= (@?= Left (UnknownRef nowhere))
        , testProperty "at any event of any tree, a query sees the events on the way to it" $ withMaxSuccess 30 $ forAll tree \parents -> ioProperty $ withTestLedger \ledger -> do
            entries <- grow ledger parents
            seen <- mapM (\(ref, _) -> transact ledger (Kushim.at ref >> ((,) . texts <$> Kushim.query mempty <*> (texts <$> Kushim.query (Kushim.newest 1 mempty))))) entries
            pure (seen === [(way, take 1 (reverse way)) | (_, way) <- entries])
        ]
