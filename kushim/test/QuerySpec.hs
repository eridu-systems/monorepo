-- | Tests of queries: conditions, links, kinds and what doesn't decode.
module QuerySpec (tests) where

import Control.Exception (SomeException, displayException, try)
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Kushim (Entry (..), Event (..), Ref (..), SQLData (..), Where (..))
import Kushim qualified
import Kushim.Where (Sql (..))
import Support hiding (withTestLedger)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: Opening -> TestTree
tests withTestLedger =
    testGroup
        "queries"
        [ testCase "a link is found by its field, however many are in it, and in the body" $ withTestLedger \ledger -> do
            target <- transact ledger (Kushim.extend "main" (note "target"))
            other <- transact ledger (Kushim.extend "main" (note "other"))
            let inBody = "as in " <> Kushim.written target <> ", and " <> Kushim.written other <> "."
            transact ledger do
                _ <- Kushim.extend "main" (note "about"){header = Map.singleton "about" (Kushim.written target)}
                _ <- Kushim.extend "main" (note "list"){header = Map.singleton "others" (Kushim.written other <> " " <> Kushim.written target)}
                _ <- Kushim.extend "main" (note inBody)
                pure ()
            let find field ref = texts <$> transact ledger (Kushim.query (Kushim.links field ref))
            find "about" target >>= (@?= ["about"])
            find "others" target >>= (@?= ["list"])
            find "others" other >>= (@?= ["list"])
            find "body" target >>= (@?= [inBody])
            find "about" other >>= (@?= [])
        , testCase "a text that only looks like a ref is kept and is no link" $ withTestLedger \ledger -> do
            let zeros count = Text.replicate count "0"
                odd' = [zeros 64, "ref:" <> zeros 63, "ref:" <> zeros 65, "ref:" <> Text.replicate 64 "A", "ref:"]
            refs <- transact ledger (mapM (Kushim.extend "main" . note) odd')
            texts <$> transact ledger (mapM Kushim.get refs) >>= (@?= odd')
            transact ledger (Kushim.query (Kushim.links "body" (Ref (zeros 64)))) >>= (@?= [])
        , testCase "a header comes back as it was, and is compared by a field's whole value" $ withTestLedger \ledger -> do
            let values = ["1", "é\"\n<", "", "$key"]
                with value = (note ""){header = Map.fromList [("value", value), ("$odd name", value), (".hidden", "x")]}
            refs <- transact ledger (mapM (Kushim.extend "main" . with) values)
            map (.event) <$> transact ledger (mapM Kushim.get refs) >>= (@?= map with values)
            let found name value = length <$> transact ledger (Kushim.query (Kushim.field name value))
            mapM (found "value") values >>= (@?= [1, 1, 1, 1])
            mapM (found "$odd name") values >>= (@?= [1, 1, 1, 1])
            found ".hidden" "x" >>= (@?= 4)
            found "missing" "" >>= (@?= 0)
        , testCase "newest and oldest take from what meets their condition, in order of arrival" $ withTestLedger \ledger -> do
            refs <- transact ledger (mapM (Kushim.extend "main" . note) ["a1", "b1", "a2", "b2", "a3"])
            _ <- transact ledger (Kushim.extend "main" (reply (refs !! 1)))
            let startsWithA = Where "body LIKE ?" [SQLText "a%"]
                find condition = texts <$> transact ledger (Kushim.query (notes' <> condition))
            find (Kushim.newest 2 startsWithA) >>= (@?= ["a2", "a3"])
            find (Kushim.oldest 2 startsWithA) >>= (@?= ["a1", "a2"])
            find (Kushim.newest 2 notes') >>= (@?= ["b2", "a3"])
            find (Kushim.newest 2 mempty <> startsWithA) >>= (@?= ["a3"])
            find (Kushim.newest 0 mempty) >>= (@?= [])
            find (Kushim.since (refs !! 2)) >>= (@?= ["b2", "a3"])
            find (Kushim.since (refs !! 0) <> startsWithA) >>= (@?= ["a2", "a3"])
            find (Kushim.from (refs !! 1) <> Kushim.upTo (refs !! 3)) >>= (@?= ["b1", "a2", "b2"])
        , testCase "a condition with OR keeps to itself" $ withTestLedger \ledger -> do
            transact ledger (mapM_ (Kushim.extend "main" . note) ["a", "b", "c"])
            let either' = Where "body = ? OR body = ?" [SQLText "a", SQLText "b"]
            transact ledger (Kushim.query (either' <> Where "body = ?" [SQLText "b"])) >>= (@?= ["b"]) . texts
            transact ledger (Kushim.query (replies <> either')) >>= (@?= [])
        , testCase "of a kind are only those, also in what counts, and of two kinds none" $ withTestLedger \ledger -> do
            ref <- transact ledger (Kushim.extend "main" (note "one"))
            _ <- transact ledger (Kushim.extend "main" (reply ref) >> Kushim.extend "main" (note "two") >> Kushim.extend "main" (reply ref))
            let kinds condition = map (.event.kind) <$> transact ledger (Kushim.query condition)
            kinds mempty >>= (@?= ["note", "reply", "note", "reply"])
            kinds replies >>= (@?= ["reply", "reply"])
            kinds (Kushim.newest 1 notes') >>= (@?= ["note"])
            kinds (Kushim.newest 1 mempty <> notes') >>= (@?= [])
            kinds (Kushim.newest 3 mempty <> notes') >>= (@?= ["note"])
            kinds (Kushim.newest 1 replies <> notes') >>= (@?= [])
            kinds (notes' <> replies) >>= (@?= [])
            kinds (Kushim.newest 1 notes' <> Kushim.oldest 1 notes') >>= (@?= [])
        , testCase "a condition can only read, and only the ledger" $ withTestLedger \ledger -> do
            _ <- transact ledger (Kushim.extend "main" (note "one"))
            for_ ["(SELECT count(*) FROM sqlite_master) > 0", "(SELECT count(*) FROM pragma_table_list) > 0", "load_extension('x')", "fts3_tokenizer('simple') > 0"] \sql ->
                (try (transact ledger (Kushim.query (Where (Sql sql) []))) :: IO (Either SomeException [Entry])) >>= \case
                    Left failure | any (`Text.isInfixOf` Text.pack (displayException failure)) ["not authorized", "is prohibited"] -> pure ()
                    other -> assertFailure (Text.unpack sql <> ": " <> either displayException (show . length) other)
        ]
