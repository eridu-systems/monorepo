-- | Runs kushim's test suite, or, with the arguments of a helper, one of the other processes that a test starts.
module Main (main) where

import BodySpec qualified
import FollowSpec qualified
import ForkSpec qualified
import IncludeSpec qualified
import ModeSpec qualified
import QuerySpec qualified
import RemoteSpec qualified
import RetrySpec qualified
import ServiceSpec qualified
import StreamSpec qualified
import Support (Opening, withServedLedger, withTestLedger)
import System.Environment (getArgs)
import Test.Tasty (TestTree, defaultMain, testGroup)
import TransactionSpec qualified

main :: IO ()
main =
    getArgs >>= \case
        ["append", path, name, number] -> TransactionSpec.appender path name (read number)
        ["reply", path] -> FollowSpec.replier path
        ["serve", path] -> ServiceSpec.server path
        _ ->
            defaultMain . testGroup "kushim" $
                [ testGroup "on a file" (inAnyLedger withTestLedger)
                , testGroup "over a socket" (inAnyLedger withServedLedger)
                , BodySpec.fileTests
                , ServiceSpec.tests
                , TransactionSpec.fileTests
                , RetrySpec.fileTests
                , FollowSpec.fileTests
                , RemoteSpec.tests
                , ModeSpec.tests
                , StreamSpec.tests
                ]

inAnyLedger :: Opening -> [TestTree]
inAnyLedger opening = [BodySpec.tests opening, TransactionSpec.tests opening, IncludeSpec.tests opening, QuerySpec.tests opening, ForkSpec.tests opening, RetrySpec.tests opening, FollowSpec.tests opening]
