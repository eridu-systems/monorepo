-- | Reading a site at a person's pace.
module VisitsSpec (tests) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.MVar qualified as MVar
import Control.Monad qualified as Monad
import Data.Either (isLeft)
import Data.IORef qualified as IORef
import Data.Text (Text)
import GHC.Clock (getMonotonicTime)
import Merkavah.Web.Rendered (Pass (..), Rendered (..))
import Merkavah.Web.URL (URL, urlText)
import Merkavah.Web.Visits
import Site
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

page :: Int -> URL -> Rendered
page status url = Rendered{url = urlText url, status, html = "", pass = Pass{userAgent = "", cookies = []}}

-- | The tests of 'visit'.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Visits"
        [ HUnit.testCase "pages asked for at once are drawn one after another with a pause between, and each once" do
            visits <- newVisits
            times <- IORef.newIORef []
            let draw url = do
                    start <- getMonotonicTime
                    Concurrent.threadDelay 50_000
                    end <- getMonotonicTime
                    IORef.modifyIORef times ((start, end) :)
                    pure (Right (page 200 url))
            answers <- Monad.forM (["https://a.example/1", "https://a.example/2", "https://a.example/1"] :: [Text]) \url -> do
                answer <- MVar.newEmptyMVar
                answer <$ Concurrent.forkIO (visit Pace{pause = 0.2, keep = 60, patience = 10} visits (const True) draw (parsed url) >>= MVar.putMVar answer)
            mapM MVar.takeMVar answers >>= (@?= map (Right . page 200 . parsed) ["https://a.example/1", "https://a.example/2", "https://a.example/1"])
            IORef.readIORef times >>= \case
                [(start, _), (_, end)] -> HUnit.assertBool (show (start - end)) (start - end >= 0.2)
                others -> HUnit.assertFailure (show others)
        , HUnit.testCase "a page that isn't worth it isn't kept, nor a page for longer than said" do
            visits <- newVisits
            drawn <- IORef.newIORef (0 :: Int)
            let again status keep = visit Pace{pause = 0, keep, patience = 10} visits ((== 200) . (.status)) (\url -> Right (page status url) <$ IORef.modifyIORef drawn (+ 1)) (parsed "https://a.example/")
            mapM_ (uncurry again) [(403, 60), (200, 60), (200, 60), (200, 0)]
            IORef.readIORef drawn >>= (@?= 3)
        , HUnit.testCase "a turn that doesn't come in time is a failure, and one whose reader failed is the next one's" do
            visits <- newVisits
            begun <- MVar.newEmptyMVar
            let pace = Pace{pause = 0, keep = 60, patience = 0.1}
            reader <- Concurrent.forkIO (Monad.void (visit pace visits (const True) (\_ -> MVar.putMVar begun () >> Concurrent.threadDelay 60_000_000 >> pure (Left "")) (parsed "https://a.example/1")))
            MVar.takeMVar begun
            let other = visit pace visits (const True) (pure . Right . page 200) (parsed "https://a.example/2")
            other >>= HUnit.assertBool "had a turn" . isLeft
            Concurrent.killThread reader
            other >>= (@?= Right (page 200 (parsed "https://a.example/2")))
        ]
