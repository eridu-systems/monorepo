-- | What is remembered of sites, and for how long.
module SitesSpec (tests) where

import Data.Time qualified as Time
import Merkavah.Web.Rendered (Pass (..))
import Merkavah.Web.Sites
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests of 'Sites'.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "sites"
        [ HUnit.testCase "a way is forgotten a day after the host's first, however often it is used" do
            let start = Time.UTCTime (Time.fromGregorian 2026 12 24) 0
                hours count = Time.addUTCTime (count * 3600) start
                sites = learn (hours 20) "a.example" Drawn (learn start "a.example" (With Untried pass) mempty)
            map (\count -> wayTo (hours count) "a.example" sites) [21, 24] @?= [Just Drawn, Nothing]
            wayTo start "b.example" sites @?= Nothing
        , HUnit.testCase "a pass that worked is renewed when it no longer does, and one that never did isn't tried again" do
            map (`afterDrawing` pass) [Nothing, Just (With Proven pass), Just (With Untried pass), Just Drawn] @?= [With Untried pass, With Untried pass, Drawn, Drawn]
        ]
  where
    pass = Pass{userAgent = "Chrome/1", cookies = []}
