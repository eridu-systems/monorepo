-- | The @merkavah-spec@ suite, with live tests if the environment names a server.
module Main (main) where

import AgentSpec qualified
import BecomeSpec qualified
import BrowserSpec qualified
import ChannelSpec qualified
import ChromiumSpec qualified
import CutSpec qualified
import Data.Text qualified as Text
import DirectorySpec qualified
import DiscordSpec qualified
import EngineSpec qualified
import FeedSpec qualified
import FetchSpec qualified
import ForkSpec qualified
import GHC.IO.Encoding qualified as Encoding
import HTMLSpec qualified
import ImportSpec qualified
import InferSpec qualified
import KeysSpec qualified
import MetadataSpec qualified
import MovementSpec qualified
import PDFSpec qualified
import PointingSpec qualified
import RedditSpec qualified
import RefusalsSpec qualified
import RosterSpec qualified
import SavedSpec qualified
import ScreenSpec qualified
import SearchSpec qualified
import SitesSpec qualified
import SkillsSpec qualified
import StandingSpec qualified
import System.Environment qualified as Environment
import System.IO.Temp (withSystemTempDirectory)
import TerminalSpec qualified
import Test.Tasty qualified as Tasty
import ViewingSpec qualified
import VisitsSpec qualified
import WallClockSpec qualified
import WatchSpec qualified
import WordsSpec qualified
import XSpec qualified

main :: IO ()
main =
    Encoding.setLocaleEncoding Encoding.utf8 >> withSystemTempDirectory "cache" \cache -> withSystemTempDirectory "data" \data' -> do
        Environment.setEnv "XDG_CACHE_HOME" cache
        -- one for all tests, as they run at once: each adds its server to the known ones
        Environment.setEnv "XDG_DATA_HOME" data'
        -- they wait more than they compute, on one processor
        Environment.setEnv "TASTY_NUM_THREADS" "16"
        url <- Environment.lookupEnv "MERKAVAH_INFER_LIVE"
        model <- Environment.lookupEnv "MERKAVAH_INFER_LIVE_MODEL"
        let liveTests = [InferSpec.live (Text.pack address) (maybe "" Text.pack model) | Just address <- [url]]
        Tasty.defaultMain . Tasty.testGroup "merkavah" $
            [ AgentSpec.tests
            , BecomeSpec.tests
            , BrowserSpec.tests
            , ChannelSpec.tests
            , ChromiumSpec.tests
            , CutSpec.tests
            , DirectorySpec.tests
            , DiscordSpec.tests
            , EngineSpec.tests
            , FeedSpec.tests
            , FetchSpec.tests
            , ForkSpec.tests
            , HTMLSpec.tests
            , ImportSpec.tests
            , InferSpec.tests
            , KeysSpec.tests
            , MetadataSpec.tests
            , MovementSpec.tests
            , PDFSpec.tests
            , PointingSpec.tests
            , RedditSpec.tests
            , RefusalsSpec.tests
            , RosterSpec.tests
            , SavedSpec.tests
            , ScreenSpec.tests
            , SearchSpec.tests
            , SitesSpec.tests
            , SkillsSpec.tests
            , StandingSpec.tests
            , TerminalSpec.tests
            , ViewingSpec.tests
            , VisitsSpec.tests
            , WallClockSpec.tests
            , WatchSpec.tests
            , WordsSpec.tests
            , XSpec.tests
            ]
                <> liveTests
