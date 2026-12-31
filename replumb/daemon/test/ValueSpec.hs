-- | The values that a snapshot has.
module ValueSpec (tests) where

import Control.Monad (void)
import Data.IORef (modifyIORef', readIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Replumb.Client
import Rig
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: Rig -> TestTree
tests rig =
    testGroup
        "values of snapshots"
        [ testCase "values whose types are defined in modules that nothing can import are read" do
            kept <- started rig
            void (showing kept "import Data.ByteString (ByteString)\nimport Data.Time (UTCTime (..), fromGregorian)")
            void (showing kept "time <- pure (UTCTime (fromGregorian 2026 12 24) 60)\nbytes <- pure (\"barley\" :: ByteString)\nperhaps <- pure (Just 5 :: Maybe Int)")
            made <- again rig kept
            shown' <- showing made "(time, bytes, perhaps)"
            mapM_ (`says` shown') ["2026-12-24 00:01:00", "barley", "Just 5"]
        , testCase "what a command said is kept" do
            kept <- started rig
            void (showing kept "r <- [sh|echo barley|]")
            made <- again rig kept
            showing made "r.stdout" >>= says "barley"
        , testCase "a value of a type that was defined again is still of the type that it had" do
            kept <- started rig
            void (showing kept "import Codec.Serialise\nimport GHC.Generics (Generic)")
            void (showing kept "data P = P {first :: Int, second :: Int} deriving (Show, Generic)\ninstance Serialise P")
            void (showing kept "p <- pure (P 1 2)")
            void (showing kept "data P = P {second :: Int, first :: Int} deriving (Show, Generic)")
            made <- again rig kept
            showing made "p" >>= says "first = 1, second = 2"
            showing made "P 1 2" >>= says "second = 1, first = 2"
        , testCase "a value whose type has changed is not read" do
            kept <- started rig
            void (showing kept "x <- pure (Just 'a')")
            let otherwise' definition = case definition.content of
                    saved@Saved{} -> definition{content = saved{shape = hashOf ("another" :: Text)}}
                    _ -> definition
            modifyIORef' kept.snapshot \now -> Snapshot{definitions = Map.map otherwise' now.definitions, allSettings = now.allSettings, scope = now.scope, settings = now.settings, place = now.place, number = now.number}
            made <- again rig kept
            failing made "x" >>= says "'s type has changed since it was saved"
        , testCase "values of the session's own types are saved though the types have no Serialise instance, which code isn't given either" do
            kept <- started rig
            void (showing kept "import Codec.Serialise (Serialise (..), serialise)")
            void (showing kept "data Jar = Jar {size :: Int, lid :: Maybe Lid} deriving Show\ndata Lid = Cork [Jar] | Wax deriving Show\nnewtype Box a = Box a deriving Show")
            void (showing kept "size' <- pure (3 :: Int)\njars <- pure [(size', Jar 3 (Just (Cork [Jar 1 (Just Wax)])))]\nbox <- pure (Box (Jar 2 Nothing))")
            failing kept "serialise (Jar 1 Nothing)" >>= says "no Serialise instance for Jar"
            made <- again rig kept
            shown' <- showing made "(jars, box)"
            mapM_ (`says` shown') ["Cork", "Wax", "size = 2"]
            failing made "serialise (Jar 1 Nothing)" >>= says "no Serialise instance for Jar"
        , testCase "an instance that is written later is the one from then on, and what was saved before is still read" do
            kept <- started rig
            void (showing kept "import Codec.Serialise (Serialise (..))\ndata Jar = Jar Int deriving Show\nearly <- pure (Jar 1)")
            void (showing kept "instance Serialise Jar where { encode (Jar size) = encode (size + 100); decode = Jar <$> decode }")
            void (showing kept "late <- pure [Jar 2]")
            made <- again rig kept
            showing made "early" >>= says "Jar 1"
            showing made "late" >>= says "Jar 102"
        , testCase "a value that can't be saved says where it came from and what it showed" do
            kept <- started rig
            void (showing kept "data Press = Press (Int -> Int)\ninstance Show Press where show _ = \"a press\"")
            void (showing kept "press <- pure (Press (+ 1))")
            made <- again rig kept
            told <- failing made "case press of Press go -> go 1"
            mapM_ (`says` told) ["press <- pure (Press (+ 1))", "it showed: a press"]
        , testCase "a name bound to what can't be saved says so, and so does what uses it" do
            kept <- started rig
            void (showing kept "import Data.IORef\nr <- newIORef (1 :: Int)\nlet next = modifyIORef r (+ 1)\nother = 5 :: Int")
            Map.keys . staying <$> readIORef kept.snapshot >>= (@?= [Value "next", Value "r"])
            made <- again rig kept
            failing made "readIORef r" >>= says "r can't be saved, and stayed in the session that bound it: r <- newIORef (1 :: Int)"
            failing made "next" >>= says "uses r: r can't be saved"
            showing made "other" >>= (@?= "5")
            void (showing made "r <- pure (3 :: Int)")
            showing made "r" >>= (@?= "3")
        ]
