-- | Tests of sessions.
module SessionSpec (tests) where

import Control.Monad (void)
import Data.IORef (newIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Kushim.Stream (withStream)
import Kushim.Stream qualified as Stream
import Replumb.Client
import Replumb.Interpreter qualified as Interpreter
import Replumb.Remote (Home (..))
import Rig
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: Rig -> TestTree
tests rig =
    testGroup
        "sessions"
        [ testCase "two in one process don't see each other's names, directories or output" do
            one <- started rig
            other <- started rig
            void (showing one "x = 1 :: Int\ncd \"/\"")
            void (failing other "x")
            void (showing other "x = \"two\" :: Text")
            showing one "putStrLn \"one\"\n(x, \"/\")" >>= (@?= "one\n1\n/")
            showing other "x" >>= (@?= "two")
            showing one "pwd" >>= (@?= "Path \"/\"")
            showing other "pwd" >>= (@?= "Path " <> Text.pack (show rig.directory))
        , testCase "a session's variables are its own" do
            values <- newIORef Map.empty
            session <- Interpreter.start rig.interpreter Home{directory = rig.directory, environment = Map.fromList [("WHO", "one")]} (const (pure Nothing)) empty
            one <- keeping session empty values
            other <- started rig
            showing one "import Replumb.Scope\nvariable \"WHO\"" >>= says "one"
            showing other "import Replumb.Scope\nvariable \"WHO\"" >>= says "Nothing"
        , testCase "output comes while a statement runs, to each reader all of it, and the statement is found by its name until it is dropped" do
            kept <- started rig
            void (ran kept "import Control.Concurrent.MVar\ngo <- newEmptyMVar :: IO (MVar ())")
            statement <- kept.session.start "slow" "putStrLn \"begun\" >> takeMVar go >> putStrLn \"done\" >> pure (7 :: Int)"
            withStream statement.output \stream -> do
                stream.next >>= (@?= Just Chunk{stream = Standard, text = "begun\n"})
                void (ran kept "putMVar go ()")
                stream.next >>= (@?= Just Chunk{stream = Standard, text = "done\n"})
                stream.next >>= (@?= Nothing)
            result <- statement.result
            result.shown @?= Right (Just (Plain "7"))
            Just found <- kept.session.find "slow"
            fst <$> outcome found >>= (@?= Outcome{output = "begun\ndone\n7", failed = False})
            found.forget
            kept.session.find "slow" >>= maybe (pure ()) (const (assertFailure "it is still there"))
        , testCase "a statement that is stopped says so, and the others run on" do
            kept <- started rig
            void (ran kept "import Control.Concurrent")
            statement <- kept.session.start "forever" "threadDelay maxBound"
            showing kept "1 + 1" >>= (@?= "2")
            statement.stop
            result <- statement.result
            either pure (const (assertFailure "it ended")) result.shown >>= says "interrupted"
        , testCase "a statement never waits for a reader" do
            kept <- started rig
            showing kept "mapM_ print [1 .. 100000 :: Int]" >>= (@?= 100000) . length . Text.lines
        ]
