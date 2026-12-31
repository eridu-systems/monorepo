-- | What a session made of a snapshot has.
module SnapshotSpec (tests) where

import Control.Monad (forM_, void)
import Data.IORef (modifyIORef', readIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import Replumb.Client
import Rig
import System.Directory (createDirectory)
import System.FilePath ((</>))
import System.Mem (performMajorGC)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: Rig -> TestTree
tests rig =
    testGroup
        "snapshots"
        [ testCase "a session made again has its definitions, values, imports, extensions and directory" do
            kept <- started rig
            void (showing kept "import Data.Map.Strict qualified as Map\nimport Data.Char (ord)\n:set -XNoLambdaCase -XMagicHash")
            void (showing kept "data Colour = Red | Green deriving (Eq, Show)\nclass Named a where name :: a -> Text\ninstance Named Colour where name = Text.pack . show")
            void (showing kept "xs <- pure (Map.fromList [(1 :: Int, \"one\" :: Text)])\nlet twice f = f . f\ncd \"/\"")
            made <- again rig kept
            showing made "(Map.toList xs, twice (+ 1) (ord 'a'), map name [Red, Green])" >>= says "99"
            showing made "pwd" >>= (@?= "Path \"/\"")
            showing made "xs" >>= says "one"
        , testCase "a session made again is without the imports, and the names of an import, that are gone" do
            kept <- started rig
            void (showing kept "import Data.Char (ord)\nlet a = ord 'a'")
            let since text = if "import Data.Char" `Text.isPrefixOf` text then "import Data.Char (ord, sacks)" else text
                changed settings = Settings{imports = "import Granary" : map since settings.imports, extensions = settings.extensions}
            modifyIORef' kept.snapshot \now -> Snapshot{definitions = now.definitions, allSettings = fmap changed now.allSettings, scope = now.scope, settings = now.settings, place = now.place, number = now.number}
            made <- again rig kept
            showing made "(a, ord 'b')" >>= (@?= "97\n98")
            failing made "sacks" >>= says "sacks"
        , testCase "what a statement runs has the definitions of a session made again, and what it binds is kept" do
            kept <- started rig
            void (showing kept "let twice x = 2 * x :: Int\ncode <- pure (\"import Data.Char (ord)\\nput <- pure (twice 21)\\nput\" :: Text)")
            made <- again rig kept
            showing made "runInput code" >>= (@?= "42")
            further <- again rig made
            showing further "(put, ord 'a')" >>= (@?= "42\n97")
        , testCase "a session made again has the documentation of its definitions" do
            kept <- started rig
            void (showing kept "import Replumb.Introspection\n\n-- | Greets someone.\ngreet :: String -> String\ngreet who = \"hi \" <> who\n\n-- | A colour.\ndata Colour\n    = Red -- ^ As barley isn't.\n    | Green")
            let documented session = (,) <$> showing session "docOf \"greet\"" <*> showing session "docOf \"Colour\""
            before@(greet, colour) <- documented kept
            says "-- | Greets someone.\n" greet
            mapM_ (`says` colour) ["-- | A colour.\n", "-- ^ As barley isn't.\n"]
            made <- again rig kept
            documented made >>= (@?= before)
            further <- again rig made
            documented further >>= (@?= before)
        , testCase "a function uses what it was compiled with, whatever its names mean by now" do
            kept <- started rig
            void (showing kept "let f x = x + 1 :: Int")
            void (showing kept "let g y = f (f y)")
            void (showing kept "let f x = x * 10 :: Int")
            showing kept "(f 1, g 1)" >>= (@?= "10\n3")
            made <- again rig kept
            showing made "(f 1, g 1)" >>= (@?= "10\n3")
            further <- again rig made
            showing further "g 1" >>= (@?= "3")
        , testCase "a definition that hides an import says so when it is made, not when it is made again" do
            kept <- started rig
            showing kept "let words = 'w'" >>= says "words now hides"
            made <- again rig kept
            showing made "words" >>= (@?= "'w'")
        , testCase "instances and defaults that no name leads to are there" do
            kept <- started rig
            void (showing kept "data T = T\ndata U = U")
            void (showing kept "instance Show T where show _ = \"a T\"")
            void (showing kept "instance Num Text where { fromInteger = Text.pack . show; (+) = Text.append; (*) = undefined; abs = undefined; signum = undefined; negate = undefined }")
            made <- again rig kept
            showing made "T" >>= (@?= "a T")
            showing made "(1 + 2 :: Text)" >>= (@?= "12")
        , testCase "a snapshot has nothing that no name leads to any more" do
            kept <- started rig
            void (showing kept "let big = [1 .. 10] :: [Int]\ny <- pure (3 :: Int)")
            void (showing kept "let big = ()\ny <- pure 'c'")
            now <- readIORef kept.snapshot
            Map.size now.definitions @?= 2
            kept.session.snapshot >>= (@?= now)
        , testCase "what no name leads to any more takes no memory" do
            kept <- started rig
            let live = performMajorGC >> gcdetails_live_bytes . gc <$> getRTSStats
                rebound = forM_ [1 .. 20 :: Int] \number -> do
                    void (showing kept (code ("b <- (\\text -> text `seq` pure (\\() -> text)) (Text.replicate 1000000 \"g\" <> " <> quoted number <> ")")))
                    void (showing kept (code ("Text.replicate 1000000 \"g\" <> " <> quoted number)))
                quoted number = "\"" <> Text.pack (show number) <> "\""
                code text = Code{text, bindings = []}
            rebound
            before <- live
            rebound
            after <- live
            assertBool (show (before, after)) (after < before + 20000000)
        , testCase "a value whose type was replaced is as it was" do
            kept <- started rig
            void (showing kept "data T = T Int deriving Show")
            void (showing kept "f <- pure (T . (+ 1))\nx <- pure (T 1)")
            void (showing kept "data T = U")
            showing kept "(f 1, x)" >>= (@?= "(T 2,T 1)")
        , testCase "a file that was loaded is loaded again as it was, though it is gone" do
            kept <- started rig
            let below = rig.directory </> "loaded"
            createDirectory below
            writeFile (below </> "Foo.hs") "module Foo where\nfoo :: Int\nfoo = 4\n"
            void (showing kept (Code{text = "load \"" <> Text.pack below <> "/Foo.hs\"\nlet bar = foo + 1", bindings = []}))
            writeFile (below </> "Foo.hs") "module Foo where\n"
            made <- again rig kept
            showing made "bar" >>= (@?= "5")
        , testCase "a module that was a statement is loaded again, and submitting it again replaces it" do
            kept <- started rig
            void (showing kept "module Foo where\nfoo :: Int\nfoo = 4\n")
            void (showing kept "let bar = foo + 1")
            made <- again rig kept
            showing made "(foo, bar)" >>= (@?= "4\n5")
            void (showing made "module Foo where\nfoo :: Int\nfoo = 6\n")
            showing made "(foo, bar)" >>= (@?= "6\n5")
        , testCase "a session is forked by making another from its snapshot, and what the two define after is their own" do
            kept <- started rig
            void (showing kept "let f x = x + 1 :: Int")
            from <- readIORef kept.snapshot
            fork <- startedFrom rig from kept.values
            void (showing kept "let f x = x + 2 :: Int")
            showing fork "f 0" >>= (@?= "1")
            showing kept "f 0" >>= (@?= "2")
        ]
