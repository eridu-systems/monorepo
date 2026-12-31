-- | What a session made of a snapshot has.
module SnapshotSpec (tests) where

import Control.Monad (void)
import Data.IORef (modifyIORef', readIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Replumb.Client
import Rig
import System.Directory (createDirectory)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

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
        , testCase "values whose types are defined in modules that nothing can import are read" do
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
