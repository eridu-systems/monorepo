-- | Tests of @hoogle@, the search of visible names by name or type.
module SearchSpec (tests) where

import Control.Exception qualified as Exception
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.List qualified as List
import Data.Text (Text)
import Data.Text qualified as Text
import Replumb.Display (Display (..), ToDisplay (..), plain)
import Replumb.Haskell (Name (..), Namespace (..), TypeExpression (..))
import Replumb.Internal.REPL.Unimported qualified as Unimported
import Replumb.Internal.Search.Index (Quality (..))
import Replumb.Internal.Search.Index qualified as Index
import Replumb.Match (Match (..), Position (..))
import Replumb.REPL qualified as REPL
import Support
import System.Mem qualified as Mem
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

data Found = Found {name :: Text, moduleName :: Text, type_ :: Text, quality :: Quality}
    deriving (Eq, Show)

-- | The tests of the search of names and types.
tests :: Tasty.TestTree
tests = Tasty.withResource ((,) <$> REPL.newREPL REPL.ioConfiguration <*> Unimported.newExports) (const (pure ())) \getREPL ->
    let indexOf = getREPL >>= \(repl, exports) -> REPL.onSession repl (Unimported.primeExports exports) >>= succeeded
        searched :: Text -> IO [Found]
        searched query = do
            index <- indexOf
            pure [Found{name, moduleName = Text.dropEnd 1 moduleName, type_, quality} | (quality, Match{location = Name _ qualified, body = TypeExpression type_}) <- Index.search index query, let (moduleName, name) = Text.breakOnEnd "." qualified]
        qualityOf name found = (.quality) <$> List.find (\match -> match.name == name) found
        qualityIn query name = qualityOf name <$> searched query
        qualityOfType query name typ = (\found -> (.quality) <$> List.find (\match -> match.name == name && match.type_ == typ) found) <$> searched query
     in Tasty.testGroup
            "the search of names and types"
            [ HUnit.testCase "a type finds the names whose types it is an instance of, with module and type" do
                found <- searched "Int -> [Int] -> Bool"
                qualityOf "elem" found @?= Just Instance
                [match.type_ | match <- found, match.name == "elem", match.moduleName == "Prelude"] @?= ["(Foldable t, Eq a) => a -> t a -> Bool"]
                qualityOfType "a -> [a] -> Bool" "elem" "(Foldable t, Eq a) => a -> t a -> Bool" >>= (@?= Just Instance)
                qualityOfType "a -> [a] -> Bool" "elem" "Eq a => a -> [a] -> Bool" >>= (@?= Just Exact)
                qualityIn "[a] -> [a] -> Bool" "isPrefixOf" >>= (@?= Just Exact)
                qualityIn "Eq a => [a] -> [a] -> Bool" "isPrefixOf" >>= (@?= Just Exact)
            , HUnit.testCase "variables are renamed, and what instantiates a variable of the query is not exact" do
                qualityIn "(x -> y) -> [x] -> [y]" "map" >>= (@?= Just Exact)
                qualityIn "(Int -> y) -> [Int] -> [y]" "map" >>= (@?= Just Instance)
                qualityIn "a -> b -> a" "const" >>= (@?= Just Exact)
                qualityIn "a -> a -> a" "const" >>= (@?= Just Instance)
                qualityIn "a -> b -> b" "const" >>= (@?= Just Reordered)
                qualityIn "a -> b -> c" "const" >>= (@?= Nothing)
            , HUnit.testCase "arguments may come in another order, which ranks after the match in order" do
                found <- searched "[a] -> a -> Bool"
                qualityOf "elem" found @?= Just Reordered
                qualityIn "(a -> b -> c) -> b -> a -> c" "flip" >>= (@?= Just Exact)
                qualityIn "b -> (a -> b -> c) -> a -> c" "flip" >>= (@?= Just Reordered)
                let qualities = map (.quality) found
                qualities @?= List.sort qualities
            , HUnit.testCase "a class constraint of a name must hold of the types the query gives" do
                qualityIn "(Int -> Int) -> [Int -> Int] -> Bool" "elem" >>= (@?= Nothing)
                qualityIn "Char -> String -> Bool" "elem" >>= (@?= Just Instance)
                qualityIn "[Int] -> Int" "sum" >>= (@?= Just Instance)
                qualityIn "[Bool] -> Bool" "sum" >>= (@?= Nothing)
                qualityOfType "Eq a => a -> [a] -> Bool" "elem" "(Foldable t, Eq a) => a -> t a -> Bool" >>= (@?= Just Instance)
            , HUnit.testCase "type synonyms are the types they stand for, in the names and in the query" do
                qualityIn "String -> Int" "length" >>= (@?= Just Instance)
                qualityIn "String -> [String]" "words" >>= (@?= Just Exact)
                qualityIn "[Char] -> [[Char]]" "words" >>= (@?= Just Exact)
                found <- searched "[Char] -> [[Char]]"
                [match.type_ | match <- found, match.name == "words"] @?= ["String -> [String]"]
            , HUnit.testCase "modules that the scope doesn't import are searched, a name once, from the module that is shortest to import" do
                found <- searched "Map k a -> [k]"
                [(match.name, match.moduleName) | match <- found, match.name == "keys"] @?= [("keys", "Data.Map")]
            , HUnit.testCase "constructors, record fields and class methods have types" do
                qualityIn "a -> Maybe a" "Just" >>= (@?= Just Exact)
                qualityIn "(a -> b) -> f a -> f b" "fmap" >>= (@?= Just Exact)
                qualityIn "Identity a -> a" "runIdentity" >>= (@?= Just Exact)
            , HUnit.testCase "a class method is found by the types that its class has an instance for" do
                found <- searched "Int -> String"
                [(match.moduleName, match.type_, match.quality) | match <- found, match.name == "show"] @?= [("Prelude", "Show a => a -> String", Instance)]
                qualityIn "Bool -> String" "show" >>= (@?= Just Instance)
                qualityIn "Maybe Int -> String" "show" >>= (@?= Just Instance)
                qualityIn "IO Int -> String" "show" >>= (@?= Nothing)
                qualityIn "a -> String" "show" >>= (@?= Just Exact)
            , HUnit.testCase "a name is found by itself first, class methods and constructors included" do
                shown <- searched "show"
                [(match.name, match.moduleName, match.quality) | match <- take 1 shown] @?= [("show", "Prelude", Named)]
                length [() | match <- shown, match.name == "show", match.moduleName == "Prelude"] @?= 1
                just <- searched "Just"
                [(match.name, match.type_) | match <- take 1 just] @?= [("Just", "a -> Maybe a")]
            , HUnit.testCase "anything that is not a type is part of a name: whole names first, then those it starts, then the rest, shorter first" do
                found <- searched "toUpper"
                [(match.name, match.moduleName, match.quality) | match <- take 1 found] @?= [("toUpper", "Data.Char", Named)]
                names <- map (.name) <$> searched "mapm"
                take 1 names @?= ["mapM"]
                HUnit.assertBool (show names) (List.elemIndex "mapM_" names < List.elemIndex "mapMaybe" names)
                declarations <- searched "Maybe"
                [match.type_ | match <- declarations, match.name == "Maybe"] @?= ["data Maybe a"]
            , HUnit.testCase "the name of a quotation finds what it is, first" do
                found <- searched "raw"
                [(match.name, match.type_) | match <- take 1 found] @?= [("raw", "a quotation, written [raw|…|] without an import: text as it stands, nothing interpolated")]
            , HUnit.testCase "matches are displayed as a table, a row each" do
                shown <- toDisplay [Match (Name (Just Values) "M.ab") (TypeExpression "t"), Match (Name (Just Types) "Mod.c") (TypeExpression "ty")]
                shown @?= Table [[Plain "M.ab", Plain "t"], [Plain "Mod.c", Plain "ty"]]
            , HUnit.testCase "lines of files are displayed under each file's path, with their numbers" do
                shown <- toDisplay [Match (Position "a.txt" 1 3) "one", Match (Position "a.txt" 12 1) "two", Match (Position "b.txt" 2 1) ("three" :: Text)]
                plain shown @?= "a.txt\n1  one\n12  two\nb.txt\n2  three"
            , HUnit.testCase "a search allocates little once the index is made" do
                index <- indexOf
                _ <- Exception.evaluate (length (Index.search index "a -> [a] -> Bool"))
                before <- Mem.getAllocationCounter
                found <- Exception.evaluate (Index.search index "(a -> b) -> [a] -> [b]")
                HUnit.assertBool "found" (not (null found))
                after <- Mem.getAllocationCounter
                -- twice what it does; its time would be the machine's load too
                HUnit.assertBool (show (before - after)) (before - after < 1_200_000_000)
            , HUnit.testCase "the modules that export a name are found without decoding the rest of the index" do
                file <- LazyByteString.toStrict . Index.encode <$> indexOf
                before <- Exception.evaluate (ByteString.length file) >> Mem.getAllocationCounter
                take 1 (Index.exporters (Index.decode file) Values "fromJust") @?= ["Data.Maybe"]
                after <- Mem.getAllocationCounter
                -- twice what it does
                HUnit.assertBool (show (before - after)) (before - after < 19_000_000)
            ]
