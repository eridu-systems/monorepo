-- | Golden tests of how GHC's rejections and the REPL's failures read.
module ErrorSpec (tests) where

import Data.Text qualified as Text
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Support
import System.FilePath ((</>))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

saying :: Text.Text -> IO Text.Text
saying statement = withLoaded rc \Loaded{repl} ->
    statementIn repl uninterrupted statement >>= either (pure . REPLFailure.render) (HUnit.assertFailure . ("ran: " <>) . show)

says :: Tasty.TestName -> Text.Text -> Text.Text -> Tasty.TestTree
says name statement expected = HUnit.testCase name (saying statement >>= (@?= expected))

-- | The tests of the error.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "GHC's errors, rendered compactly"
        [ says "a type mismatch is the expected and the actual type" "not (3 :: Int)" "1:6-13  expected Bool, got Int"
        , says "a length of something that has none says what it works on" "length (3 :: Int)" "1:1-6  length works on Text, String or a Foldable, not Int"
        , says "a list function given something else says what it works on" "take 2 (3 :: Int)" "1:1-4  take works on Text or a list, not Int"
        , says "a mismatch in an argument" "let f :: Int -> Int; f x = x\nf True" "item 2 (line 2) failed:\nf True\n2:3-6  expected Int, got Bool"
        , says "an ambiguous type is a line for a literal" "show (1 + 2 :: Integer) ++ show minBound" "1:28-31  can't tell the type of show, minBound (needs Show, Bounded)"
        , says "ambiguities of one type variable are one line" "1 + \"a\"" "1:1  can't tell the type of literal 1, literal \"a\" (needs Num, IsString)"
        , says "an ambiguous type of a use" "show (read \"3\" == minBound)" "1:7-10  can't tell the type of read, ==, minBound (needs Read, Eq, Bounded)"
        , says "a FilePath where a path is wanted says literal" "let p = \"x\" :: FilePath\nReplumb.Files.view p" "item 2 (line 2) failed:\nReplumb.Files.view p\n2:20  [Char] doesn't match Replumb.Files.Glob (a path held in a variable: write literal path)"
        , says "a Text where a path is wanted too" "let p = \"x\" :: Text\nReplumb.Files.view p" "item 2 (line 2) failed:\nReplumb.Files.view p\n2:20  expected Replumb.Files.Glob, got Text (a path held in a variable: write literal (Text.unpack path))"
        , says "a String where a Text is wanted says how to make one of the other, once" "let s = \"x\" :: String\n(Text.length s, Text.toUpper s)" "item 2 (line 2) failed:\n(Text.length s, Text.toUpper s)\n2:14  [Char] doesn't match Text\n2:30  [Char] doesn't match Text\nString vs Text: Text.pack / Text.unpack here"
        , says "a Text where a String is wanted says how to make one of the other" "map Data.Char.toUpper (\"x\" :: Text)" "1:24-34  expected [Char], got Text\nString vs Text: Text.pack / Text.unpack here"
        , says "a list of the one where a list of the other is wanted too" "let s = [\"x\"] :: [String]\nText.concat s" "item 2 (line 2) failed:\nText.concat s\n2:13  [Char] doesn't match Text\nString vs Text: Text.pack / Text.unpack here"
        , says "a missing instance says what it arose from and drops the rest" "True + 1" "1:6  no Num instance for Bool (+)"
        , says "a missing instance of a literal" "not 3" "1:5  no Num instance for Bool (literal 3)"
        , says "a missing instance names the module-less class" "(1 :: Int) + \"a\"" "1:14-16  no IsString instance for Int (literal \"a\")"
        , says "a missing instance of a function notes the missing argument" "print (id :: Int -> Int)" "1:1-5  no Show instance for Int -> Int (print; missing an argument?)"
        , says "a function given too many arguments" "not True False" "1:1-14  not is applied to two arguments, but Bool -> Bool takes one"
        , says "a qualified function given too many arguments" "Data.Char.toUpper 'a' 'b'" "1:1-25  Data.Char.toUpper is applied to two arguments, but Char -> Char takes one"
        , says "a lambda where a value is expected" "(\\x -> x) :: Int" "1:2-8  \\ x -> ... has one argument, but Int takes none"
        , says "a name not in scope keeps GHC's suggestions" "lenght [1, 2, 3 :: Int]" "1:1-6  lenght is not in scope (did you mean Text.length, length?)"
        , HUnit.testCase "a name not in scope that something of that name is to be had for says where, once the modules are indexed" do
            withLoaded ("import Data.Text.Encoding (decodeUtf8)" : rc) \Loaded{repl, directory} -> do
                let saying' statement = statementIn repl uninterrupted statement >>= either (pure . REPLFailure.render) (HUnit.assertFailure . ("ran: " <>) . show)
                saying' "Map.toList" >>= (@?= "1:1-10  Map.toList is not in scope")
                saying' "Encoding.decodeUtf8" >>= (@?= "1:1-19  Encoding.decodeUtf8 is not in scope (did you mean decodeUtf8?)")
                REPL.saveSearchIndex repl (directory </> "index") >>= succeeded
                saying' "Map.toList" >>= (@?= "1:1-10  Map.toList is not in scope (import Data.Map qualified as Map)")
                saying' "nobodyExportsThis" >>= (@?= "1:1-17  nobodyExportsThis is not in scope")
                saying' "T.toUpper" >>= (@?= "1:1-9  T.toUpper is not in scope (did you mean Text.toUpper?)")
                saying' "fromMaybe 1" >>= (@?= "1:1-9  fromMaybe is not in scope (import Data.Maybe (fromMaybe))")
                saying' "(3 :: Int) & negate" >>= (@?= "1:12  (&) is not in scope (import Data.Function ((&)))")
                saying' "(undefined :: SomeException)" >>= (@?= "1:15-27  type SomeException is not in scope (import Control.Exception (SomeException))")
        , says "a field used as a function says how it is read" "data Point = Point {across :: Int}\nacross (Point 1)" "item 2 (line 2) failed:\nacross (Point 1)\n2:1-6  across is not in scope (a field: write record.across)"
        , says "a qualified one too" "import Replumb.Files qualified as Files\nFiles.hunks" "item 2 (line 2) failed:\nFiles.hunks\n2:1-11  Files.hunks is not in scope (a field: write record.hunks)"
        , says "a field that a record doesn't have says where its fields are" "(\"x\" :: Text).size" "1:1-18  Text has no field size in scope"
        , says "a field that a record doesn't have says which it has" "data Point = Point {across, down :: Int}\n(Point 1 2).up" "item 2 (line 2) failed:\n(Point 1 2).up\n2:1-14  Point has no field up (it has across, down)"
        , says "a field that a record's own record has says so" "data Point = Point {across :: Int}\ndata Line = Line {start :: Point}\n(Line (Point 1)).across" "item 2 (line 3) failed:\n(Line (Point 1)).across\n3:1-23  Line has no field across (did you mean start.across?)"
        , says "a field of a record of no known type says to give it one" "\\record -> not record.open" "1:16-26  can't tell the type of the record whose field open this is: give it a signature"
        , says "a string literal with a line break says what to write instead" "\"a\nb\"" "1:1-2  lexical error at character '\\n' (a string literal is one line: write a newline as \\n, or put lines of text in [text|…|])"
        , says "IO and another monad in one block say liftIO" "Prelude.getLine >> Just 'a'" "1:20-27  Maybe doesn't match IO (a block runs in one monad: liftIO makes an IO action fit a monad that can run IO, but an IO block can't run Maybe actions)"
        , says "a name with no suggestions" "foo" "1:1-3  foo is not in scope"
        , says "a quotation used as a name says what it is" "raw" "1:1-3  raw is a quotation, written [raw|…|] without an import: text as it stands, nothing interpolated; it is not in scope as a name"
        , says "an import of a quotation says that it needs none" "import Replumb.Text (raw)" "1:22-24  raw is a quotation, written [raw|…|] without an import: text as it stands, nothing interpolated"
        , says "a data constructor not in scope" "Foo 1" "1:1-3  constructor Foo is not in scope"
        , says "a type not in scope" "(3 :: Foo)" "1:7-9  type Foo is not in scope"
        , says "a parse error points at a place, not a range" "let x = (1 +" "1:13  parse error (indentation or brackets?)"
        , says "an error that has no form of its own is GHC's sentence" "import Nope" "1:1  Could not find module `Nope'. It is not a module in the current program, or in any known package."
        , HUnit.testCase "an item of a block that fails is quoted from the item" do
            rendered <- saying "let a = 1 :: Int\nlength True"
            HUnit.assertBool (Text.unpack rendered) ("2:1-6  length works on Text, String or a Foldable, not Bool" `Text.isInfixOf` rendered)
        , says "a parse error in a later item is GHC's, at the place in the input" "let a = 1 :: Int\nprint (a +\nlet b = 2" "item 2 (line 2) failed:\nprint (a +\n2:11  parse error (indentation or brackets?)"
        , says "lines of a quotation count, and the item after it says where it is" "x <- pure [text|a\n\nb|]\nlength True" "item 2 (line 4) failed:\nlength True\n4:1-6  length works on Text, String or a Foldable, not Bool"
        , says "a quotation that ended at a closing bracket in its text says so" "Text.length [text|run |] now|]" "1:23-24  this |] ended the [text|…|] opened at 1:13, and nothing ran: write a |] inside a quotation as |\\]\n1:29-30  parse error on input `|]'"
        , says "a parse error after whole quotations, one of which names an opening, is GHC's alone" "x <- pure [text|a [sh| b|]\ny <- pure ([text|c|], \"|]\"" "item 2 (line 2) failed:\ny <- pure ([text|c|], \"|]\"\n2:27  parse error (indentation or brackets?)"
        , says "an item after an explicit semicolon fails at its own column" "a <- pure (1 :: Int); length True" "item 2 (line 1) failed:\nlength True\n1:23-28  length works on Text, String or a Foldable, not Bool"
        , HUnit.testCase "an error in the RC module is the compiler's, which names the file" do
            withREPL \_ directory ->
                buildModule REPL.ioConfiguration directory "module RC where\nsetup :: IO ()\nsetup = (3 :: Int)\n"
                    >>= either (pure . REPLFailure.render) (const (HUnit.assertFailure "built"))
                    >>= \rendered -> HUnit.assertBool (Text.unpack rendered) ("RC.hs:3:10" `Text.isInfixOf` rendered)
        ]
