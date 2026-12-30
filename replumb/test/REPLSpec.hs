-- | Tests of the REPL through its own interface.
module REPLSpec (tests, processOutputTests) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar qualified as MVar
import Control.Concurrent.STM qualified as STM
import Control.Monad qualified as Monad
import Control.Monad.IO.Class (liftIO)
import Data.ByteString qualified as ByteString
import Data.Functor ((<&>))
import Data.Functor.Identity (Identity, runIdentity)
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import GHC qualified
import GHC.Driver.Config.Parser qualified as GHC (initParserOpts)
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import GHC.Stats qualified as Stats
import GHC.Utils.TmpFs qualified as GHC (TempFileLifetime (..), newTempName)
import Replumb.Code qualified as Code
import Replumb.Complete qualified as Complete
import Replumb.Completion qualified as Completion
import Replumb.Display (ToDisplay (..))
import Replumb.Display qualified as Display
import Replumb.Documentation (Documentation (..), Location (..), What (..))
import Replumb.Entry qualified as Entry
import Replumb.Files qualified as Files
import Replumb.Generation qualified as Generation
import Replumb.Haskell (Name (..), Namespace (..), TypeExpression (..))
import Replumb.Internal.REPL.Unimported qualified as Unimported
import Replumb.Internal.Session qualified as Session
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.REPL.Statement qualified as Statement
import Support
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.FilePath ((</>))
import System.FilePath qualified as FilePath
import System.IO qualified as IO
import System.Mem qualified as Mem
import System.Posix.Files qualified as Posix
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

edited :: String -> String -> [String]
edited old new = map (\line -> if line == old then new else line) rc

withBeast :: String -> [String]
withBeast fields = rc <> ["data Beast = Beast " <> fields <> " deriving Show"]

-- | The tests of the r e p l.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "the GHC repl"
        [ HUnit.testCase "a generation's module has its definitions, which run" do
            withLoaded rc \loaded@Loaded{directory} -> do
                runSetup loaded
                emitted directory >>= (@?= ["set up"])
        , HUnit.testCase "a type error in the RC module fails the build with the compiler's diagnostics" do
            withREPL \_ directory ->
                buildModule REPL.ioConfiguration directory "module RC where\nsetup :: IO ()\nsetup = (3 :: Int)\n" >>= \case
                    Left (REPLFailure.BuildFailed output) -> HUnit.assertBool (Text.unpack output) ("GHC-83865" `Text.isInfixOf` output)
                    Left other -> HUnit.assertFailure ("not a failed build: " <> show other)
                    Right _ -> HUnit.assertFailure "built"
        , HUnit.testCase "a declaration leaves no assembly behind, also where no object can be made of it" do
            withREPL \repl _ -> do
                _ <- exec repl "double x = 2 * x :: Int"
                _ <- exec repl "foreign import ccall \"wrapper\" wrap :: IO () -> IO (Foreign.Ptr.FunPtr (IO ()))"
                temporary <- REPL.onSession repl (GHC.getSession >>= \environment -> liftIO (GHC.newTempName (GHC.hsc_logger environment) (GHC.hsc_tmpfs environment) (GHC.tmpDir (GHC.hsc_dflags environment)) GHC.TFL_CurrentModule "s")) >>= succeeded
                files <- Directory.listDirectory (FilePath.takeDirectory temporary)
                filter ("s" `FilePath.isExtensionOf`) files @?= []
        , HUnit.testCase "a generation replaces the scope, and one that fails to load leaves it" do
            withLoaded rc \loaded@Loaded{repl} -> do
                reload loaded (edited "beast = 666" "beast = 616")
                showing repl "beast" >>= (@?= Just "616")
                REPL.loadGeneration repl (Generation.Generation "/nonexistent/generation") >>= either (const (pure ())) (\_ -> HUnit.assertFailure "loaded")
                showing repl "beast + 1" >>= (@?= Just "617")
                _ <- reload loaded rc
                showing repl "beast" >>= (@?= Just "666")
        , HUnit.testCase "statements' bindings last across statements and see the RC file's definitions" do
            withLoaded rc \Loaded{repl} -> do
                exec repl "x <- pure (beast + 1)" >>= (@?= Statement.ExecResult{bound = ["x"], shown = Nothing})
                exec repl "let y = x * 2" >>= (@?= Statement.ExecResult{bound = ["y"], shown = Nothing})
                exec repl "double n = n * 2 :: Int" >>= (@?= Statement.ExecResult{bound = ["double"], shown = Nothing})
                exec repl "double y" >>= (@?= Statement.ExecResult{bound = ["it"], shown = Just (Display.Plain "2668")})
                showing repl "it + 1" >>= (@?= Just "2669")
        , HUnit.testCase "an import that hides a name takes the place of the scope's own import of the module" do
            withLoaded rc \Loaded{repl} -> do
                _ <- exec repl "import Replumb hiding (size)"
                _ <- exec repl "import Data.Map.Strict (size, singleton)"
                showing repl "size (singleton 'a' 'b')" >>= (@?= Just "1")
        , HUnit.testCase "a let without arguments generalises as in GHCi's prompt" do
            withLoaded rc \Loaded{repl} -> do
                exec repl "let twice = (* 2)" >>= (@?= Statement.ExecResult{bound = ["twice"], shown = Nothing})
                showing repl "(twice (3 :: Int), twice (1.5 :: Double))" >>= (@?= Just "6\n3.0")
                exec repl "thrice = (* 3)" >>= (@?= Statement.ExecResult{bound = ["thrice"], shown = Nothing})
                showing repl "(thrice (3 :: Int), thrice (1.5 :: Double))" >>= (@?= Just "9\n4.5")
        , HUnit.testCase "a label is what its type makes of it, and an operator # with spaces around it is itself" do
            withLoaded rc \Loaded{repl} -> do
                _ <- exec repl "import GHC.OverloadedLabels (IsLabel (..))"
                _ <- exec repl "instance IsLabel \"goat\" Int where fromLabel = beast"
                showing repl "#goat + (1 :: Int)" >>= (@?= Just "667")
                _ <- exec repl "a # b = a * b"
                showing repl "beast # 2" >>= (@?= Just "1332")
        , HUnit.testCase "an IO statement runs, and () isn't shown" do
            withLoaded rc \Loaded{repl, directory} -> do
                exec repl "import Data.IORef" >>= (@?= Statement.ExecResult{bound = [], shown = Nothing})
                exec repl "r <- newIORef beast" >>= (@?= Statement.ExecResult{bound = ["r"], shown = Nothing})
                showing repl "modifyIORef r (+ 1)" >>= (@?= Nothing)
                showing repl "readIORef r" >>= (@?= Just "667")
                showing repl "emit \"from a statement\"" >>= (@?= Nothing)
                emitted directory >>= (@?= ["from a statement"])
        , HUnit.testCase "the list functions of the Prelude work on Text and String alike, and on lists and Foldables as before" do
            withLoaded rc \Loaded{repl} -> do
                _ <- exec repl "import Data.Map.Strict qualified as Map"
                _ <- exec repl "let output = Text.pack \"alpha beta\\ngamma delta\\n\" :: Text"
                _ <- exec repl "let string = \"alpha beta\\ngamma delta\\n\" :: String"
                Monad.forM_
                    [ ("take 5 output", "\"alpha\"")
                    , ("take 5 string", "\"alpha\"")
                    , ("drop 11 output", "\"gamma delta\\n\"")
                    , ("drop 11 string", "\"gamma delta\\n\"")
                    , ("splitAt 5 output == (take 5 output, drop 5 output)", "True")
                    , ("length output", "23")
                    , ("length string", "23")
                    , ("null (take 0 output)", "True")
                    , ("null string", "False")
                    , ("lines output", "[\"alpha beta\",\"gamma delta\"]")
                    , ("lines string", "[\"alpha beta\",\"gamma delta\"]")
                    , ("unlines (lines output) == output", "True")
                    , ("unlines (lines string) == string", "True")
                    , ("words output", "[\"alpha\",\"beta\",\"gamma\",\"delta\"]")
                    , ("words string", "[\"alpha\",\"beta\",\"gamma\",\"delta\"]")
                    , ("unwords (words string)", "\"alpha beta gamma delta\"")
                    , ("unwords (words output)", "\"alpha beta gamma delta\"")
                    , ("reverse (take 3 output)", "\"pla\"")
                    , ("reverse (take 3 string)", "\"pla\"")
                    , ("filter (/= 'a') (take 5 output)", "\"lph\"")
                    , ("filter (/= 'a') (take 5 string)", "\"lph\"")
                    , ("takeWhile (/= ' ') output", "\"alpha\"")
                    , ("takeWhile (/= ' ') string", "\"alpha\"")
                    , ("take 4 (dropWhile (/= ' ') output)", "\" bet\"")
                    , ("take 4 (dropWhile (/= ' ') string)", "\" bet\"")
                    , ("span (/= ' ') (take 8 output)", "(\"alpha\",\" be\")")
                    , ("break (== ' ') (take 8 string)", "(\"alpha\",\" be\")")
                    , ("isPrefixOf \"alpha\" output", "True")
                    , ("isPrefixOf \"alpha\" string", "True")
                    , ("isSuffixOf \"delta\\n\" output", "True")
                    , ("isSuffixOf \"delta\\n\" string", "True")
                    , ("isInfixOf \"beta\\ngamma\" output", "True")
                    , ("isInfixOf \"beta\\ngamma\" string", "True")
                    , ("isInfixOf \"nothing\" output", "False")
                    , ("concat [take 2 output, drop 20 output]", "\"alta\\n\"")
                    , ("concat [take 2 string, drop 20 string]", "\"alta\\n\"")
                    , ("length \"abc\"", "3")
                    , ("take 2 \"abc\"", "\"ab\"")
                    , ("lines \"a\\nb\"", "[\"a\",\"b\"]")
                    , ("take 2 [1, 2, 3]", "[1,2]")
                    , ("length [1, 2, 3]", "3")
                    , ("filter even [1 .. 10]", "[2,4,6,8,10]")
                    , ("takeWhile (< 3) [1 ..]", "[1,2]")
                    , ("reverse [1, 2, 3]", "[3,2,1]")
                    , ("concat [[1], [2, 3]]", "[1,2,3]")
                    , ("isPrefixOf [1, 2] [1, 2, 3]", "True")
                    , ("length (Map.fromList [(1, 'a'), (2, 'b')])", "2")
                    , ("length (Just 'x')", "1")
                    , ("null Nothing", "True")
                    , ("null []", "True")
                    , ("concat (Just [1, 2])", "[1,2]")
                    , ("sum (map length [\"ab\", \"c\"])", "3")
                    ]
                    \(statement, expected) -> showing repl ("show (" <> statement <> ")") >>= (@?= Just expected)

                failing repl "lines [1, 2, 3]" >>= (@?= "1:8  no Num instance for Char (literal 1)")
        , HUnit.testCase "what gives String in the Prelude gives what its place wants, Text where nothing says, and what takes String takes Text too" do
            withLoaded rc \Loaded{repl, directory} -> do
                _ <- exec repl "import Data.Char (isDigit)"
                _ <- exec repl "import Data.Map.Strict qualified as Map"
                _ <- exec repl "let text = \"12 ab\" :: Text"
                _ <- exec repl "let string = \"12 ab\" :: String"
                _ <- exec repl "data Pet = Pet Int\ninstance Show Pet where show (Pet n) = \"Pet \" <> show n"
                _ <- exec repl ("Replumb.Files.cd " <> Text.pack (show directory))
                _ <- exec repl "writeFile \"note.txt\" (\"λ \" <> text)"
                _ <- exec repl "appendFile (Text.pack \"note.txt\") string"
                _ <- exec repl "note <- readFile \"note.txt\""
                Monad.forM_
                    [ ("show 3", "3")
                    , ("Pet 3", "Pet 3")
                    , ("Text.pack (show 3)", "3")
                    , ("Text.toUpper (show (Just 1))", "JUST 1")
                    , ("Text.intercalate \",\" (map show [1, 2])", "1,2")
                    , ("\"n\" ++ show 3 ++ \"!\"", "n3!")
                    , ("text ++ show 3", "12 ab3")
                    , ("string ++ show 3", "12 ab3")
                    , ("[1] ++ [2] == [1, 2]", "True")
                    , ("concatMap show [1, 2, 3]", "123")
                    , ("concatMap (\\n -> [n, n]) [1, 2] == [1, 1, 2, 2]", "True")
                    , ("any isDigit (show 12)", "True")
                    , ("(any isDigit text, any isDigit string, any even [1, 3])", "True\nTrue\nFalse")
                    , ("(all isDigit text, all isDigit \"12\", all even [2, 4])", "False\nTrue\nTrue")
                    , ("('a' `elem` text, 'a' `elem` string, 'a' `elem` \"abc\", 3 `elem` Map.fromList [(1, 3)])", "True\nTrue\nTrue\nTrue")
                    , ("('a' `notElem` text, 3 `notElem` [1, 2])", "False\nTrue")
                    , ("read (Text.pack \"3\") + read \"4\" + 1", "8")
                    , ("map read (take 1 (words text)) == [12 :: Int]", "True")
                    , ("reads text == [(12 :: Int, Text.pack \" ab\")]", "True")
                    , ("(readIO \"3\" :: IO Int)", "3")
                    , ("note == Text.pack \"λ 12 ab12 ab\"", "True")
                    , ("(readFile \"note.txt\" :: IO String)", "λ 12 ab12 ab")
                    , ("concat <$> (traverse readFile =<< Replumb.Files.ls \"note.*\")", "λ 12 ab12 ab")
                    ]
                    \(statement, expected) -> showing repl statement >>= (@?= Just expected)
                Monad.forM_ ["error text", "fail text :: IO ()", "ioError (userError text)", "errorWithoutStackTrace string"] \statement ->
                    failing repl statement >>= \why -> HUnit.assertBool (Text.unpack why) ("12 ab" `Text.isInfixOf` why)
        , HUnit.testCase "a statement in the host's monad runs through the host's runner, and a pure one doesn't" do
            withLoadedOn REPL.ioConfiguration{REPL.hostMonad = ''Identity} rc \Loaded{repl} -> do
                runs <- IORef.newIORef (0 :: Int)
                let counting = REPL.Runner \action -> IORef.modifyIORef' runs (+ 1) >> pure (runIdentity action)
                    run statement = REPL.execStatement repl (const counting) mempty uninterrupted statement >>= succeeded
                _ <- run "import Data.Functor.Identity"
                _ <- run "beast + 1"
                IORef.readIORef runs >>= (@?= 0)
                run "n <- pure beast :: Identity Int" >>= (@?= Statement.ExecResult{bound = ["n"], shown = Nothing})
                IORef.readIORef runs >>= (@?= 1)
                plainShown <$> run "n + 1" >>= (@?= Just "667")
        , HUnit.testCase "an action in a monad yet to be chosen runs in the host's monad" do
            withLoadedOn REPL.ioConfiguration{REPL.hostMonad = ''Identity} rc \Loaded{repl} -> do
                runs <- IORef.newIORef (0 :: Int)
                let counting = REPL.Runner \action -> IORef.modifyIORef' runs (+ 1) >> pure (runIdentity action)
                    run statement = REPL.execStatement repl (const counting) mempty uninterrupted statement >>= succeeded
                _ <- run "import Data.Functor.Identity"
                plainShown <$> run "pure beast" >>= (@?= Just "666")
                IORef.readIORef runs >>= (@?= 1)
        , HUnit.testCase "a statement that throws fails with its exception" do
            withLoaded rc \Loaded{repl} -> do
                statementIn repl uninterrupted "ioError (userError \"boom\")" >>= \case
                    Left (REPLFailure.ExceptionRaised exception) -> HUnit.assertBool (show exception) ("boom" `Text.isInfixOf` Text.pack (show exception))
                    other -> HUnit.assertFailure ("didn't raise: " <> show other)
                showing repl "beast" >>= (@?= Just "666")
        , HUnit.testCase "a signature and its binding submitted together are one declaration" do
            withLoaded rc \Loaded{repl} -> do
                exec repl "foo :: Int\nfoo = 2" >>= (@?= Statement.ExecResult{bound = ["foo"], shown = Nothing})
                showing repl "foo + 1" >>= (@?= Just "3")
        , HUnit.testCase "a declaration, a bind and an expression that uses both run in order, and the expression is shown" do
            withLoaded rc \Loaded{repl} -> do
                let block =
                        [text|
                            square :: Int -> Int
                            square n = n * n
                            x <- pure (square 4)
                            (x, square 3)
                            |]
                exec repl block >>= (@?= Statement.ExecResult{bound = ["square", "x", "it"], shown = Just (Display.Stack [Display.Plain "16", Display.Plain "9"])})
        , HUnit.testCase "a block that is indented as a whole is split at its own margin, and a signature of an operator goes with its equation" do
            withLoaded rc \Loaded{repl} -> do
                let block =
                        [text|
                              (+++) :: Int -> Int -> Int
                              a +++ b = a + b
                              1 +++ 2
                            |]
                exec repl block >>= (@?= Statement.ExecResult{bound = ["+++", "it"], shown = Just (Display.Plain "3")})
        , HUnit.testCase "a quotation, a string and a comment that run over lines at the margin are one item with the lines of their own" do
            withLoaded rc \Loaded{repl} -> do
                let block =
                        Text.unlines
                            [ "greeting :: Text.Text"
                            , "greeting = [text|dear"
                            , "foo = 1"
                            , "-- not a comment"
                            , ""
                            , "  indented"
                            , "|]"
                            , "poem = \"one\\"
                            , "\\two\""
                            , "{- a comment"
                            , "x = 2"
                            , "-}"
                            , "quoted <- pure [text|a"
                            , "b|]"
                            , "(greeting, poem, quoted)"
                            ]
                exec repl block >>= (@?= Statement.ExecResult{bound = ["poem", "greeting", "quoted", "it"], shown = Just (Display.Stack [Display.Plain "dear\nfoo = 1\n-- not a comment\n\n  indented\n", Display.Plain "onetwo", Display.Plain "a\nb"])})
        , HUnit.testCase "a raw quotation is its text as written: no interpolation, dollar signs and newlines kept" do
            withLoaded rc \Loaded{repl} -> do
                showing repl "([raw|a ${b} $$\n|] :: String)" >>= (@?= Just "a ${b} $$\n")
                showing repl "([raw|a |\\] b|] :: String)" >>= (@?= Just "a |] b")
        , HUnit.testCase "an expression with a type annotation is a statement, not a signature" do
            withLoaded rc \Loaded{repl} -> do
                showing repl "1 :: Int" >>= (@?= Just "1")
                showing repl "Nothing :: Maybe Int" >>= (@?= Just "Nothing")
        , HUnit.testCase "the last expression of a block is shown though declarations follow it" do
            withLoaded rc \Loaded{repl} -> do
                exec repl "1 + 1\nfoo = 2" >>= (@?= Statement.ExecResult{bound = ["it", "foo"], shown = Just (Display.Plain "2")})
        , HUnit.testCase "a value that a later statement follows is written to the output in its place, the last is shown, a unit expression and the binding and declaration items show nothing" do
            withLoaded rc \Loaded{repl} -> do
                (sink, heard) <- collecting
                let block =
                        [text|
                            x <- pure (3 :: Int)
                            x + 1
                            pure () :: IO ()
                            double :: Int -> Int
                            double n = n * 2
                            double x
                            "done"
                            |]
                REPL.withOutput repl sink (statementIn repl uninterrupted block) >>= succeeded >>= (@?= Statement.ExecResult{bound = ["x", "it", "it", "double", "it", "it"], shown = Just (Display.Plain "done")})
                heard >>= (@?= [(REPL.Value, "4\n"), (REPL.Value, "6\n")])
        , HUnit.testCase "a function of the Prelude's that an import has too is the session's own, and the import's when qualified" do
            withLoaded rc \Loaded{repl} -> do
                _ <- exec repl "import System.IO\nimport Data.List\nimport Data.Foldable (length)\nimport Data.Text qualified as T"
                showing repl "appendFile \"/dev/null\" (T.pack \"a\")\nlength (T.pack \"goat\")" >>= (@?= Just "4")
                showing repl "(Data.List.length [1, 2], sort [2, 1])" >>= (@?= Just "2\n1\n2")
        , HUnit.testCase "what a block emits and the values it shows come in the order of the statements" do
            withLoaded (["import Replumb", "import Replumb.Internal.Session qualified as Session"] <> rc) \Loaded{repl} -> do
                (sink, heard) <- collecting
                result <- REPL.withOutput repl sink (statementIn repl uninterrupted "Session.emit Session.Standard \"out\\n\"\n1 + 1\nSession.emit Session.Error \"err\\n\"\n2 + 2") >>= succeeded
                plainShown result @?= Just "4"
                heard >>= (@?= [(REPL.Standard, "out\n"), (REPL.Value, "2\n"), (REPL.Error, "err\n")])
        , HUnit.testCase "a declaration that fails in the middle of a block is named by its line, the items before it keep their bindings, and those after it don't run" do
            withLoaded rc \Loaded{repl} -> do
                statementIn
                    repl
                    uninterrupted
                    [text|
                    a <- pure (1 :: Int)
                    foo :: Int
                    foo = "no"
                    b <- pure (2 :: Int)
                    |]
                    >>= \case
                        Left failure@(REPLFailure.ItemFailed 2 2 source _) ->
                            HUnit.assertBool (show failure) ("foo = \"no\"" `Text.isInfixOf` source && "line 2" `Text.isInfixOf` Text.pack (show failure))
                        other -> HUnit.assertFailure ("didn't name the item: " <> show other)
                showing repl "a" >>= (@?= Just "1")
                statementIn repl uninterrupted "b" >>= \case
                    Left _ -> pure ()
                    Right result -> HUnit.assertFailure ("the item after the failure ran: " <> show result)
        , HUnit.testCase "no item runs of input with a quotation that ended early, whose text would be cut short" do
            withLoaded rc \Loaded{repl} -> do
                statementIn repl uninterrupted "said <- pure [text|run\n  |]\nand report|]" >>= either (const (pure ())) (HUnit.assertFailure . ("ran: " <>) . show)
                statementIn repl uninterrupted "said" >>= either (const (pure ())) (HUnit.assertFailure . ("bound: " <>) . show)
        , HUnit.testCase "a block of declarations, a signature and a function's clauses among them, and statements runs in order; its bindings last across statements, and the last value is shown" do
            withLoaded rc \Loaded{repl} -> do
                let block =
                        [text|
                            import Data.Char (toUpper)
                            double :: Int -> Int
                            double 0 = 0
                            double n = 2 * n
                            x <- pure (double 21)
                            shout s = map toUpper s ++ "!"
                            (x + 1, shout "hey")
                            |]
                exec repl block >>= (@?= Statement.ExecResult{bound = ["double", "x", "shout", "it"], shown = Just (Display.Stack [Display.Plain "43", Display.Plain "HEY!"])})
                showing repl "double x" >>= (@?= Just "84")
        , HUnit.testCase "GHCi's :t, :k, :i, :browse and :doc are the queries typeOf, kindOf and docOf, as the host brings them into scope" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                showing repl ":t beast" >>= (@?= Just "Int")
                showing repl ":type map" >>= (@?= Just "forall a b. (a -> b) -> [a] -> [b]")
                showing repl ":k Maybe" >>= (@?= Just "* -> *")
                showing repl ":i beast" >>= (@?= Just "-- RC\n-- | The number of the beast.\nbeast :: Int")
                showing repl ":doc beast" >>= (@?= Just "-- RC\n-- | The number of the beast.\nbeast :: Int")
                showing repl ":doc 'beast" >>= (@?= Just "-- RC\n-- | The number of the beast.\nbeast :: Int")
                showing repl ":browse Data.Maybe" >>= \listing -> HUnit.assertBool (show listing) (maybe False ("module Data.Maybe where" `Text.isInfixOf`) listing)
        , HUnit.testCase ":type +d defaults the type variables, as the prompt does" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                showing repl ":type 1" >>= (@?= Just "forall {a}. Num a => a")
                showing repl ":type +d 1" >>= (@?= Just "Integer")
        , HUnit.testCase ":instances lists the instances of a type or class" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                Just listing <- showing repl ":instances Maybe"
                HUnit.assertBool (show listing) ("Functor Maybe" `Text.isInfixOf` listing)
        , HUnit.testCase ":info! lists instances that :info leaves out because their types aren't in scope" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                _ <- exec repl ":module +Data.Functor.Compose"
                _ <- exec repl ":module -Data.Functor.Compose"
                Just narrow <- showing repl ":info Functor"
                Just wide <- showing repl ":info! Functor"
                HUnit.assertBool (show narrow) (not ("Compose" `Text.isInfixOf` narrow))
                HUnit.assertBool (show wide) ("Compose" `Text.isInfixOf` wide)
        , HUnit.testCase ":module +M imports a module and :module -M takes its import out again" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                rejected repl "sortOn negate [1 :: Int, 2]"
                _ <- exec repl ":module +Data.List"
                showing repl "sortOn negate [1 :: Int, 2]" >>= (@?= Just "2\n1")
                _ <- exec repl ":module -Data.List"
                rejected repl "sortOn negate [1 :: Int, 2]"
        , HUnit.testCase ":set -XEXTENSION turns an extension on and :unset -XEXTENSION off, for the statements and declarations that follow" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                showing repl "if | True -> 1 | otherwise -> (2 :: Int)" >>= (@?= Just "1")
                _ <- exec repl ":unset -XMultiWayIf"
                rejected repl "if | True -> 1 | otherwise -> (2 :: Int)"
                _ <- exec repl ":set -XMultiWayIf"
                showing repl "if | True -> 1 | otherwise -> (2 :: Int)" >>= (@?= Just "1")
                failing repl ":set -XNoSuchExtension" >>= \why -> HUnit.assertBool (Text.unpack why) ("unknown flags" `Text.isInfixOf` why)
        , HUnit.testCase "docOf gives a constructor's linear arrows only with LinearTypes on" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                plainDocOf repl "Just" >>= \shown -> HUnit.assertBool (Text.unpack shown) ("Just :: a -> Maybe a" `Text.isInfixOf` shown)
                _ <- exec repl ":set -XLinearTypes"
                plainDocOf repl "Just" >>= \shown -> HUnit.assertBool (Text.unpack shown) ("Just :: a %1 -> Maybe a" `Text.isInfixOf` shown)
        , HUnit.testCase "unscope takes a module, a value or a type out of scope, by the namespace of its name, as a statement" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                _ <- exec repl ":module +Data.List"
                _ <- exec repl "data Pet = Pet String"
                _ <- exec repl "let y = 1 :: Int"
                showing repl "sortOn negate [1 :: Int, 2]" >>= (@?= Just "2\n1")
                _ <- exec repl "unscope (Replumb.Haskell.Name (Just Replumb.Haskell.Modules) \"Data.List\")"
                rejected repl "sortOn negate [1 :: Int, 2]"
                _ <- exec repl "unscope (Replumb.Haskell.Name (Just Replumb.Haskell.Values) \"y\")"
                rejected repl "y"
                showing repl "case Pet \"rex\" of Pet name -> name" >>= (@?= Just "rex")
                _ <- exec repl "unscope ''Pet"
                rejected repl "Pet \"rex\""
                failing repl "unscope \"Nowhere\"" >>= \why -> HUnit.assertBool (Text.unpack why) ("'Nowhere' is no module, value or type in scope" `Text.isInfixOf` why)
        , HUnit.testCase "enable and disable take GHC's Extension, as :set -X and :unset -X, whose misspelling is refused" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                _ <- exec repl "disable GHC.LanguageExtensions.Type.MultiWayIf"
                rejected repl "if | True -> 1 | otherwise -> (2 :: Int)"
                _ <- exec repl "enable GHC.LanguageExtensions.Type.MultiWayIf"
                showing repl "if | True -> 1 | otherwise -> (2 :: Int)" >>= (@?= Just "1")
                _ <- exec repl ":set -XNoMultiWayIf"
                rejected repl "if | True -> 1 | otherwise -> (2 :: Int)"
                _ <- exec repl ":unset -XNoMultiWayIf"
                showing repl "if | True -> 1 | otherwise -> (2 :: Int)" >>= (@?= Just "1")
                rejected repl "enable GHC.LanguageExtensions.Type.NoSuchExtension"
        , HUnit.testCase "a statement that changes the scope or the extensions is given as a Setting, whether it is the function or the colon command" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                given <- IORef.newIORef []
                let running = REPL.execStatement repl (const (REPL.Runner id)) (\ran -> IORef.modifyIORef' given (<> [ran.item])) uninterrupted
                    kinds = map (\Statement.Item{kind, names, source} -> (kind, names, source)) <$> IORef.readIORef given
                    statements :: [Text.Text]
                    statements = ["let y = 1 :: Int", "unscope \"y\"", "enable GHC.LanguageExtensions.Type.LambdaCase", ":unset -XLambdaCase", ":module +Data.List", ":module -Data.List", "typeOf \"map\""]
                mapM_ (\statement -> running (Code.Code{Code.text = statement, Code.bindings = []}) >>= succeeded) statements
                kinds >>= (@?= zip3 [Statement.Let, Statement.Setting, Statement.Setting, Statement.Setting, Statement.Setting, Statement.Setting, Statement.Action] [["y"], [], [], [], [], [], ["it"]] statements)
        , HUnit.testCase "runInput runs a text in the statement's session: its bindings and imports stay, its output is the statement's, and its last value is shown" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                showing repl "runInput \"import Data.Char (ord)\\ny <- pure (ord 'a')\\ny + 1\"" >>= (@?= Just "98")
                showing repl "(y, ord 'b')" >>= (@?= Just "97\n98")
                showing repl "runInput \"let z = 5 :: Int\"\nz" >>= (@?= Just "5")
                showing repl "runInput \"z\" >> runInput \"pure ()\"" >>= (@?= Nothing)
                showing repl "runInput \"runInput \\\"currentInput\\\"\"" >>= maybe (HUnit.assertFailure "nothing shown") (\shown -> HUnit.assertBool (Text.unpack shown) ("runInput" `Text.isPrefixOf` shown))
                failing repl "runInput \"w <- pure (7 :: Int)\\nnowhere\"" >>= \why -> HUnit.assertBool (Text.unpack why) ("nowhere" `Text.isInfixOf` why)
                showing repl "w" >>= (@?= Just "7")
        , HUnit.testCase ":show bindings and :show imports list what the session has bound and imported" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                _ <- exec repl "mine <- pure (1 :: Int)"
                Just bound <- showing repl ":show bindings"
                HUnit.assertBool (show bound) ("mine" `Text.isInfixOf` bound)
                Just imported <- showing repl ":show imports"
                HUnit.assertBool (show imported) ("Data.Text" `Text.isInfixOf` imported)
        , HUnit.testCase "a GHCi command that the REPL leaves out says why, an unknown one lists the commands there are, and a command used wrongly says its usage" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                failing repl ":add Foo.hs" >>= \why -> HUnit.assertBool (Text.unpack why) (":add isn't in this REPL" `Text.isInfixOf` why)
                failing repl ":frobnicate" >>= \why -> HUnit.assertBool (Text.unpack why) ("is not a command of this REPL" `Text.isInfixOf` why)
                failing repl ":kind! Maybe" >>= \why -> HUnit.assertBool (Text.unpack why) ("is not a command of this REPL" `Text.isInfixOf` why)
                failing repl ":kind" >>= (@?= "usage: :kind TYPE")
                failing repl ":show nothing" >>= (@?= "usage: :show bindings or :show imports")
        , HUnit.testCase "the :{ and :} that GHCi wants around many lines are passed over" do
            withLoaded rc \Loaded{repl} -> do
                showing repl ":{\nlet twice :: Int -> Int\n    twice = (* 2)\n:}\ntwice 21" >>= (@?= Just "42")
                showing repl "let y = 1 :: Int\n:{\ny + 1\n:}" >>= (@?= Just "2")
        , HUnit.testCase ":load compiles a file as a module in scope, :reload compiles it as it is, a file that fails leaves the scope, and the REPL's bindings stay" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl, directory} -> do
                let file = directory </> "Shout.hs"
                    sibling = directory </> "Volume.hs"
                    shout factor = "module Shout where\nimport Volume (volume)\nshout :: Int -> Int\nshout n = n * " <> factor <> " + volume\n"
                writeFile sibling "module Volume where\nvolume :: Int\nvolume = 1\n"
                writeFile file (shout "2")
                exec repl (":load " <> Text.pack file) >>= (@?= Statement.ExecResult{bound = [], shown = Nothing})
                showing repl "shout 21" >>= (@?= Just "43")
                _ <- exec repl "kept <- pure (7 :: Int)"
                _ <- exec repl "let local = 5 :: Int"
                writeFile file (shout "3")
                exec repl ":reload" >>= (@?= Statement.ExecResult{bound = [], shown = Nothing})
                showing repl "shout 21" >>= (@?= Just "64")
                writeFile sibling "module Volume where\nvolume :: Int\nvolume = 10\n"
                _ <- exec repl "reload"
                showing repl "shout 21" >>= (@?= Just "73")
                writeFile file "module Shout where\nshout :: Int\nshout = 'x'\n"
                failing repl ":reload" >>= \why -> HUnit.assertBool (Text.unpack why) ("Shout.hs" `Text.isInfixOf` why && "Char" `Text.isInfixOf` why)
                failing repl (":load " <> Text.pack (directory </> "Missing.hs")) >>= \why -> HUnit.assertBool (Text.unpack why) ("Missing" `Text.isInfixOf` why)
                showing repl "shout 21" >>= (@?= Just "73")
                showing repl "kept + local" >>= (@?= Just "12")
        , HUnit.testCase "a module is optimised with what the libraries say of their functions, though the prompt read their interfaces first" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl, directory} -> do
                let file = directory </> "Heavy.hs"
                writeFile file "module Heavy where\nimport Data.Bits ((.&.))\nheavy :: Int -> Int\nheavy = go 0\n  where\n    go total n = if n == 0 then total else go (total + (truncate (sqrt (fromIntegral n :: Double)) .&. 1)) (n - 1)\n"
                _ <- exec repl "import System.Mem (getAllocationCounter)"
                showing repl "(truncate (sqrt (fromIntegral (9 :: Int) :: Double)) :: Int, Data.Bits.popCount (1 :: Int))" >>= (@?= Just "3\n1")
                _ <- exec repl (":load " <> Text.pack file)
                Directory.listDirectory directory >>= HUnit.assertBool "no file beside the source" . all (`notElem` ["Heavy.o", "Heavy.hi"])
                showing repl "do { before <- getAllocationCounter; Prelude.seq (heavy 1000000) (pure ()); after <- getAllocationCounter; pure (before - after < 1000000) }" >>= (@?= Just "True")
        , HUnit.testCase "definitions and statements with functions are optimised, with what the prompt has bound" do
            withLoaded rc \Loaded{repl} -> do
                _ <- exec repl "import System.Mem (getAllocationCounter)"
                _ <- exec repl "import Control.Monad (forM_)"
                _ <- exec repl "step <- pure (1 :: Int)"
                _ <- exec repl "heavy :: Int -> Int\nheavy = go 0 where { go total n = if n == 0 then total else go (total + step) (n - 1) }"
                let allocatesLittle action = showing repl ("do { before <- getAllocationCounter; _ <- " <> action <> "; after <- getAllocationCounter; pure (before - after < 1000000) }") >>= (@?= Just "True")
                allocatesLittle "Prelude.seq (heavy 1000000) (pure ())"
                allocatesLittle "forM_ [1 .. 1000000 :: Int] \\n -> if n < 0 then print n else pure ()"
                showing repl "heavy 1000000" >>= (@?= Just "1000000")
        , HUnit.testCase "definitions are in scope though the RC module has a main" do
            withLoaded (["main :: IO ()", "main = pure ()"] <> drop 2 rc) \Loaded{repl} -> do
                showing repl "two :: Int\ntwo = 2\ndouble n = n * two\ndata Pet = Pet {name :: String}\nclass Named a where { called :: a -> String; called _ = \"it\" }\ninstance Named Pet\ninstance Named Int where { called = show }\n(two, double 3, (Pet \"rex\").name, called (Pet \"rex\"), called two)" >>= (@?= Just "2\n6\nrex\nit\n2")
        , HUnit.testCase "definitions see all that came before them, bound in any way, and keep it when its name is bound again" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                _ <- exec repl "module Tripled where\ntripled :: Int -> Int\ntripled n = n * 3"
                _ <- exec repl "pair@(one, word) <- pure (1 :: Int, \"word\" :: String)"
                _ <- exec repl "let square n = n * n"
                _ <- exec repl "let late = error \"late\" :: Int"
                _ <- exec repl "data Shape = Dot | Circle Int | Named {name :: String} deriving (Eq, Show)"
                _ <- exec repl "class Sized a where { size :: a -> Int; size _ = one }"
                _ <- exec repl "instance Sized Shape where { size (Circle r) = square r + beast; size (Named n) = length n; size Dot = tripled 5 }"
                _ <- exec repl "instance Sized Bool"
                _ <- exec repl "sizes :: Bool -> [Int]\nsizes strict = if strict then [late] else [size (Circle 2), size (Named word), size Dot, size True, fst pair]"
                showing repl "sizes False" >>= (@?= Just "670\n4\n15\n1\n1")
                failing repl "sizes True" >>= \why -> HUnit.assertBool (Text.unpack why) ("late" `Text.isInfixOf` why)
                _ <- exec repl "square n = n + 0"
                _ <- exec repl "one <- pure 'c'"
                showing repl "(take 1 (sizes False), size True, one)" >>= (@?= Just "670\n1\n'c'")
        , HUnit.testCase "a statement that is a module is loaded as a file is, in place of the one of its name, and one that doesn't compile leaves it" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl, directory} -> do
                _ <- exec repl "outside = 1 :: Int"
                exec repl "-- | Twice.\n{-# LANGUAGE MagicHash #-}\n\nmodule Deep.Twice (twice) where\n\nimport Data.List qualified as List\n\ntwice :: Int -> Int\ntwice n = List.foldl' (+) 0 [n, n]\n" >>= (@?= Statement.ExecResult{bound = [], shown = Nothing})
                showing repl "twice 21" >>= (@?= Just "42")
                _ <- exec repl "module Thrice where\nimport Deep.Twice (twice)\nthrice :: Int -> Int\nthrice n = twice n + n"
                showing repl "thrice 2" >>= (@?= Just "6")
                failing repl "module Deep.Twice where\ntwice :: Int -> Int\ntwice n = outside" >>= \why -> HUnit.assertBool (Text.unpack why) ("Twice.hs:3:" `Text.isInfixOf` why && "outside" `Text.isInfixOf` why)
                failing repl "module Deep.Twice where\ntwice = (" >>= \why -> HUnit.assertBool (Text.unpack why) ("parse error" `Text.isInfixOf` why)
                showing repl "(twice 1, thrice 1)" >>= (@?= Just "2\n3")
                _ <- exec repl "module Deep.Twice where\ntwice :: Int -> Int\ntwice n = n * 20"
                showing repl "(twice 1, thrice 1)" >>= (@?= Just "20\n21")
                let file = directory </> "Twice.hs"
                writeFile file "module Mine where\nmine :: Int\nmine = 1\n"
                _ <- exec repl (":load " <> Text.pack file)
                _ <- exec repl "module Mine where\nmine :: Int\nmine = 2"
                showing repl "(mine, thrice 1)" >>= (@?= Just "2\n21")
        , HUnit.testCase "a module that fails to load leaves those that it would have replaced, used or not" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl, directory} -> do
                let file name = directory </> name <> ".hs"
                writeFile (file "Base") "module Base where\nbase :: Int\nbase = 1\n"
                writeFile (file "Top") "module Top (top, base) where\nimport Base\ntop :: Int\ntop = base + 1\n"
                _ <- exec repl (":load " <> Text.pack (file "Top"))
                writeFile (file "Base") "module Base where\nbase :: String\nbase = \"changed\"\n"
                _ <- failing repl ":reload"
                showing repl "(top, base)" >>= (@?= Just "2\n1")
        , HUnit.testCase "a module that :load compiled has its documentation, though no interface file was written" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl, directory} -> do
                let file = directory </> "Quiet.hs"
                writeFile file "-- | Says nothing.\nmodule Quiet where\nquiet :: Int\nquiet = 1\n"
                _ <- exec repl (":load " <> Text.pack file)
                _ <- exec repl "documented <- docOf \"Quiet\""
                showing repl "\"Says nothing.\" `Text.isInfixOf` Text.pack (show documented)" >>= (@?= Just "True")
        , HUnit.testCase "loading a generation unloads the files that were loaded" do
            withLoaded ("import Replumb.Introspection" : rc) \loaded@Loaded{repl, directory} -> do
                let file = directory </> "Shout.hs"
                writeFile file "module Shout where\nshout :: Int\nshout = 1\n"
                _ <- exec repl (":load " <> Text.pack file)
                showing repl "shout" >>= (@?= Just "1")
                rebuild loaded
                rejected repl "shout"
                exec repl ":reload" >>= (@?= Statement.ExecResult{bound = [], shown = Nothing})
                rejected repl "shout"
        , HUnit.testCase "statements on one line are separated by semicolons" do
            withLoaded rc \Loaded{repl} -> do
                exec repl "x <- pure (1 :: Int); y <- pure (x + 1)" >>= (@?= Statement.ExecResult{bound = ["x", "y"], shown = Nothing})
                showing repl "x + y" >>= (@?= Just "3")
        , HUnit.testCase "a declaration splice is one when it is written $(…), and an expression with a splice is a statement" do
            withLoaded rc \Loaded{repl} -> do
                exec repl "import Language.Haskell.TH qualified as TH\n$(pure [])\nfoo = 1 :: Int" >>= (@?= Statement.ExecResult{bound = ["foo"], shown = Nothing})
                showing repl "foo + $(TH.litE (TH.integerL 3))" >>= (@?= Just "4")
        , HUnit.testCase "declarations, statements and semicolons mixed on lines are split where GHC's layout does" do
            withLoaded rc \Loaded{repl} -> do
                exec repl "x <- pure (1 :: Int); let y = x + 1\nf :: Int -> Int; f n = n * 2\nf y" >>= (@?= Statement.ExecResult{bound = ["x", "y", "f", "it"], shown = Just (Display.Plain "4")})
        , HUnit.testCase "a block whose item fails says which, ran the items before it, and keeps what they bound" do
            withLoaded rc \Loaded{repl} -> do
                statementIn
                    repl
                    uninterrupted
                    [text|
                    a <- pure (1 :: Int)
                    b <- ioError (userError "boom")
                    c <- pure (3 :: Int)
                    |]
                    >>= \case
                        Left failure@(REPLFailure.ItemFailed 2 2 source _) ->
                            HUnit.assertBool (show failure) ("b <- ioError" `Text.isInfixOf` source && "boom" `Text.isInfixOf` Text.pack (show failure))
                        other -> HUnit.assertFailure ("didn't name the item: " <> show other)
                showing repl "a" >>= (@?= Just "1")
                statementIn repl uninterrupted "c" >>= \case
                    Left _ -> pure ()
                    Right result -> HUnit.assertFailure ("the item after the failure ran: " <> show result)
        , HUnit.testCase "an interrupted statement stops, and the repl runs the next with what was bound before" do
            withLoaded rc \Loaded{repl} -> do
                exec repl "x <- pure (beast + 1)" >>= (@?= Statement.ExecResult{bound = ["x"], shown = Nothing})
                Monad.forM_
                    [ "let spin :: Int -> IO (); spin n = n `seq` spin (n + 1) in spin 0"
                    , "let spin :: Int -> Int; spin n = n `seq` spin (n + 1) in spin 0"
                    , "still 5"
                    ]
                    \looping -> do
                        _ <- exec repl "still :: Int -> Int\nstill n = still (if n > 100 then n - 100 else n + 1)"
                        interrupted <- (\elapsed -> STM.readTVar elapsed >>= STM.check) <$> STM.registerDelay 300000
                        statementIn repl interrupted looping >>= \case
                            Left REPLFailure.Interrupted -> pure ()
                            other -> HUnit.assertFailure ("not interrupted: " <> show other)
                showing repl "x" >>= (@?= Just "667")
        , HUnit.testCase "completions, queries and other statements are answered while a statement runs, and what it binds is in scope once it ends" do
            withLoaded rc \Loaded{repl} -> do
                [started, gate] <- bindGates repl ["started", "gate"]
                running <- Async.async (statementIn repl uninterrupted "x <- putMVar started () >> takeMVar gate >> pure (beast + 1)")
                MVar.takeMVar started
                Completion.suggestIn repl "bea" >>= succeeded <&> fmap (.label) . (.candidates) >>= \labels -> HUnit.assertBool (show labels) ("beast" `elem` labels)
                (REPL.introspection repl).typeOf "beast" >>= succeeded >>= (@?= "Int")
                showing repl "beast + 1" >>= (@?= Just "667")
                rejected repl "x"
                MVar.putMVar gate ()
                Async.wait running >>= succeeded >>= (@?= Statement.ExecResult{bound = ["x"], shown = Nothing})
                showing repl "x" >>= (@?= Just "667")
        , HUnit.testCase "statements run at once: a later one ends first, and each binds when its own ends" do
            withLoaded rc \Loaded{repl} -> do
                [startedA, gateA, startedB, gateB] <- bindGates repl ["startedA", "gateA", "startedB", "gateB"]
                first <- Async.async (statementIn repl uninterrupted "a <- putMVar startedA () >> takeMVar gateA >> pure (1 :: Int)")
                MVar.takeMVar startedA
                second <- Async.async (statementIn repl uninterrupted "b <- putMVar startedB () >> takeMVar gateB >> pure (2 :: Int)")
                MVar.takeMVar startedB
                MVar.putMVar gateB ()
                Async.wait second >>= succeeded >>= (@?= Statement.ExecResult{bound = ["b"], shown = Nothing})
                showing repl "b" >>= (@?= Just "2")
                rejected repl "a"
                MVar.putMVar gateA ()
                Async.wait first >>= succeeded >>= (@?= Statement.ExecResult{bound = ["a"], shown = Nothing})
                showing repl "(a, b)" >>= (@?= Just "1\n2")
        , HUnit.testCase "expressions that run at once each show their own value" do
            withLoaded rc \Loaded{repl} -> Monad.replicateM_ 20 do
                let numbers = map (Text.pack . show) [1 .. 8 :: Int]
                Async.forConcurrently numbers (\number -> showing repl (number <> " + 0")) >>= (@?= map Just numbers)
        , HUnit.testCase "what an input has bound stays what it means by the names, whatever binds them meanwhile, and the scope has what was bound last" do
            withLoaded rc \Loaded{repl} -> do
                [started, gate] <- bindGates repl ["started", "gate"]
                running <- Async.async (statementIn repl uninterrupted "x <- pure (1 :: Int)\nf :: Int -> Int\nf = (+ x)\nlet y = 10\n100\nputMVar started () >> takeMVar gate >> pure 5\n(x, f 1, y, it)")
                MVar.takeMVar started
                _ <- exec repl "x <- pure 'x'\nf = 'f'\nlet y = 'y'\n'i'"
                MVar.putMVar gate ()
                Async.wait running >>= succeeded >>= (@?= Just "1\n2\n10\n5") . plainShown
                showing repl "(x, f, y)" >>= (@?= Just "'x'\n'f'\n'y'")
        , HUnit.testCase "a name that an input unscopes is gone for it too" do
            withLoaded ("import Replumb.Introspection" : rc) \Loaded{repl} -> do
                [started, gate] <- bindGates repl ["started", "gate"]
                running <- Async.async (statementIn repl uninterrupted "x <- pure 1\nunscope \"x\"\nputMVar started () >> takeMVar gate\nx")
                MVar.takeMVar started
                _ <- exec repl "x <- pure 2"
                MVar.putMVar gate ()
                Async.wait running >>= succeeded >>= (@?= Just "2") . plainShown
                statementIn repl uninterrupted "x <- pure 1\nunscope \"x\"\nx" >>= \case
                    Left (REPLFailure.ItemFailed 3 _ _ _) -> pure ()
                    other -> HUnit.assertFailure (show other)
        , HUnit.testCase "a list with no end is shown as it comes, until it is interrupted" do
            withLoaded rc \Loaded{repl} -> do
                written <- IORef.newIORef mempty
                sink <- REPL.textSink 1 (const (\text -> IORef.modifyIORef' written (<> text)))
                interrupted <- (\elapsed -> STM.readTVar elapsed >>= STM.check) <$> STM.registerDelay 1500000
                REPL.withOutput repl sink (statementIn repl interrupted "[beast ..]") >>= \case
                    Left REPLFailure.Interrupted -> pure ()
                    other -> HUnit.assertFailure ("not interrupted: " <> show other)
                text <- IORef.readIORef written
                HUnit.assertBool (Text.unpack (Text.take 100 text)) ("666\n667\n668\n" `Text.isPrefixOf` text)
        , HUnit.testCase "what an interrupted statement had made is given back" do
            withLoaded rc \Loaded{repl} -> do
                let live = Monad.replicateM_ 3 (Mem.performMajorGC >> Concurrent.threadDelay 100000) >> Stats.gcdetails_live_bytes . Stats.gc <$> Stats.getRTSStats
                before <- live
                -- as bytecode, as an object, and before there is a value
                Monad.forM_ ["sum (reverse (enumFrom (1 :: Integer)))", "sum (reverse [1 :: Integer ..])", "print (sum (reverse (enumFrom (1 :: Integer))))"] \endless -> do
                    interrupted <- (\elapsed -> STM.readTVar elapsed >>= STM.check) <$> STM.registerDelay 1500000
                    statementIn repl interrupted endless >>= \case
                        Left REPLFailure.Interrupted -> pure ()
                        other -> HUnit.assertFailure ("not interrupted: " <> show other)
                    after <- live
                    HUnit.assertBool (show (endless, before, after)) (after < before + 50000000)
        , HUnit.testCase "interrupting a running statement leaves the others running" do
            withLoaded rc \Loaded{repl} -> do
                [startedA, _, startedB, gateB] <- bindGates repl ["startedA", "gateA", "startedB", "gateB"]
                interruption <- STM.newTVarIO False
                first <- Async.async (statementIn repl (STM.readTVar interruption >>= STM.check) "a <- putMVar startedA () >> takeMVar gateA >> pure (1 :: Int)")
                MVar.takeMVar startedA
                second <- Async.async (statementIn repl uninterrupted "b <- putMVar startedB () >> takeMVar gateB >> pure (2 :: Int)")
                MVar.takeMVar startedB
                STM.atomically (STM.writeTVar interruption True)
                Async.wait first >>= \case
                    Left REPLFailure.Interrupted -> pure ()
                    other -> HUnit.assertFailure ("not interrupted: " <> show other)
                Async.poll second >>= maybe (pure ()) (\_ -> HUnit.assertFailure "the other statement ended")
                MVar.putMVar gateB ()
                Async.wait second >>= succeeded >>= (@?= Statement.ExecResult{bound = ["b"], shown = Nothing})
                showing repl "b" >>= (@?= Just "2")
                rejected repl "a"
        , HUnit.testCase "a statement runs in the directory of the session when it was compiled: a cd moves the statements after it, and not the process, nor one that runs" do
            withLoaded (["import Replumb"] <> rc) \Loaded{repl, directory} -> do
                Directory.createDirectoryIfMissing True (directory </> "a")
                here <- Directory.getCurrentDirectory
                REPL.inSession repl (Files.cd (Files.literal directory))
                [started, gate] <- bindGates repl ["started", "gate"]
                running <- Async.async (statementIn repl uninterrupted "p <- putMVar started () >> takeMVar gate >> (show <$> pwd)")
                MVar.takeMVar started
                showing repl "show <$> pwd" >>= (@?= Just (Text.pack (show (Complete.Path directory))))
                _ <- exec repl "cd \"a\""
                showing repl "show <$> pwd" >>= (@?= Just (Text.pack (show (Complete.Path (directory </> "a")))))
                showing repl "async (show <$> pwd) >>= await" >>= (@?= Just (Text.pack (show (Complete.Path (directory </> "a")))))
                MVar.putMVar gate ()
                _ <- Async.wait running >>= succeeded
                showing repl "p" >>= (@?= Just (Text.pack (show (Complete.Path directory))))
                Directory.getCurrentDirectory >>= (@?= here)
                REPL.inSession repl Files.pwd >>= (@?= Complete.Path (directory </> "a"))
        , HUnit.testCase "a statement's output goes to the sink of whoever started it, also from its async threads, each statement's to its own" do
            withLoaded (["import Replumb", "import Replumb.Internal.Session qualified as Session"] <> rc) \Loaded{repl} -> do
                (sinkA, heardA) <- collecting
                (sinkB, heardB) <- collecting
                [startedA, gateA, startedB, gateB] <- bindGates repl ["startedA", "gateA", "startedB", "gateB"]
                first <- Async.async (REPL.withOutput repl sinkA (statementIn repl uninterrupted "putMVar startedA () >> takeMVar gateA >> Session.emit Session.Standard \"from a\\n\" >> (async (Session.emit Session.Error \"child of a\\n\") >>= await)"))
                MVar.takeMVar startedA
                second <- Async.async (REPL.withOutput repl sinkB (statementIn repl uninterrupted "putMVar startedB () >> takeMVar gateB >> Session.emit Session.Standard \"from b\\n\""))
                MVar.takeMVar startedB
                MVar.putMVar gateB () >> MVar.putMVar gateA ()
                _ <- Async.wait first >>= succeeded
                _ <- Async.wait second >>= succeeded
                heardA >>= (@?= [(REPL.Standard, "from a\n"), (REPL.Error, "child of a\n")])
                heardB >>= (@?= [(REPL.Standard, "from b\n")])
        , HUnit.testCase "sessions of a REPL share GHC's scope: what one defines, imports or binds is in the others, and a reload empties all" do
            withLoaded rc \loaded@Loaded{repl, directory} -> do
                other <- REPL.newSession repl directory Map.empty
                _ <- exec repl "double :: Int -> Int\ndouble n = n * 2"
                _ <- exec repl "let y = double beast"
                _ <- exec repl "import Data.Char"
                _ <- exec repl "x <- pure beast"
                showing other "double 2" >>= (@?= Just "4")
                showing other "y" >>= (@?= Just "1332")
                showing other "ord 'a'" >>= (@?= Just "97")
                showing other "x" >>= (@?= Just "666")
                _ <- exec other "x <- pure (7 :: Int)"
                showing repl "x" >>= (@?= Just "7")
                _ <- exec other "data Colour = Red | Green deriving Show\ninstance Eq Colour where _ == _ = True"
                showing repl "Red == Green" >>= (@?= Just "True")
                third <- REPL.newSession repl directory Map.empty
                showing third "double (y + 1)" >>= (@?= Just "2666")
                showing third "x" >>= (@?= Just "7")
                _ <- exec repl "double n = n * 3"
                showing other "double 2" >>= (@?= Just "6")
                reload loaded rc
                mapM_ (\session -> mapM_ (rejected session) ["double 1", "y", "x"]) [repl, other]
        , HUnit.testCase "sessions have the directory and environment they were made with, which a cd and a scope in one leave alone in the others" do
            withLoaded (["import Replumb", "import Replumb.Scope qualified as Scope", "import Replumb.Internal.Session qualified as Session", "import Data.Map.Strict qualified as Map"] <> rc) \Loaded{repl, directory} -> do
                Directory.createDirectoryIfMissing True (directory </> "a")
                Directory.createDirectoryIfMissing True (directory </> "b")
                path <- Environment.getEnv "PATH"
                a <- REPL.newSession repl (directory </> "a") (Map.fromList [("PATH", path), ("REPLUMB_WINDOW", "a")])
                b <- REPL.newSession repl (directory </> "b") (Map.fromList [("PATH", path), ("REPLUMB_WINDOW", "b")])
                let variable session = showing session "(.stdout) <$> [sh|printenv REPLUMB_WINDOW|]"
                REPL.inSession a Files.pwd >>= (@?= Complete.Path (directory </> "a"))
                REPL.inSession b Files.pwd >>= (@?= Complete.Path (directory </> "b"))
                variable a >>= (@?= Just "a\n")
                variable b >>= (@?= Just "b\n")
                showing a "(.stdout) <$> [sh|pwd|]" >>= (@?= Just (Text.pack (directory </> "a") <> "\n"))
                _ <- exec a "cd \"..\""
                REPL.inSession b Files.pwd >>= (@?= Complete.Path (directory </> "b"))
                _ <- exec a "Scope.enter (Session.Layer [] (Map.fromList [(\"REPLUMB_WINDOW\", \"scoped\")]))"
                variable a >>= (@?= Just "scoped\n")
                variable b >>= (@?= Just "b\n")
                _ <- exec a "exit"
                variable a >>= (@?= Just "a\n")
        , HUnit.testCase "a statement that fails, ends its own thread or exits leaves the other sessions working" do
            withLoaded (["import Control.Exception", "import System.Exit", "import Control.Concurrent"] <> rc) \Loaded{repl, directory} -> do
                other <- REPL.newSession repl directory Map.empty
                _ <- exec other "survivor <- pure (42 :: Int)"
                mapM_
                    (\statement -> statementIn repl uninterrupted statement >>= either (const (pure ())) (\_ -> HUnit.assertFailure ("did not fail: " <> Text.unpack statement)))
                    ["error \"boom\" :: IO ()", "exitWith (ExitFailure 3) :: IO ()", "throwIO (userError \"no\") :: IO ()", "(evaluate (length [1 :: Int ..]) >> pure ()) `seq` (throwIO StackOverflow :: IO ())"]
                _ <- exec repl "_ <- forkIO (throwIO (userError \"in a thread\"))"
                showing other "survivor + 1" >>= (@?= Just "43")
                showing repl "beast" >>= (@?= Just "666")
        , HUnit.testCase "a statement that ends after the scope was loaded again fails and binds nothing" do
            withLoaded rc \loaded@Loaded{repl} -> do
                [started, gate] <- bindGates repl ["started", "gate"]
                running <- Async.async (statementIn repl uninterrupted "a <- putMVar started () >> takeMVar gate >> pure (1 :: Int)")
                MVar.takeMVar started
                rebuild loaded
                MVar.putMVar gate ()
                Async.wait running >>= \case
                    Left REPLFailure.ScopeReplaced -> pure ()
                    other -> HUnit.assertFailure ("not dropped: " <> show other)
                rejected repl "a"
        , HUnit.testCase "a statement that doesn't type check fails with GHC's diagnostics" do
            withLoaded rc \Loaded{repl} -> rejected repl "beast && True"
        , HUnit.testCase "a reload discards the session's bindings" do
            withLoaded rc \loaded@Loaded{repl} -> do
                _ <- exec repl "let y = beast + 1"
                _ <- exec repl "double n = n * 2 :: Int"
                _ <- exec repl "x <- pure beast"
                reload loaded rc
                mapM_ (rejected repl) ["y", "double 1", "x"]
        , HUnit.testCase "unscope unbinds a value, whichever way it was bound, and refuses what isn't in scope" do
            withLoaded rc \Loaded{repl} -> do
                _ <- exec repl "x <- pure beast"
                _ <- exec repl "let y = beast + 1"
                _ <- exec repl "double n = n * 2 :: Int"
                _ <- exec repl "z <- pure (double beast)"
                mapM_ (\name -> REPL.unscope repl name >>= succeeded) ["x", "y", "double"]
                mapM_ (rejected repl) ["x", "y", "double 1"]
                showing repl "z" >>= (@?= Just "1332")
                REPL.unscope repl "x" >>= \case
                    Left (REPLFailure.NothingToUnscope "x") -> pure ()
                    other -> HUnit.assertFailure (show other)
                _ <- exec repl "x <- pure (2 :: Int)"
                showing repl "x" >>= (@?= Just "2")
        , HUnit.testCase "a name that a binding hid means what the RC module or an import has it mean once unscope takes the binding out, however often it was bound" do
            withLoaded rc \Loaded{repl} -> do
                mapM_ (exec repl) ["let beast = 'b'", "let beast = \"b\"", "let words = 'w'"]
                mapM_ (\name -> REPL.unscope repl name >>= succeeded) ["beast", "words"]
                showing repl "show (beast, words \"a b\")" >>= (@?= Just "(666,[\"a\",\"b\"])")
        , HUnit.testCase "a statement says which names it has hide an import's, once for each, by the name that still means it" do
            withLoaded (["import Data.List qualified as List"] <> rc) \Loaded{repl} -> do
                written <- IORef.newIORef ""
                let saying statement = do
                        IORef.writeIORef written ""
                        _ <- REPL.withOutput repl REPL.Sink{REPL.write = \_ bytes -> IORef.modifyIORef' written (<> bytes), REPL.value = const (pure ()), REPL.colours = False, REPL.identity = 0} (exec repl statement)
                        IORef.readIORef written
                saying "import Data.Char qualified as C\nimport Data.Char (isDigit)" >>= (@?= "")
                saying "let isDigit = 'd'" >>= (@?= "isDigit now hides Data.Char.isDigit, which still works by that name\n")
                saying "let isDigit = 'e'" >>= (@?= "")
                saying "isUpper <- pure 'u'\n'x'" >>= (@?= "")
                showing repl "Data.Char.isDigit '1'" >>= (@?= Just "True")
                saying "beast n = n :: Int" >>= (@?= "beast now hides RC.beast, which still works by that name\n")
        , HUnit.testCase "a submitted statement is recorded without trailing spaces, or spaces before a closing paren outside a string" do
            withREPL \repl _ -> do
                given <- IORef.newIORef []
                let running = REPL.execStatement repl (const (REPL.Runner id)) (\ran -> IORef.modifyIORef' given (<> [ran.item.source])) uninterrupted
                mapM_ (\statement -> running statement >>= succeeded) ["let w = (negate 666 )  \n\n", "let v = (length (\"a )\" :: String) )"]
                IORef.readIORef given >>= (@?= ["let w = (negate 666)", "let v = (length (\"a )\" :: String))"])
        , HUnit.testCase "the dashes in a command quotation start no comment, but those in an interpolation in it do" do
            case Completion.scan "f [sh'|mpv --no-video a|] x)" of
                Completion.Closed rest -> rest @?= ""
                Completion.Open{} -> HUnit.assertFailure "the paren that closes was not found"
            case Completion.scan "f [sh|mpv #{g -- a|] x)" of
                Completion.Closed _ -> HUnit.assertFailure "found a paren that closes"
                Completion.Open{} -> pure ()
        , HUnit.testCase "module names complete after import and qualified, by prefix and by initials, and not at the alias" $ withREPL \repl _ -> do
            let labelsAfter before = Completion.suggestIn repl before >>= succeeded <&> fmap (.label) . (.candidates)
            labelsAfter "import Data.Text.I" >>= HUnit.assertBool "Data.Text.IO" . elem "Data.Text.IO"
            labelsAfter "import qualified Data.Text.I" >>= HUnit.assertBool "Data.Text.IO" . elem "Data.Text.IO"
            labelsAfter "putStrLn \"x\"\nimport Data.Text.I" >>= HUnit.assertBool "Data.Text.IO" . elem "Data.Text.IO"
            labelsAfter "import D.T.I" >>= HUnit.assertBool "Data.Text.IO" . elem "Data.Text.IO"
            labelsAfter "import Data.Text qualified as T" >>= (@?= [])
            labelsAfter "import Data.Text a" >>= (@?= [])
            (\labels -> "Data.Text" `elem` labels && "Data.Text.IO" `elem` labels) <$> labelsAfter "import Data.Te" >>= HUnit.assertBool "Data.Text and Data.Text.IO"
        , HUnit.testCase "a module name completes where a ModuleName is asked for, and as the qualifier of a name in code or a string" $ withREPL \repl _ -> do
            _ <- exec repl "import Replumb.Introspection"
            let labelsAfter before = Completion.suggestIn repl before >>= succeeded <&> fmap (.label) . (.candidates)
                replacementsAfter before = Completion.suggestIn repl before >>= succeeded <&> fmap (.replacement) . (.candidates)
            labelsAfter "modulesUnder \"Data.Char" >>= (@?= ["Data.Char", "Data.Char.Patterns"])
            replacementsAfter "modulesUnder \"Data.Char" >>= (@?= ["\"Data.Char\"", "\"Data.Char.Patterns\""])
            labelsAfter "modulesUnder \"D.Ch" >>= (@?= ["Data.Char"])
            replacementsAfter "typeOf \"Data.Cha" >>= (@?= ["\"Data.Char.", "\"Data.Char.Patterns."])
            labelsAfter "typeOf \"Data.Char.isAl" >>= (@?= ["Data.Char.isAlpha", "Data.Char.isAlphaNum"])
            replacementsAfter "typeOf \"Data.Char.isAlphaN" >>= (@?= ["\"Data.Char.isAlphaNum\""])
            labelsAfter "Data.Char.isAlphaN" >>= (@?= ["Data.Char.isAlphaNum"])
            replacementsAfter "Data.Cha" >>= (@?= ["Data.Char.", "Data.Char.Patterns."])
            labelsAfter "Replumb.G" >>= (@?= ["Replumb.Glob", "Replumb.grep", "Replumb.Generation", "Replumb.Generation.Build", "Replumb.Git"])
            labelsAfter "Replumb.Git.pul" >>= (@?= ["Replumb.Git.pull", "Replumb.Git.pullRev"])
            labelsAfter "Replumb.Git.pR" >>= (@?= ["Replumb.Git.pullRev"])
            labelsAfter "Replumb.G.pul" >>= (@?= ["Replumb.Git.pull", "Replumb.Git.pullRev"])
            labelsAfter "R.G.pul" >>= (@?= ["Replumb.Git.pull", "Replumb.Git.pullRev"])
            labelsAfter "D.C.isAlphaN" >>= (@?= ["Data.Char.isAlphaNum"])
            _ <- exec repl "data DataThing = DataThing"
            labelsAfter "Data" >>= \labels -> HUnit.assertBool (show labels) ("Data" `elem` labels && "DataThing" `elem` labels)
            replacementsAfter "Dat" >>= \replacements -> HUnit.assertBool (show replacements) ("Data." `elem` replacements)
        , HUnit.testCase "each item that ran is given in order with what it is, those before a failing item too" do
            withREPL \repl _ -> do
                given <- IORef.newIORef []
                let running = REPL.execStatement repl (const (REPL.Runner id)) (\ran -> IORef.modifyIORef' given (<> [ran.item])) uninterrupted
                    kinds = map (\Statement.Item{kind, names} -> (kind, names)) <$> IORef.readIORef given
                _ <- running "import Data.Char (toUpper)\ndata Pet = Pet String\nnamed :: Pet -> String\nnamed (Pet name) = map toUpper name\nlet rex = Pet \"rex\"\nn <- pure (3 :: Int)\nm <- pure n\nprint m" >>= succeeded
                kinds >>= (@?= [(Statement.Import, []), (Statement.Declaration, ["named", "Pet"]), (Statement.Let, ["rex"]), (Statement.Action, ["n"]), (Statement.Action, ["m"]), (Statement.Action, ["it"])])
                IORef.writeIORef given []
                _ <- running "let k = 1 :: Int\nthis is wrong\nlet j = 2 :: Int"
                (map (.source) <$> IORef.readIORef given) >>= (@?= ["let k = 1 :: Int"])
        , HUnit.testCase "the names an action bound are given with their values as CBOR, or as unserialisable where their type has no Serialise instance or the value doesn't serialise, and code with such a binding binds the name again" do
            withREPL \repl _ -> do
                given <- IORef.newIORef []
                let running = REPL.execStatement repl (const (REPL.Runner id)) (\ran -> traverse (\bound -> (,) bound.name <$> bound.serialised) ran.bounds >>= \values -> IORef.modifyIORef' given (<> values)) uninterrupted
                _ <- running "import System.IO\nimport GHC.Generics (Generic)\nimport Codec.Serialise (Serialise)\ndata Pet = Pet {name :: String, age :: Int} deriving (Show, Generic)\ninstance Serialise Pet" >>= succeeded
                _ <- running "xs <- pure [1, 2, 3 :: Int]\npet <- pure (Pet \"rex\" 3)\nh <- pure stdout\nf <- pure (+ (1 :: Int))\nu <- pure (undefined :: Int)\n(a, b) <- pure ('x', 2 :: Int)\nlet l = 1 :: Int\nxs `seq` pure ()" >>= succeeded
                bounds <- IORef.readIORef given
                map fst bounds @?= ["xs", "pet", "h", "f", "u", "a", "b"]
                [(_, Statement.Captured xs), (_, Statement.Captured pet), (_, Statement.Unserialisable), (_, Statement.Unserialisable), (_, Statement.Unserialisable), (_, Statement.Captured _), (_, Statement.Captured _)] <- pure bounds
                (xs.typeName, pet.typeName) @?= ("GHC.Types.List GHC.Types.Int", "Pet")
                _ <- succeeded =<< REPL.execStatement repl (const (REPL.Runner id)) mempty uninterrupted Code.Code{Code.text = "", Code.bindings = [xs{Code.variable = "ys"}, pet{Code.variable = "dog"}]}
                showing repl "(ys, dog)" >>= (@?= Just "([1,2,3],Pet {name = \"rex\", age = 3})")
        , HUnit.testCase "a value too large to save, or infinite, is given as such, in bounded memory, and the statement's names stay bound" do
            withREPL \repl _ -> do
                given <- IORef.newIORef []
                let running = REPL.execStatement repl (const (REPL.Runner id)) (\ran -> traverse (\bound -> (,) bound.name <$> bound.serialised) ran.bounds >>= \values -> IORef.modifyIORef' given (<> values)) uninterrupted
                _ <- running "numbers <- pure [1 ..]\nletters <- pure (cycle \"ab\")\nwithin <- pure (Just (concatMap show [1 ..]))\nlong <- pure (replicate 17000000 'a')\nshort <- pure (replicate 16000000 'a')" >>= succeeded
                bounds <- IORef.readIORef given
                [name | (name, Statement.TooLarge) <- bounds] @?= ["numbers", "letters", "within", "long"]
                [name | (name, Statement.Captured _) <- bounds] @?= ["short"]
                showing repl "show (take 2 numbers, take 2 letters)" >>= (@?= Just "([1,2],\"ab\")")
        , HUnit.testCase "code with a binding whose bytes no longer decode as its type fails where it binds, not when the name is used" do
            withREPL \repl _ -> do
                let corrupt = (Code.binding "flag" (1 :: Int)){Code.typeName = "GHC.Types.Bool", Code.modules = ["GHC.Types"]}
                REPL.execStatement repl (const (REPL.Runner id)) mempty uninterrupted Code.Code{Code.text = "", Code.bindings = [corrupt]} >>= \case
                    Left failure -> HUnit.assertBool (Text.unpack (REPLFailure.render failure)) ("expected bool" `Text.isInfixOf` REPLFailure.render failure)
                    Right result -> HUnit.assertFailure (show result)
        , HUnit.testCase "a generation that fails to load keeps every binding as it was" do
            withLoaded (withBeast "Int") \Loaded{repl, path} -> do
                _ <- exec repl "let y = beast + 1"
                _ <- exec repl "data Pet = Pet String deriving Show"
                _ <- exec repl "p <- pure (Pet \"rex\")"
                _ <- exec repl "b <- pure (Beast 1)"
                writeFile path "this is not haskell"
                REPL.loadGeneration repl (Generation.Generation "/nonexistent/generation") >>= either (const (pure ())) (\_ -> HUnit.assertFailure "loaded")
                showing repl "y" >>= (@?= Just "667")
                showing repl "p" >>= (@?= Just "Pet \"rex\"")
                showing repl "b" >>= (@?= Just "Beast 1")
        , HUnit.testCase "docOf gives a value its documentation above its signature, also while a statement evaluates" do
            withLoaded rc \Loaded{repl} -> do
                let REPL.Introspection{typeOf, docOf} = REPL.introspection repl
                typeOf "beast" >>= succeeded >>= (@?= "Int")
                typeOf "emit" >>= succeeded >>= (@?= "String -> IO ()")
                plainDocOf repl "beast" >>= (@?= "-- RC\n-- | The number of the beast.\nbeast :: Int")
                docOf "map" >>= succeeded >>= \found -> do
                    shown <- plainDocOf repl "map"
                    HUnit.assertBool (show shown) ("map :: (a -> b) -> [a] -> [b]" `Text.isInfixOf` shown && "-- GHC" `Text.isPrefixOf` shown && length found == 1)
        , HUnit.testCase "docOf of a module gives its documentation, then the signatures of its exports in the order of its export list" do
            withLoaded rc \Loaded{repl} -> do
                let declarations listing = [line | line <- Text.lines listing, not (Text.null line), not ("--" `Text.isPrefixOf` line), not (" " `Text.isPrefixOf` line)]
                maybeListing <- plainDocOf repl "Data.Maybe"
                declarations maybeListing
                    @?= [ "module Data.Maybe where"
                        , "data Maybe a"
                        , "maybe :: b -> (a -> b) -> Maybe a -> b"
                        , "isJust :: Maybe a -> Bool"
                        , "isNothing :: Maybe a -> Bool"
                        , "fromJust :: HasCallStack => Maybe a -> a"
                        , "fromMaybe :: a -> Maybe a -> a"
                        , "listToMaybe :: [a] -> Maybe a"
                        , "maybeToList :: Maybe a -> [a]"
                        , "catMaybes :: [Maybe a] -> [a]"
                        , "mapMaybe :: (a -> Maybe b) -> [a] -> [b]"
                        ]
                HUnit.assertBool (Text.unpack maybeListing) ("-- | The Maybe type, and associated operations.\nmodule Data.Maybe where\ndata Maybe a\nmaybe :: " `Text.isPrefixOf` maybeListing)
                mapListing <- plainDocOf repl "Data.Map.Strict"
                HUnit.assertBool (Text.unpack mapListing) ("\ndata Map k a\n" `Text.isInfixOf` mapListing)
                functorListing <- plainDocOf repl "Data.Functor"
                HUnit.assertBool (Text.unpack functorListing) (not ("modules below" `Text.isInfixOf` functorListing))
        , HUnit.testCase "docOf of a module of the RC lists its declarations in the order of the source" do
            withLoaded (rc <> volumeModule) \Loaded{repl} -> do
                listing <- plainDocOf repl "RC"
                HUnit.assertBool (Text.unpack listing) ("module RC where\nbeast :: Int\nsetup :: IO ()\n" `Text.isPrefixOf` listing)
        , HUnit.testCase "docOf of a type, constructor, field or class gives each its own declaration, with its owner, and a type or class every instance" do
            withLoaded (rc <> volumeModule) \Loaded{repl} -> do
                volume <- plainDocOf repl "Volume"
                volume @?= Text.intercalate "\n" ("-- RC" : volumeType)
                plainDocOf repl "Quiet" >>= \found -> HUnit.assertBool (Text.unpack found) ("-- RC, constructor of Volume\n" `Text.isPrefixOf` found && "\nQuiet :: Volume" `Text.isSuffixOf` found)
                plainDocOf repl "decibels" >>= \found -> HUnit.assertBool (Text.unpack found) ("-- RC, field of Volume\n" `Text.isPrefixOf` found && "\ndecibels :: Volume -> Int" `Text.isSuffixOf` found)
                plainDocOf repl "Adjustable" >>= (@?= Text.intercalate "\n" ("-- RC" : adjustableClass <> ["instance Adjustable Volume"]))
                identity <- plainDocOf repl "Data.Functor.Identity.Identity"
                HUnit.assertBool (Text.unpack identity) ("\nnewtype Identity a = Identity { runIdentity :: a }\ninstance " `Text.isInfixOf` identity && "\nIdentity :: a -> Identity a" `Text.isInfixOf` identity)
                HUnit.assertBool (Text.unpack identity) (all (`Text.isInfixOf` identity) ["\ninstance Functor Identity\n", "\ninstance Show a => Show (Identity a)"])
        , HUnit.testCase "a quoted name tells a type from its constructor, and a name of a namespace is only of it" do
            withLoaded (rc <> volumeModule) \Loaded{repl} -> do
                let REPL.Introspection{docOf} = REPL.introspection repl
                docOf (Name (Just Values) "Quiet") >>= succeeded >>= \found -> map (.what) found @?= [Constructor]
                docOf (Name (Just Types) "Volume") >>= succeeded >>= \found -> map (.what) found @?= [Type]
                docOf (Name Nothing "Volume") >>= succeeded >>= \found -> map (.what) found @?= [Type]
        , HUnit.testCase "a visible module that isn't imported serves the queries by its qualified names, and a name of it that isn't in scope is only said not to be" do
            withLoaded rc \Loaded{repl} -> do
                let REPL.Introspection{typeOf, kindOf} = REPL.introspection repl
                    failure result = either (pure . REPLFailure.render) (\_ -> HUnit.assertFailure "succeeded") result
                typeOf "Data.Char.toUpper" >>= succeeded >>= (@?= "Char -> Char")
                kindOf "Data.Functor.Identity.Identity" >>= succeeded >>= (@?= "* -> *")
                plainDocOf repl "Data.Char.toUpper" >>= \shown -> HUnit.assertBool (show shown) ("-- | " `Text.isInfixOf` shown && "toUpper :: Char -> Char" `Text.isInfixOf` shown && "upper-case letter" `Text.isInfixOf` shown)
                let notInScopeOnly message = do
                        HUnit.assertBool (Text.unpack message) ("not in scope" `Text.isInfixOf` message)
                        HUnit.assertBool (Text.unpack message) (not ("hint" `Text.isInfixOf` message || "import" `Text.isInfixOf` message || "Data.Char" `Text.isInfixOf` message))
                typeOf "toUpper" >>= failure >>= notInScopeOnly
                (REPL.introspection repl).docOf "isUpper" >>= failure >>= notInScopeOnly
                (REPL.introspection repl).docOf "Data.Char.Identity" >>= failure >>= (@?= "Data.Char doesn't export Identity (exportsOf \"Data.Char\" lists what it does; hoogle \"Identity\" finds the name)")
                plainDocOf repl "stripSuffix" >>= \shown -> HUnit.assertBool (Text.unpack shown) ("-- Data.Text\n" `Text.isPrefixOf` shown)
                plainDocOf repl "Dub.Internal.Markdown.Markdown" >>= \shown -> HUnit.assertBool (Text.unpack shown) ("newtype Markdown" `Text.isInfixOf` shown)
                (REPL.introspection repl).docOf "No.Such.Identity" >>= failure >>= (@?= "No.Such.Identity is not in scope, and there is no module No.Such")
                statementIn repl uninterrupted "toUpper 'a'" >>= failure >>= notInScopeOnly
                plainDocOf repl "Data" >>= \shown -> HUnit.assertBool (Text.unpack shown) ("modules below Data:\n" `Text.isInfixOf` shown && "\nData.Maybe" `Text.isInfixOf` shown)
        , HUnit.testCase "a statement or declaration qualifies a name with a visible module that isn't imported, and the scope is as it was after" do
            withLoaded rc \Loaded{repl} -> do
                showing repl "Data.Char.toUpper 'a'" >>= (@?= Just "'A'")
                showing repl "Data.Map.toList (Data.Map.fromList [(1 :: Int, 'x')])" >>= (@?= Just "1\n'x'")
                exec repl "m <- pure (Data.Map.fromList [(1 :: Int, 'x')])" >>= (@?= Statement.ExecResult{bound = ["m"], shown = Nothing})
                showing repl "Data.Map.size m" >>= (@?= Just "1")
                exec repl "upper = Data.Char.toUpper" >>= (@?= Statement.ExecResult{bound = ["upper"], shown = Nothing})
                showing repl "upper 'b'" >>= (@?= Just "'B'")
                exec repl "import Data.Char (isDigit)" >>= (@?= Statement.ExecResult{bound = [], shown = Nothing})
                showing repl "isDigit '7'" >>= (@?= Just "True")
                rejected repl "toUpper 'a'"
        , HUnit.testCase "a module's name in a quotation, a string or a comment is text, and in an interpolation it is code" $ withREPL \repl _ -> do
            let collected source = REPL.onSession repl (GHC.parseExpr source >>= \parsed -> (\flags -> Unimported.qualifiers (GHC.initParserOpts flags) parsed) <$> GHC.getInteractiveDynFlags) >>= succeeded
            collected "[sh|echo src/Numeric.hs|]" >>= (@?= Set.empty)
            collected "[sh|cat <<'END'\nimport Numeric qualified\nNumeric.showHex #{Numeric.showHex}\nEND|]" >>= (@?= Set.empty)
            collected "Data.Char.toUpper \"Numeric.hs\" -- Numeric.hs" >>= (@?= Set.singleton "Data.Char")
            collected "[sh|echo Numeric.hs #{Data.Char.toUpper 'a' : \"b\"}|]" >>= (@?= Set.singleton "Data.Char")
        , HUnit.testCase "a file beside a loaded one doesn't stand for the package's module of its name, and what the loaded one imports is in the session" do
            withLoaded ("import Replumb.Introspection" : rc) \loaded@Loaded{repl, directory} -> do
                writeFile (directory </> "Numeric.hs") "module Numeric where\n"
                writeFile (directory </> "Sibling.hs") "module Sibling where\nsibling :: Int\nsibling = 2\n"
                writeFile (directory </> "Neighbour.hs") "module Neighbour where\nimport Sibling\nneighbour :: Int\nneighbour = sibling\n"
                _ <- exec repl (":load " <> Text.pack (directory </> "Neighbour.hs"))
                showing repl "(neighbour, Sibling.sibling)" >>= (@?= Just "2\n2")
                (REPL.introspection repl).exportsOf "Sibling" >>= succeeded >>= (@?= ["sibling"]) . map (.text)
                showing repl "Numeric.showHex (255 :: Int) \"\"" >>= (@?= Just "ff")
                (REPL.introspection repl).exportsOf "Numeric" >>= succeeded >>= \exports -> HUnit.assertBool (show exports) ("showHex" `elem` map (.text) exports)
                reload loaded rc
                showing repl "Numeric.showHex (255 :: Int) \"\"" >>= (@?= Just "ff")
        , HUnit.testCase "an import replaces the earlier ones of its module and alias that import no more, and a reload keeps one of each" do
            withLoaded rc \loaded@Loaded{repl} -> do
                Monad.mapM_ (exec repl) ["import Data.Map qualified as M", "import Data.Map qualified as M", "import Data.Map qualified as N", "import Data.Map (empty)", "import Data.Map as M"]
                importedModules repl >>= (@?= 3) . length . filter (== "Data.Map")
                showing repl "M.size (N.insert 'x' () empty)" >>= (@?= Just "1")
                before <- List.sort <$> importedModules repl
                reload loaded rc
                reload loaded rc
                importedModules repl >>= (@?= before) . List.sort
        , HUnit.testCase "a statement in an IO repl asks its own session with Replumb.Introspection" do
            withLoaded rc \Loaded{repl} -> do
                _ <- exec repl "import Replumb.Introspection"
                showing repl "typeOf \"Data.Char.toUpper\"" >>= (@?= Just "Char -> Char")
                showing repl "kindOf \"Maybe\"" >>= (@?= Just "* -> *")
                showing repl "kindOf ''Maybe" >>= (@?= Just "* -> *")
                showing repl "typeOf 'map" >>= (@?= Just "forall a b. (a -> b) -> [a] -> [b]")
                showing repl "docOf \"Data.Char.toUpper\"" >>= \shown -> HUnit.assertBool (show shown) (maybe False (\text -> "toUpper :: Char -> Char" `Text.isInfixOf` text && "upper-case letter" `Text.isInfixOf` text) shown)
                showing repl "docOf ''[]" >>= \shown -> HUnit.assertBool (show shown) (maybe False ("data List a" `Text.isInfixOf`) shown)
                showing repl "docOf 'map" >>= \shown -> HUnit.assertBool (show shown) (maybe False ("map :: (a -> b) -> [a] -> [b]" `Text.isInfixOf`) shown)
                showing repl "docOf \"Data.Functor.Identity\"" >>= \exports -> HUnit.assertBool (show exports) (maybe False ("newtype Identity a" `Text.isInfixOf`) exports)
                showing repl "exportsOf \"Data.Maybe\"" >>= \names -> HUnit.assertBool (show names) (maybe False ("fromMaybe" `Text.isInfixOf`) names)
                statementIn repl uninterrupted "exportsOf \"map\"" >>= either (\failure -> REPLFailure.render failure @?= "map is a value, not a module") (\_ -> HUnit.assertFailure "ran")
                statementIn repl uninterrupted "typeOf \"noSuchNameAnywhere\"" >>= either (\failure -> HUnit.assertBool (Text.unpack (REPLFailure.render failure)) ("not in scope" `Text.isInfixOf` REPLFailure.render failure)) (\_ -> HUnit.assertFailure "ran")
        , HUnit.testCase "docOf gives a comment as plain text, its markup dropped and its code lines kept" do
            withLoaded (rc <> ["-- | Applies @f@ to each of the 'map's elements, as 'Data.List.map' does:", "--", "-- > mapped = 'x'", "mapped :: Int", "mapped = 1"]) \Loaded{repl} -> do
                plainDocOf repl "mapped" >>= (@?= "-- RC\n-- | Applies f to each of the maps elements, as Data.List.map does:\n--\n-- > mapped = 'x'\nmapped :: Int")
        , HUnit.testCase "documentationOf gives the prose of a name's documentation, or of a module's header" do
            withLoaded rc \Loaded{repl} -> do
                let REPL.Introspection{documentationOf} = REPL.introspection repl
                documentationOf "beast" >>= succeeded >>= (@?= Just "The number of the beast.")
                documentationOf "Data.Char" >>= succeeded >>= \documented -> HUnit.assertBool (show documented) (maybe False (\text -> "The Char type" `Text.isInfixOf` text && not ("Copyright" `Text.isInfixOf` text)) documented)
        , HUnit.testCase "docOf gives what input declares its comments, of a type's and a class's parts too" $ withREPL \repl _ -> do
            _ <- exec repl "import Data.Char (ord)\n\n-- | Greets someone.\ngreet :: String -> String\ngreet who = \"hi \" <> who\n\n-- plain\nplain = 1 :: Int -- plain\n\n-- | Above.\nabove = 2 :: Int\n\nbelow = 4 :: Int\n-- ^ Below.\n\n{-| A block. -}\nblock = 5 :: Int"
            plainDocOf repl "greet" >>= (@?= "-- | Greets someone.\ngreet :: String -> String")
            Monad.forM_ [("plain", ""), ("above", "-- | Above.\n"), ("below", "-- | Below.\n"), ("block", "-- | A block.\n")] \(name, comment) ->
                plainDocOf repl (Name (Just Values) name) >>= (@?= comment <> name <> " :: Int")
            (REPL.introspection repl).documentationOf "above" >>= succeeded >>= (@?= Just "Above.")
            (REPL.introspection repl).documentationOf "plain" >>= succeeded >>= (@?= Nothing)
            _ <- exec repl (Text.unlines (map Text.pack volumeModule))
            plainDocOf repl "Volume" >>= (@?= Text.intercalate "\n" volumeType)
            plainDocOf repl "decibels" >>= (@?= "-- | How many.\ndecibels :: Volume -> Int")
            plainDocOf repl "Adjustable" >>= (@?= Text.intercalate "\n" (adjustableClass <> ["instance Adjustable Volume"]))
            _ <- exec repl "greet = 'g'"
            plainDocOf repl "greet" >>= (@?= "greet :: Char")
        , HUnit.testCase "modulesUnder lists the visible modules below a name, sorted, and exportsOf what a module exports" do
            withLoaded rc \Loaded{repl} -> do
                let REPL.Introspection{modulesUnder, exportsOf} = REPL.introspection repl
                    texts = map (.text)
                texts <$> (modulesUnder "Data.Maybe" >>= succeeded) >>= (@?= [])
                found <- texts <$> (modulesUnder "Data.Functor" >>= succeeded)
                HUnit.assertBool (show found) (all ("Data.Functor." `Text.isPrefixOf`) found && "Data.Functor.Identity" `elem` found && found == List.sort found)
                modulesUnder "Data" >>= succeeded >>= \below -> HUnit.assertBool (show below) ("Data.Char" `elem` texts below && "Database" `notElem` texts below)
                modulesUnder "No.Such" >>= either (const (pure ())) (\found' -> HUnit.assertFailure (show found'))
                modulesUnder "map" >>= either (\failure -> REPLFailure.render failure @?= "map is a value, not a module") (\found' -> HUnit.assertFailure (show found'))
                exported <- texts <$> (exportsOf "Data.Maybe" >>= succeeded)
                take 3 exported @?= ["Maybe", "maybe", "isJust"]
                exportsOf "map" >>= either (\failure -> REPLFailure.render failure @?= "map is a value, not a module") (\found' -> HUnit.assertFailure (show found'))
        , HUnit.testCase "locationOf says the module that defines a name and what owns it, and where a module is" do
            withLoaded rc \Loaded{repl} -> do
                let REPL.Introspection{locationOf} = REPL.introspection repl
                locationOf "Data.Maybe" >>= succeeded >>= (@?= Just (Location (Name (Just Modules) "Data") Nothing))
                locationOf "Data" >>= succeeded >>= (@?= Nothing)
                locationOf "Data.Foldable.foldr" >>= succeeded >>= \found -> fmap (.owner) found @?= Just (Just (Name (Just Types) "Foldable"))
                locationOf "Just" >>= succeeded >>= \found -> fmap (.owner) found @?= Just (Just (Name (Just Types) "Maybe"))
                locationOf "Data.Maybe.fromMaybe" >>= succeeded >>= \found -> fmap (.owner) found @?= Just Nothing
        , HUnit.testCase "binders gives what input would bind, the constructors, fields and methods of its types too, without running it" $ withREPL \repl _ -> do
            let binds input expected = REPL.onSession repl (Statement.binders input) >>= succeeded >>= (@?= List.sort expected) . List.sort
            binds "(a, Just b) <- undefined" ["a", "b"]
            binds "let c = 1; d x = x" ["c", "d"]
            binds "data Pet = Pet {name :: String} | Rex deriving Show\ninstance Eq Pet where _ == _ = True\nfeed :: Pet -> Int\nfeed _ = 3" ["Pet", "Pet", "name", "Rex", "feed"]
            binds "class Fed a where { type Food a; eat :: a -> Food a }" ["Fed", "Food", "eat"]
            binds "import Data.List" []
            binds "print a" []
        , HUnit.testCase "mentionsIt tells the identifier from the word in a string or a comment" $ withREPL \repl _ -> do
            let mentions input expected = REPL.onSession repl (Statement.mentionsIt input) >>= succeeded >>= (@?= expected)
            mentions "let twice = it + it" True
            mentions "let said = \"it is\" -- it is" False
            mentions ":load it" True
        , HUnit.testCase "bindings and imports say what the scope has" do
            withLoaded rc \Loaded{repl} -> do
                let REPL.Introspection{bindings, imports} = REPL.introspection repl
                _ <- exec repl "scoped = 1 :: Int"
                bindings >>= succeeded >>= \found -> HUnit.assertBool (show found) ("scoped" `elem` map (.text) found)
                _ <- exec repl "import Data.Char qualified as C"
                imports >>= succeeded >>= \found -> HUnit.assertBool (show found) ("Data.Char" `elem` map (.text) found)
        , HUnit.testCase "instancesOf gives the instances of a class and for a type" do
            withLoaded rc \Loaded{repl} -> do
                let REPL.Introspection{instancesOf} = REPL.introspection repl
                    texts = map (\(TypeExpression text) -> text)
                ofClass <- texts <$> (instancesOf "Semigroup" >>= succeeded)
                HUnit.assertBool (show ofClass) ("Semigroup Ordering" `elem` ofClass)
                ofType <- texts <$> (instancesOf "Ordering" >>= succeeded)
                HUnit.assertBool (show ofType) ("Semigroup Ordering" `elem` ofType && all ("Ordering" `Text.isInfixOf`) ofType)
        , HUnit.testCase "the queries a statement is given work while it evaluates" do
            withLoadedOn REPL.ioConfiguration{REPL.hostMonad = ''Identity} rc \Loaded{repl} -> do
                asked <- IORef.newIORef Nothing
                let asking queries = REPL.Runner \action -> IORef.writeIORef asked (Just queries) >> pure (runIdentity action)
                _ <- REPL.execStatement repl asking mempty uninterrupted "import Data.Functor.Identity" >>= succeeded
                _ <- REPL.execStatement repl asking mempty uninterrupted "pure () :: Identity ()" >>= succeeded
                IORef.readIORef asked >>= \case
                    Just queries -> do
                        queries.typeOf "beast" >>= succeeded >>= (@?= "Int")
                        (REPL.evaluate queries [] 'id (Code.plain "beast") >>= succeeded) >>= (@?= (666 :: Int))
                    Nothing -> HUnit.assertFailure "the runner wasn't asked to run the statement"
        , HUnit.testCase "kindOf gives the kind of a type, as :kind does" do
            withLoaded rc \Loaded{repl} -> do
                (REPL.introspection repl).kindOf [hsType|Maybe|] >>= succeeded >>= (@?= "* -> *")
                (REPL.introspection repl).kindOf "Either Int" >>= succeeded >>= (@?= "* -> *")
        , HUnit.testCase "bind puts host values in the session at their types, which later statements use, and binding again replaces them" do
            withLoaded rc \Loaded{repl} -> do
                counter <- IORef.newIORef (41 :: Int)
                REPL.bind repl "counter" counter >>= succeeded
                REPL.bind repl "result" (Statement.ExecResult{Statement.bound = ["x"], Statement.shown = Just (Display.Plain "y")}) >>= succeeded
                _ <- exec repl "import Data.IORef\nimport Replumb.REPL.Statement"
                _ <- exec repl "modifyIORef counter (+ 1)"
                IORef.readIORef counter >>= (@?= 42)
                showing repl "result.bound" >>= (@?= Just "x")
                (REPL.introspection repl).typeOf "counter" >>= succeeded >>= (@?= "IORef Int")
                (REPL.introspection repl).typeOf "result" >>= succeeded >>= (@?= "ExecResult")
                Completion.suggestIn repl "coun" >>= succeeded <&> fmap (.label) . (.candidates) >>= \labels -> HUnit.assertBool (show labels) ("counter" `elem` labels)
                REPL.bind repl "counter" ("replaced" :: Text.Text) >>= succeeded
                showing repl "counter" >>= (@?= Just "replaced")
        , HUnit.testCase "a path's candidates are listed by name with the mark of their kind, directories first, and say what each is" do
            withLoaded ["import Replumb.Complete", "go :: Path -> ()", "go _ = ()"] \Loaded{repl, directory} -> do
                Directory.createDirectoryIfMissing True (directory </> "listed" </> "folder")
                mapM_ (\name -> writeFile (directory </> "listed" </> name) "") ["file", "program"]
                Posix.setFileMode (directory </> "listed" </> "program") 0o755
                suggestions <- Completion.suggestIn repl ("go \"" <> directory </> "listed/") >>= succeeded
                fmap (\candidate -> (candidate.label, candidate.kind)) suggestions.candidates
                    @?= [("folder/", Just Entry.Directory), ("file", Just Entry.Regular), ("program*", Just Entry.Executable)]
        , HUnit.testCase "docOf of a big module allocates little once its interfaces are read" $ withREPL \repl _ -> do
            let allocated = REPL.onSession repl (liftIO Mem.getAllocationCounter) >>= succeeded
            _ <- plainDocOf repl (Name Nothing "Prelude")
            before <- allocated
            shown <- plainDocOf repl (Name Nothing "Prelude")
            after <- allocated
            -- 10 MB, and 26 MB where the interfaces are read
            HUnit.assertBool (show (before - after)) ("\nzipWith3 :: " `Text.isInfixOf` shown && before - after < 15_000_000)
        , HUnit.testCase "a quoted name completes as the name does, and a quoted or bare bracket as the empty list" $ withREPL \repl _ -> do
            let replacementsAfter before = Completion.suggestIn repl before >>= succeeded <&> fmap (.replacement) . (.candidates)
            replacementsAfter "docOf 'lengt" >>= (@?= ["length "])
            replacementsAfter "docOf ''Mayb" >>= \replacements -> HUnit.assertBool (show replacements) ("Maybe " `elem` replacements)
            replacementsAfter "docOf ''[" >>= (@?= ["''[]"])
            replacementsAfter "docOf '[" >>= (@?= ["'[]"])
            replacementsAfter "docOf [" >>= (@?= ["[]"])
        , HUnit.testCase "completions kept for a scope are the ones that a fresh work gives, and the scope changing drops them" do
            withLoaded ["import Replumb.Complete", "import Replumb.Haskell", "go :: Path -> ()", "go _ = ()"] \loaded@Loaded{repl} -> do
                let labelsAfter before = Completion.suggestIn repl before >>= succeeded <&> fmap (.label) . (.candidates)
                    paths = labelsAfter "go \"test/REPLSp"
                first <- paths
                HUnit.assertBool (show first) ("REPLSpec.hs" `elem` first)
                paths >>= (@?= first)
                _ <- exec repl "let go :: Name -> (); go _ = ()"
                labelsAfter "go \"Data.Cha" >>= \labels -> HUnit.assertBool (show labels) ("Data.Char" `elem` labels)
                labelsAfter "go \"test/REPLSp" >>= (@?= [])
                labelsAfter "toTitl" >>= (@?= [])
                _ <- exec repl "import Data.Char"
                labelsAfter "toTitl" >>= (@?= ["toTitle"])
                reload loaded ["import Replumb.Complete", "import Replumb.Haskell", "go :: Path -> ()", "go _ = ()"]
                labelsAfter "go \"test/REPLSp" >>= (@?= first)
                reload loaded ["import Replumb.Complete", "import Replumb.Haskell", "go :: Name -> ()", "go _ = ()"]
                labelsAfter "go \"test/REPLSp" >>= (@?= [])
        ]

failing :: REPL.REPL IO -> Text.Text -> IO Text.Text
failing repl statement = statementIn repl uninterrupted statement >>= either (pure . REPLFailure.render) (HUnit.assertFailure . ("ran: " <>) . show)

plainDocOf :: REPL.REPL IO -> Name -> IO Text.Text
plainDocOf repl name = (REPL.introspection repl).docOf name >>= succeeded >>= fmap Display.plain . toDisplay

bindGates :: REPL.REPL IO -> [Text.Text] -> IO [MVar.MVar ()]
bindGates repl names = do
    _ <- exec repl "import Control.Concurrent.MVar"
    Monad.forM names \name -> do
        gate <- MVar.newEmptyMVar
        REPL.bind repl (Name Nothing name) gate >>= succeeded
        pure gate

collecting :: IO (Session.Sink, IO [(REPL.Stream, ByteString.ByteString)])
collecting = do
    heard <- IORef.newIORef []
    pure (Session.Sink{write = \stream bytes -> IORef.modifyIORef' heard (<> [(stream, bytes)]), value = \display -> IORef.modifyIORef' heard (<> [(REPL.Value, Text.Encoding.encodeUtf8 (Session.valueText display))]), colours = False, identity = 0}, IORef.readIORef heard)

volumeType :: [Text.Text]
volumeType =
    [ "-- | How loud."
    , "data Volume"
    , "    = Quiet"
    , "    -- ^ Barely there."
    , "    | Loud"
    , "        { decibels :: Int"
    , "        -- ^ How many."
    , "        , echo :: Bool"
    , "        }"
    , "instance Adjustable Volume"
    , "instance Show Volume"
    ]

adjustableClass :: [Text.Text]
adjustableClass =
    [ "-- | What can be turned up."
    , "class Adjustable a where"
    , "    -- | One step louder."
    , "    louder :: a -> a"
    , "    quieter :: a -> a"
    ]

-- | The tests that take over the process's standard streams ('REPL.withProcessOutput'), which a second taking, or a test reporter that writes meanwhile, would get the output of: they run one after another, after every other test has ended.
processOutputTests :: Tasty.TestTree
processOutputTests =
    Tasty.dependentTestGroup
        "process output"
        Tasty.AllFinish
        [ HUnit.testCase "statements have Text in scope and write Text and String alike, with the IO of Data.Text under the name Text" do
            withLoaded rc \Loaded{repl, directory} -> do
                writeFile (directory </> "note.txt") "from a file\n"
                (sink, heard) <- collecting
                REPL.withProcessOutput repl do
                    Monad.forM_
                        [ "putStrLn \"a literal\""
                        , "putStrLn (show (Prelude.length [1, 2, 3]))"
                        , "putStrLn ((Text.pack \"packed\" :: Text) <> \"!\")"
                        , "Text.putStr \"direct\\n\""
                        , "Text.readFile \"" <> Text.pack (directory </> "note.txt") <> "\" >>= putStr"
                        , "Text.IO.putStrLn (3 :: Int)"
                        , "import Data.Text.IO qualified as Text.IO\nText.IO.putStrLn (Text.pack \"its own\")"
                        ]
                        (REPL.withOutput repl sink . exec repl)
                    heard >>= (@?= "a literal\n3\npacked!\ndirect\nfrom a file\n3\nits own\n") . ByteString.concat . map snd
        , HUnit.testCase "what the process writes to its standard streams goes to the sink of the statement that wrote it, whichever session it is in, and a thread no statement started writes to the stray output" do
            withLoaded rc \Loaded{repl, directory} -> do
                other <- REPL.newSession repl directory Map.empty
                (sinkA, heardA) <- collecting
                (sinkB, heardB) <- collecting
                (stray, heardStray) <- collecting
                REPL.strayOutput repl stray
                REPL.withProcessOutput repl do
                    [startedA, gateA, startedB, gateB] <- bindGates repl ["startedA", "gateA", "startedB", "gateB"]
                    _ <- exec other "import Control.Concurrent.MVar"
                    REPL.bind other "startedB" startedB >>= succeeded
                    REPL.bind other "gateB" gateB >>= succeeded
                    first <- Async.async (REPL.withOutput repl sinkA (statementIn repl uninterrupted "putMVar startedA () >> takeMVar gateA >> putStrLn \"from a\""))
                    MVar.takeMVar startedA
                    second <- Async.async (REPL.withOutput other sinkB (statementIn other uninterrupted "putMVar startedB () >> takeMVar gateB >> putStrLn \"from b\""))
                    MVar.takeMVar startedB
                    MVar.putMVar gateB () >> MVar.putMVar gateA ()
                    _ <- Async.wait first >>= succeeded
                    _ <- Async.wait second >>= succeeded
                    heardA >>= \heard -> HUnit.assertBool (show heard) (all (\(_, bytes) -> "from a\n" `ByteString.isInfixOf` bytes) heard && not (null heard))
                    heardB >>= \heard -> HUnit.assertBool (show heard) (all (\(_, bytes) -> "from b\n" `ByteString.isInfixOf` bytes) heard && not (null heard))
                    Async.async (putStrLn "stray" >> IO.hFlush IO.stdout) >>= Async.wait
                    heardStray >>= \heard -> HUnit.assertBool (show heard) (any (("stray\n" `ByteString.isInfixOf`) . snd) heard)
        ]
