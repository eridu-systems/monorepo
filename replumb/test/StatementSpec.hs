{-# OPTIONS_GHC -fplugin=Replumb.Internal.Rewrite #-}

-- | Tests of statements, one or a block of them.
module StatementSpec (tests) where

import Control.Monad qualified as Monad
import Control.Monad.IO.Class (liftIO)
import Data.Functor.Identity (Identity, runIdentity)
import Data.IORef qualified as IORef
import Data.Text qualified as Text
import GHC qualified
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import GHC.Utils.TmpFs qualified as GHC (TempFileLifetime (..), newTempName)
import Replumb.Display qualified as Display
import Replumb.Generation qualified as Generation
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.REPL.Statement qualified as Statement
import Support
import System.Directory qualified as Directory
import System.FilePath qualified as FilePath
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "statements"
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
        ]

edited :: String -> String -> [String]
edited old new = map (\line -> if line == old then new else line) rc
