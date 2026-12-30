-- | Tests of GHCi's commands and what does the same as functions.
module PromptSpec (tests) where

import Data.IORef qualified as IORef
import Data.Text qualified as Text
import Replumb.Code qualified as Code
import Replumb.REPL qualified as REPL
import Replumb.REPL.Statement qualified as Statement
import Support
import System.FilePath ((</>))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "GHCi's commands"
        [ HUnit.testCase "GHCi's :t, :k, :i, :browse and :doc are the queries typeOf, kindOf and docOf, as the host brings them into scope" do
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
        ]
