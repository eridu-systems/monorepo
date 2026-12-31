{-# OPTIONS_GHC -fplugin=Replumb.Internal.Rewrite #-}

-- | Tests of definitions, and of files that are loaded.
module ModuleSpec (tests) where

import Data.Text qualified as Text
import Replumb.Display qualified as Display
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.REPL.Statement qualified as Statement
import Support
import System.Directory qualified as Directory
import System.FilePath ((</>))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "definitions and modules"
        [ HUnit.testCase "a module is optimised with what the libraries say of their functions, though the prompt read their interfaces first" do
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
        ]
