-- | Tests of what statements bind.
module BindingSpec (tests) where

import Data.Functor ((<&>))
import Data.IORef qualified as IORef
import Data.Text qualified as Text
import Replumb.Code qualified as Code
import Replumb.Completion qualified as Completion
import Replumb.Generation qualified as Generation
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.REPL.Statement qualified as Statement
import Support
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "bindings"
        [ HUnit.testCase "a reload discards the session's bindings" do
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
            labelsAfter "Replumb.G" >>= (@?= ["Replumb.Glob", "Replumb.Generation", "Replumb.Generation.Build", "Replumb.Git", "Replumb.grep"])
            labelsAfter "Replumb.Git.pul" >>= (@?= ["Replumb.Git.pull", "Replumb.Git.pullRev"])
            labelsAfter "Replumb.Git.pR" >>= (@?= ["Replumb.Git.pullRev"])
            labelsAfter "Replumb.G.pul" >>= (@?= ["Replumb.Git.pull", "Replumb.Git.pullRev"])
            labelsAfter "R.G.pul" >>= (@?= ["Replumb.Git.pull", "Replumb.Git.pullRev"])
            labelsAfter "D.C.isAlphaN" >>= (@?= ["Data.Char.isAlphaNum"])
            _ <- exec repl "data DataThing = DataThing"
            labelsAfter "Data" >>= \labels -> HUnit.assertBool (show labels) ("Data" `elem` labels && "DataThing" `elem` labels)
            replacementsAfter "Dat" >>= \replacements -> HUnit.assertBool (show replacements) ("Data." `elem` replacements)
        , HUnit.testCase "names complete in any case, those with the typed one first, and replace what is typed" $ withREPL \repl _ -> do
            _ <- exec repl "import Replumb.Introspection\nimport Data.Char qualified\ndata GoatPen = GoatPen\ngoatpenKey = 1 :: Int\ngOATS = 2 :: Int"
            let suggestionsAfter before = Completion.suggestIn repl before >>= succeeded
                labelsAfter before = fmap (.label) . (.candidates) <$> suggestionsAfter before
            labelsAfter "goatp" >>= (@?= ["goatpenKey", "GoatPen"])
            labelsAfter "GoatP" >>= (@?= ["GoatPen", "goatpenKey"])
            mapped <- suggestionsAfter "x mapm"
            (mapped.replacing, take 2 (map (.replacement) mapped.candidates)) @?= (4, ["mapM ", "mapM_ "])
            labelsAfter "data.char.isalphan" >>= (@?= ["Data.Char.isAlphaNum"])
            labelsAfter "import data.char" >>= (@?= ["Data.Char", "Data.Char.Patterns"])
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
        ]

withBeast :: String -> [String]
withBeast fields = rc <> ["data Beast = Beast " <> fields <> " deriving Show"]
