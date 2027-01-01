-- | Tests of "Replumb.Code": interpolated values reach the REPL that receives the code.
module CodeSpec (tests) where

import Codec.Serialise qualified as Serialise
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Functor ((<&>))
import Data.Text (Text)
import Data.Text qualified as Text
import Replumb.Code (Code (..))
import Replumb.Code qualified as Code
import Replumb.Completion qualified as Completion
import Replumb.Haskell (Expression (..))
import Replumb.REPL qualified as REPL
import Support
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

prelude :: REPL.REPL IO -> IO ()
prelude repl = mapM_ (exec repl) ["import Data.Text qualified as Text", "import Replumb.Code qualified as Code", "n = 41 :: Int", "name = Text.replicate 100000 \"ab\"", "numbers = [1, 2, 3] :: [Int]", "getInt = pure 41 :: IO Int"]

decodedBinding :: (Serialise.Serialise value) => Code.Binding -> value
decodedBinding binding = Serialise.deserialise (ByteString.Lazy.fromStrict binding.bytes)

-- | The tests of the code.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "[hs|…|]"
        [ HUnit.testCase "is the snippet with a variable for each interpolation, and each value with its type, as CBOR" $ withREPL \repl _ -> do
            prelude repl
            _ <- exec repl "code = [hs|f #{n} (#{name}) #{numbers} $ #{n}|]"
            Code{text, bindings} <- codeOf repl "code"
            text @?= "f replumbValue0 (replumbValue1) replumbValue2 $ replumbValue3"
            bindings
                @?= [ Code.binding "replumbValue0" (41 :: Int)
                    , Code.binding "replumbValue1" (mconcat (replicate 100000 "ab") :: Text)
                    , Code.binding "replumbValue2" [1, 2, 3 :: Int]
                    , Code.binding "replumbValue3" (41 :: Int)
                    ]
            (decodedBinding (bindings !! 1) :: Text) @?= mconcat (replicate 100000 "ab")
        , HUnit.testCase "a string is code with no bindings" $ withREPL \repl _ -> do
            _ <- prelude repl
            _ <- exec repl "code = \"1 + 1\" :: Code.Code"
            codeOf repl "code" >>= (@?= Code.plain "1 + 1")
        , HUnit.testCase "its values, of types Int, Text, a record and a list, run in the REPL that gets them, bound before the snippet" $ withREPL \repl _ -> do
            prelude repl
            _ <- exec repl "record = Code.plain \"hi\""
            let run snippet = do
                    _ <- exec repl ("code = " <> snippet)
                    plainShown <$> (codeOf repl "code" >>= runCode repl)
            run "[hs|#{n} + 1|]" >>= (@?= Just "42")
            run "[hs|Text.length #{name}|]" >>= (@?= Just "200000")
            run "[hs|show #{record}|]" >>= (@?= Just (Text.pack (show (Code.plain "hi"))))
            run "[hs|sum #{numbers}|]" >>= (@?= Just "6")
            run "[hs|\n    m <- pure #{n}\n    pure (m * 2)\n |]" >>= (@?= Just "82")
        , HUnit.testCase "its variables and the modules of its types are the snippet's alone, unless the snippet binds names" $ withREPL \repl _ -> do
            prelude repl
            let run snippet = exec repl ("code = " <> snippet) >> codeOf repl "code" >>= runCode repl
            _ <- run "[hs|#{n} + 1|]"
            _ <- run "[hs|\n    m <- pure #{n}\n    pure m\n |]"
            rejected repl "replumbValue0"
            importedModules repl >>= HUnit.assertBool "the snippet's modules are not imported" . notElem "GHC.Types"
            _ <- run "[hs|x <- pure #{n}|]"
            showing repl "x" >>= (@?= Just "41")
            importedModules repl >>= HUnit.assertBool "the snippet's modules are not imported" . notElem "GHC.Types"
        , HUnit.testCase "names complete inside the quotation, and inside an interpolation, as in a statement" $ withREPL \repl _ -> do
            prelude repl
            let labelsAfter before = Completion.suggestIn repl before >>= succeeded <&> fmap (.label) . (.candidates)
            labelsAfter "f [hs|putStrL" >>= (@?= ["putStrLn"])
            labelsAfter "f [hs|Text.repl" >>= (@?= ["Text.replace", "Text.replicate"])
            labelsAfter "f [hs|g #{numb" >>= (@?= ["numbers"])
            labelsAfter "f [hs|g #{n} (numb" >>= (@?= ["numbers"])
            labelsAfter "f [hs|\n    m <- pure #{n}\n    putStrL" >>= (@?= ["putStrLn"])
            labelsAfter "f [hs|a|] numb" >>= (@?= ["numbers"])
            labelsAfter "f [hsType|Mayb" >>= (@?= ["Maybe", "maybe"])
        , HUnit.testCase "typeOf takes it, and sees its values at their types" $ withREPL \repl _ -> do
            prelude repl
            _ <- exec repl "code = [hs|[#{n}]|]"
            code <- codeOf repl "code"
            (REPL.introspection repl).typeOf (Expression code) >>= succeeded >>= (@?= "[Int]")
            (REPL.introspection repl).typeOf "n" >>= succeeded >>= (@?= "Int")
        , HUnit.testCase "a syntax error is the quotation's, where it is written, before anything runs" $ withREPL \repl _ -> do
            prelude repl
            rejected repl "[hs|let in )|]"
            rejected repl "[hs|f (#{n}|]"
            rejected repl "[hs|f #{n +}|]"
        , HUnit.testCase "a function can't be interpolated" $ withREPL \repl _ -> do
            rejected repl "[hs|#{(+ (1 :: Int))}|]"
        , HUnit.testCase "an interpolation of a value that an action gave sends the value" $ withREPL \repl _ -> do
            prelude repl
            _ <- exec repl "x <- getInt\ncode <- pure [hs|#{x} + (1 :: Int)|]"
            Code{bindings} <- codeOf repl "code"
            [onlyBinding] <- pure bindings
            (decodedBinding onlyBinding :: Int) @?= 41
            plainShown <$> (codeOf repl "code" >>= runCode repl) >>= (@?= Just "42")
        ]
