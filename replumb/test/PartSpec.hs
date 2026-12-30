-- | Tests of scopes beside one another, and of what they are made of.
module PartSpec (tests) where

import Control.Concurrent.Async qualified as Async
import Control.Monad qualified as Monad
import Data.IORef qualified as IORef
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text qualified as Text
import GHC qualified
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import Replumb.Code qualified as Code
import Replumb.Haskell (Name (..), Namespace (..))
import Replumb.REPL qualified as REPL
import Replumb.REPL.Part (Part, Settings (..))
import Replumb.REPL.Part qualified as Part
import Replumb.REPL.Statement qualified as Statement
import Support
import System.Directory qualified as Directory
import System.FilePath ((</>))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests of scopes and their parts.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "scopes"
        [ HUnit.testCase "two scopes of one REPL don't see each other's names, whatever they are called" $ withREPL \repl directory -> do
            other <- REPL.newScope repl directory Map.empty
            _ <- exec repl "data T = A | B deriving Show"
            _ <- exec other "data T = B Int deriving Show"
            _ <- exec repl "x = A"
            _ <- exec other "x = B 3"
            showing repl "(x, B)" >>= (@?= Just "(A,B)")
            showing other "x" >>= (@?= Just "B 3")
            rejected other "A"
            exec repl "import Data.Char (ord)" >>= Monad.void . pure
            rejected other "ord 'a'"
        , HUnit.testCase "scopes whose statements run at once keep their bindings apart" $ withREPL \repl directory -> do
            scopes <- traverse (\number -> (number,) <$> REPL.newScope repl directory Map.empty) [1 .. 6 :: Int]
            shown <- Async.forConcurrently scopes \(number, scope) -> do
                let text = Text.pack (show number)
                Monad.forM_ [1 .. 5 :: Int] \_ -> exec scope ("x <- pure (" <> text <> " :: Int)") >> exec scope ("f y = x * 10 + y + " <> text)
                showing scope "f 0"
            shown @?= [Just (Text.pack (show (number * 11))) | (number, _) <- scopes]
        , HUnit.testCase "scopes that load files whose modules have one name each have their own" $ withREPL \repl directory -> do
            other <- REPL.newScope repl directory Map.empty
            Monad.forM_ [(repl, "a", "one = 1 :: Int"), (other, "b", "one = \"one\" :: String")] \(scope, below, definition) -> do
                Directory.createDirectory (directory </> below)
                writeFile (directory </> below </> "Foo.hs") ("module Foo where\n" <> definition <> "\n")
                REPL.load scope (directory </> below </> "Foo.hs") >>= succeeded
            _ <- exec repl "two = one + 1"
            showing repl "(one, two)" >>= (@?= Just "1\n2")
            showing other "one" >>= (@?= Just "one")
        , HUnit.testCase "a scope can be put together again from what made it, with what each name meant" $ withREPL \repl _ -> do
            [f, g, f', t, instance_] <- traverse (partOf repl) ["f x = x + 1 :: Int", "g y = f (f y)", "f x = x * 10 :: Int", "data T = T {size :: Int} | U", "instance Show T where show _ = \"a T\""]
            blank <- REPL.blankScope repl
            rejected blank "f 1"
            include blank f
            showing blank "f 1" >>= (@?= Just "2")
            include blank g
            include blank f'
            showing blank "(f 1, g 1)" >>= (@?= Just "10\n3")
            _ <- REPL.onSession blank (Part.include (Set.fromList [Name (Just Types) "T", Name (Just Values) "size"]) t) >>= succeeded
            showing blank "\\x -> (x :: T).size" >>= (@?= Just "T -> Int: can't be shown")
            rejected blank "U"
            include blank t
            include blank instance_
            showing blank "T 3" >>= (@?= Just "a T")
            showing repl "(f 1, g 1)" >>= (@?= Just "10\n3")
        , HUnit.testCase "a part brings its documentation into another scope, until it is forgotten" $ withREPL \repl _ -> do
            f <- partOf repl "-- | One more.\nf x = x + 1 :: Int"
            blank <- REPL.blankScope repl
            include blank f
            let documented = (REPL.introspection blank).documentationOf "f" >>= succeeded
            documented >>= (@?= Just "One more.")
            REPL.onSession repl (Part.forget f.origins) >>= succeeded
            documented >>= (@?= Nothing)
        , HUnit.testCase "a part says what it used, what it is an instance of and what types its values have" $ withREPL \repl _ -> do
            t <- partOf repl "data T = T deriving Eq"
            c <- partOf repl "class C a where c :: a -> Int"
            i <- partOf repl "instance C T where c _ = 1"
            Part.instanceHeads i @?= [t.origins <> c.origins]
            Part.instanceHeads t @?= [t.origins]
            x <- partOf repl "x <- pure [T]"
            Part.typesIn x @?= Map.fromSet (const (Set.singleton (Name (Just Types) "T"))) t.origins
            scope <- REPL.onSession repl (Part.shown . GHC.hsc_IC <$> GHC.getSession) >>= succeeded
            Set.map (.text) (Maybe.fromMaybe Set.empty (Map.lookup (Set.findMin c.origins) scope)) @?= Set.fromList ["C", "c"]
        , HUnit.testCase "the shape of a value's type is another once a field has moved, and only then" $ withREPL \repl _ -> do
            let shapeOf fields = do
                    _ <- partOf repl ("data P = P {" <> fields <> "}")
                    x <- partOf repl "x <- pure (Just [P 1 2])"
                    pure (Map.lookup "x" (Part.shapes x))
            first <- shapeOf "a :: Int, b :: Int"
            swapped <- shapeOf "b :: Int, a :: Int"
            again <- shapeOf "a :: Int, b :: Int"
            HUnit.assertBool (show first) (Maybe.isJust first && first /= swapped)
            again @?= first
        , HUnit.testCase "settings are put into another scope" $ withREPL \repl _ -> do
            _ <- exec repl "import Replumb.Introspection\nimport Data.Map.Strict qualified as Map\nimport Data.Char (ord)\n:set -XNoLambdaCase -XMagicHash"
            settings <- REPL.onSession repl Part.settings >>= succeeded
            settings.extensions @?= ["-XMagicHash", "-XNoLambdaCase"]
            blank <- REPL.blankScope repl
            refused <- REPL.onSession blank (Part.set settings{imports = "import No.Such.Module" : settings.imports}) >>= succeeded
            map fst refused @?= ["import No.Such.Module"]
            showing blank "Map.toList (Map.singleton (ord 'a') 'b')" >>= (@?= Just "97\n'b'")
            REPL.onSession blank Part.settings >>= succeeded >>= (@?= settings)
        ]

partOf :: REPL.REPL IO -> Text.Text -> IO Part
partOf repl source = do
    parts <- IORef.newIORef mempty
    _ <- REPL.execStatement repl (const (REPL.Runner id)) (\ran -> IORef.modifyIORef' parts (<> ran.part)) uninterrupted (Code.plain source) >>= succeeded
    IORef.readIORef parts

include :: REPL.REPL IO -> Part -> IO ()
include repl part = REPL.onSession repl (Part.include (Set.unions (Map.elems (Part.names part))) part) >>= succeeded
