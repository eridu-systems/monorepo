{-# OPTIONS_GHC -fplugin=Replumb.Internal.Rewrite #-}

-- | Tests of building and loading generations, and of which modules Safe Haskell may import.
module GenerationSpec (tests) where

import Data.ByteString.Lazy qualified as LazyByteString
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import GHC.Paths qualified
import Replumb.Generation (Generation (..))
import Replumb.Generation qualified as Generation
import Replumb.Generation.Build qualified as Build
import Replumb.Haskell (Name (..), Namespace (..), TypeExpression)
import Replumb.Internal.Search.Index qualified as Index
import Replumb.Match (Match (..))
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Support
import System.Directory qualified as Directory
import System.FilePath ((</>))
import System.FilePath qualified as FilePath
import System.IO.Temp qualified as Temp
import System.Process (callProcess, readProcess)
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

searched :: REPL.REPL IO -> Text -> IO [Match Name TypeExpression]
searched repl query = (REPL.introspection repl).hoogle query >>= succeeded

source :: Text -> Text
source answer =
    [text|
        module RC where
        import Data.Text qualified as Text
        answer :: Int
        answer = #{answer}
        configuration :: Text.Text
        configuration = Text.pack (show answer)
        |]

built :: FilePath -> Text -> IO Generation
built store text = buildIn store text Map.empty [] "RC.configuration"

buildIn :: FilePath -> Text -> Map.Map Text Text -> [Text] -> Text -> IO Generation
buildIn store text modules imports expression = buildingIn REPL.ioConfiguration store text modules imports expression >>= succeeded

buildingIn :: REPL.Configuration host -> FilePath -> Text -> Map.Map Text Text -> [Text] -> Text -> IO (Either REPLFailure.REPLFailure Generation)
buildingIn configuration store text modules imports expression = do
    directory <- Temp.createTempDirectory store "generation"
    Build.build configuration directory text modules imports expression

-- | The tests of the generation.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "generations"
        [ HUnit.testCase "a built generation has the configuration's values as text and a session that has the module in scope" do
            Temp.withSystemTempDirectory "replumb" \store -> do
                generation <- built store (source "42")
                Text.IO.readFile (Generation.configurationFile generation) >>= (@?= "42")
                repl <- REPL.newREPL REPL.ioConfiguration
                REPL.loadGeneration repl generation >>= succeeded
                showing repl "answer + 1" >>= (@?= Just "43")
        , HUnit.testCase "the imports of the RC module are in scope of the session, as the module's own are" do
            Temp.withSystemTempDirectory "replumb" \store -> do
                generation <- built store (Text.replace "import Data.Text qualified as Text" "import Data.Text qualified as Text\nimport Data.Char qualified as Char" (source "42"))
                repl <- REPL.newREPL REPL.ioConfiguration
                REPL.loadGeneration repl generation >>= succeeded
                showing repl "Char.toUpper 'a'" >>= (@?= Just "'A'")
        , HUnit.testCase "the configuration's expression has the modules it asks to import in scope" do
            Temp.withSystemTempDirectory "replumb" \store -> do
                generation <- buildIn store (source "42") Map.empty ["Data.Char", "Data.Text"] "Data.Text.singleton (Data.Char.chr (RC.answer + 23))"
                Text.IO.readFile (Generation.configurationFile generation) >>= (@?= "A")
        , HUnit.testCase "a generation that doesn't compile fails with the compiler's output" do
            Temp.withSystemTempDirectory "replumb" \store -> do
                buildingIn REPL.ioConfiguration store (source "True") Map.empty [] "RC.configuration" >>= \case
                    Left (REPLFailure.BuildFailed output) -> HUnit.assertBool "GHC's complaint" ("answer" `Text.isInfixOf` output)
                    other -> HUnit.assertFailure ("not a build failure: " <> either show (show . (.directory)) other)
        , HUnit.testCase "a module checked alone is accepted or refused as the compiler says, and the check makes no code" do
            Build.check REPL.ioConfiguration "Safely" "{-# LANGUAGE Safe #-}\nmodule Safely where\nimport Data.Char (toUpper)\nshout :: String -> String\nshout = map toUpper\n" >>= either (HUnit.assertFailure . show) pure
            Build.check REPL.ioConfiguration "Unsafely" "{-# LANGUAGE Safe #-}\nmodule Unsafely where\nimport System.IO.Unsafe (unsafePerformIO)\nx :: Int\nx = unsafePerformIO (pure 1)\n" >>= \case
                Left (REPLFailure.BuildFailed output) -> HUnit.assertBool (Text.unpack output) ("System.IO.Unsafe" `Text.isInfixOf` output)
                other -> HUnit.assertFailure ("not a refusal: " <> show other)
        , HUnit.testCase "a Safe module can import replumb's public modules, but not those that coerce a value to the type its caller names" do
            let safelyImporting names = "{-# LANGUAGE Safe #-}\nmodule Safely where\n" <> Text.unlines ["import " <> name <> " ()" | name <- names]
            Build.check REPL.ioConfiguration "Safely" (safelyImporting trustworthyModules) >>= either (HUnit.assertFailure . show) pure
            mapM_
                ( \name ->
                    Build.check REPL.ioConfiguration "Unsafely" (safelyImporting [name]) >>= \case
                        Left (REPLFailure.BuildFailed output) -> HUnit.assertBool (Text.unpack output) (name `Text.isInfixOf` output)
                        other -> HUnit.assertFailure ("not a refusal of " <> Text.unpack name <> ": " <> show other)
                )
                coercingModules
        , HUnit.testCase "every public module of the package is listed as Safe or coercing" do
            exposed <- Text.words . Text.pack <$> readProcess GHC.Paths.ghc_pkg ["field", "replumb", "exposed-modules", "--simple-output"] ""
            List.sort (filter (not . Text.isPrefixOf "Replumb.Internal.") exposed) @?= List.sort (trustworthyModules <> coercingModules)
        , HUnit.testCase "a compile failure is told without the quoted source line and caret" do
            Temp.withSystemTempDirectory "replumb" \store -> do
                buildingIn REPL.ioConfiguration store (source "True") Map.empty [] "RC.configuration" >>= \case
                    Left (REPLFailure.BuildFailed output) -> HUnit.assertBool (Text.unpack output) (not (any (Text.isPrefixOf "  |") (Text.lines output) || "errors.haskell.org" `Text.isInfixOf` output))
                    other -> HUnit.assertFailure ("not a build failure: " <> either show (show . (.directory)) other)
        , HUnit.testCase "a package database with another package that exposes a module of the same name doesn't make the module ambiguous, for a configuration that hides all packages but its own" do
            Temp.withSystemTempDirectory "replumb" \directory -> Temp.withSystemTempDirectory "replumb" \store -> do
                let database = directory </> "package-db"
                    shadow = directory </> "Data" </> "Char.hs"
                Directory.createDirectoryIfMissing True (FilePath.takeDirectory shadow)
                Directory.createDirectoryIfMissing True database
                writeFile shadow "module Data.Char where\n"
                callProcess GHC.Paths.ghc ["-B" <> GHC.Paths.libdir, "-c", "-this-unit-id", "shadow", "-hidir", directory </> "interfaces", "-odir", directory </> "objects", shadow]
                writeFile (database </> "shadow.conf") (unlines ["name: shadow", "version: 0", "id: shadow", "key: shadow", "exposed: True", "exposed-modules: Data.Char", "import-dirs: " <> directory </> "interfaces"])
                callProcess GHC.Paths.ghc_pkg ["--package-db", database, "recache"]
                let hiding = REPL.ioConfiguration{REPL.flags = ["-package-db", Text.pack database, "-hide-all-packages"] <> concat [["-package", package] | package <- ["base", "text", "replumb"]]}
                generation <- buildingIn hiding store (Text.replace "import Data.Text qualified as Text" "import Data.Text qualified as Text\nimport Data.Char qualified as Char" (source "42")) Map.empty [] "RC.configuration" >>= succeeded
                Text.IO.readFile (Generation.configurationFile generation) >>= (@?= "42")
        , HUnit.testCase "other modules are compiled into the generation, import each other and the RC module imports them, and a session has them" do
            Temp.withSystemTempDirectory "replumb" \store -> do
                let modules =
                        Map.fromList
                            [ ("Stub.Base", "module Stub.Base where\nbase :: Int\nbase = 40\n")
                            , ("Stub", "module Stub where\nimport Stub.Base qualified as Base\nbumped :: Int\nbumped = Base.base + 2\n")
                            ]
                    importing = Text.replace "import Data.Text qualified as Text" "import Data.Text qualified as Text\nimport Stub qualified" (source "Stub.bumped")
                generation <- buildIn store importing modules [] "RC.configuration"
                Text.IO.readFile (Generation.configurationFile generation) >>= (@?= "42")
                repl <- REPL.newREPL REPL.ioConfiguration
                REPL.loadGeneration repl generation >>= succeeded
                showing repl "Stub.bumped" >>= (@?= Just "42")
                showing repl "answer" >>= (@?= Just "42")
        , HUnit.testCase "a generation's search index is made apart from its build, and a session that loads it finds what the interfaces say" do
            Temp.withSystemTempDirectory "replumb" \store -> do
                generation <- built store (source "42")
                Directory.doesFileExist (Generation.searchIndexFile generation) >>= (@?= False)
                Build.indexSearch REPL.ioConfiguration generation >>= succeeded
                Directory.doesFileExist (Generation.searchIndexFile generation) >>= (@?= True)
                indexed <- REPL.newREPL REPL.ioConfiguration
                REPL.loadGeneration indexed generation >>= succeeded
                let queries = ["map", "a -> [a] -> Bool", "Maybe"]
                found <- traverse (searched indexed) queries
                HUnit.assertBool "found" (not (any null found))
                Directory.removeFile (Generation.searchIndexFile generation)
                fromInterfaces <- REPL.newREPL REPL.ioConfiguration
                REPL.loadGeneration fromInterfaces generation >>= succeeded
                traverse (searched fromInterfaces) queries >>= (@?= found)
        , HUnit.testCase "a loaded generation is searched from its index file, whatever the interfaces say" do
            Temp.withSystemTempDirectory "replumb" \store -> do
                generation <- built store (source "42")
                LazyByteString.writeFile (Generation.searchIndexFile generation) (Index.encode (Index.build Map.empty Map.empty [Index.Entity{Index.name = "onlyInTheFile", Index.moduleName = "Stub", Index.description = Index.Declaration "data OnlyInTheFile"}]))
                repl <- REPL.newREPL REPL.ioConfiguration
                REPL.loadGeneration repl generation >>= succeeded
                map (.location) <$> searched repl "onlyInTheFile" >>= (@?= [Name (Just Types) "Stub.onlyInTheFile"])
                searched repl "map" >>= (@?= [])
        , HUnit.testCase "a module that doesn't compile fails the build with the compiler's output" do
            Temp.withSystemTempDirectory "replumb" \store -> do
                buildingIn REPL.ioConfiguration store (source "42") (Map.fromList [("Stub", "module Stub where\nbroken = notInScope\n")]) [] "RC.configuration" >>= \case
                    Left (REPLFailure.BuildFailed output) -> HUnit.assertBool (Text.unpack output) ("notInScope" `Text.isInfixOf` output)
                    other -> HUnit.assertFailure ("not a build failure: " <> either show (show . (.directory)) other)
        ]

-- A new public module is Trustworthy, and listed here, unless an export of it can be misused to coerce a value.
coercingModules :: [Text]
coercingModules = ["Replumb.REPL", "Replumb.REPL.Statement"]

trustworthyModules :: [Text]
trustworthyModules =
    [ "Replumb"
    , "Replumb.Async"
    , "Replumb.BuildTime"
    , "Replumb.Code"
    , "Replumb.Command"
    , "Replumb.Complete"
    , "Replumb.Completion"
    , "Replumb.Diff"
    , "Replumb.Display"
    , "Replumb.Documentation"
    , "Replumb.Exception"
    , "Replumb.Files"
    , "Replumb.Generation"
    , "Replumb.Generation.Build"
    , "Replumb.Git"
    , "Replumb.Haskell"
    , "Replumb.Introspection"
    , "Replumb.Message"
    , "Replumb.Nix"
    , "Replumb.REPL.Failure"
    , "Replumb.REPL.Part"
    , "Replumb.Scope"
    , "Replumb.Match"
    , "Replumb.Entry"
    , "Replumb.Prelude"
    , "Replumb.Text"
    , "Replumb.Text.IO"
    ]
