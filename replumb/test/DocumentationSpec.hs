{-# OPTIONS_GHC -fplugin=Replumb.Internal.Rewrite #-}

-- | Tests of the questions that a REPL answers about names.
module DocumentationSpec (tests) where

import Control.Monad qualified as Monad
import Control.Monad.IO.Class (liftIO)
import Data.Functor ((<&>))
import Data.Functor.Identity (Identity, runIdentity)
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Set qualified as Set
import Data.Text qualified as Text
import GHC qualified
import GHC.Driver.Config.Parser qualified as GHC (initParserOpts)
import Replumb.Code qualified as Code
import Replumb.Completion qualified as Completion
import Replumb.Display qualified as Display
import Replumb.Documentation (Documentation (..), Location (..), What (..))
import Replumb.Entry qualified as Entry
import Replumb.Haskell (Name (..), Namespace (..), TypeExpression (..))
import Replumb.Internal.REPL.Unimported qualified as Unimported
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.REPL.Statement qualified as Statement
import Support
import System.Directory qualified as Directory
import System.FilePath ((</>))
import System.Mem qualified as Mem
import System.Posix.Files qualified as Posix
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "queries"
        [ HUnit.testCase "docOf gives a value its documentation above its signature, also while a statement evaluates" do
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
                    paths = labelsAfter "go \"test/fixt"
                first <- paths
                HUnit.assertBool (show first) (any ("fixtures" `List.isPrefixOf`) first)
                paths >>= (@?= first)
                _ <- exec repl "let go :: Name -> (); go _ = ()"
                labelsAfter "go \"Data.Cha" >>= \labels -> HUnit.assertBool (show labels) ("Data.Char" `elem` labels)
                labelsAfter "go \"test/fixt" >>= (@?= [])
                labelsAfter "toTitl" >>= (@?= [])
                _ <- exec repl "import Data.Char"
                labelsAfter "toTitl" >>= (@?= ["toTitle"])
                reload loaded ["import Replumb.Complete", "import Replumb.Haskell", "go :: Path -> ()", "go _ = ()"]
                labelsAfter "go \"test/fixt" >>= (@?= first)
                reload loaded ["import Replumb.Complete", "import Replumb.Haskell", "go :: Name -> ()", "go _ = ()"]
                labelsAfter "go \"test/fixt" >>= (@?= [])
        ]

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
