-- | Tests of statements that run at once, and of sessions of one REPL.
module SessionSpec (tests) where

import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar qualified as MVar
import Control.Concurrent.STM qualified as STM
import Control.Monad qualified as Monad
import Data.Functor ((<&>))
import Data.IORef qualified as IORef
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Replumb.Complete qualified as Complete
import Replumb.Completion qualified as Completion
import Replumb.Display qualified as Display
import Replumb.Files qualified as Files
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.REPL.Statement qualified as Statement
import Support
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.FilePath ((</>))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "statements at once"
        [ HUnit.testCase "an interrupted statement stops, and the repl runs the next with what was bound before" do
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
        , HUnit.testCase "a value that takes long is whole where no sink takes its first parts, and for runInput" do
            withLoaded (["import Replumb.Display", "import Replumb.Introspection"] <> rc) \Loaded{repl} -> do
                _ <- exec repl slowly
                showing repl "(slowly 'a', 'b', 'c')" >>= (@?= Just "'a'\n'b'\n'c'")
                (sink, heard) <- collecting
                REPL.withOutput repl sink (showing repl "(slowly 'a', 'b', 'c')") >>= (@?= Just "'b'\n'c'")
                heard >>= (@?= [(REPL.Value, "'a'\n")])
                REPL.withOutput repl sink (showing repl "plain <$> runInput \"(slowly 'a', 'b', 'c')\"") >>= (@?= Just "'a'\n'b'\n'c'")
        , HUnit.testCase "a picture is never among the parts that come early" do
            withLoaded ("import Replumb.Display" : rc) \Loaded{repl} -> do
                _ <- exec repl slowly
                (sink, heard) <- collecting
                let picture = Display.Picture{mediaType = "image/png", base64 = ""}
                (.shown) <$> REPL.withOutput repl sink (exec repl "(slowly 'a', Picture \"image/png\" \"\", slowly 'b', 'c')") >>= (@?= Just (Display.Stack [picture, Display.Plain "'b'", Display.Plain "'c'"]))
                heard >>= (@?= [(REPL.Value, "'a'\n")])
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
        ]

-- Input that defines a function which takes longer to give its argument than a value is waited for.
slowly :: Text.Text
slowly = "import Control.Concurrent\nimport System.IO.Unsafe\nslowly value = unsafePerformIO (value <$ threadDelay 400000)"
