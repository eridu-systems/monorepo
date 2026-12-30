-- | Tests that take over the process's standard streams ('REPL.withProcessOutput'), one after another, as a second taking would get the output of the first.
module ProcessOutputSpec (tests) where

import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar qualified as MVar
import Control.Monad qualified as Monad
import Data.ByteString qualified as ByteString
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Replumb.REPL qualified as REPL
import Support
import System.FilePath ((</>))
import System.IO qualified as IO
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

tests :: Tasty.TestTree
tests =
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
