-- | Tests of sessions and of what a snapshot makes of them.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (wait, withAsync)
import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (NominalDiffTime)
import Facetious (Address (UnixSocket), KeyPair, Listener (..), connect, dial, identity, listenAt, loadKeyPair)
import Kushim.Stream (withStream)
import Kushim.Stream qualified as Stream
import Replumb.Client
import Replumb.Daemon (serveSessions)
import Replumb.Interpreter (Interpreter, withInterpreter)
import Replumb.Interpreter qualified as Interpreter
import Replumb.Remote (Home (..), SessionName, at, withSession)
import Replumb.Snapshot (hashOfBytes)
import System.Directory (createDirectory, removeFile)
import System.Environment (getEnvironment)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

main :: IO ()
main = withSystemTempDirectory "replumb" \directory -> withInterpreter (directory </> "interpreter") \interpreter ->
    Tasty.defaultMain (testGroup "replumb" (map (\test -> test Rig{interpreter, directory}) [sessions, snapshots, renames, daemons]))

data Rig = Rig {interpreter :: Interpreter, directory :: FilePath}

-- | A session as whoever keeps it has it: with a snapshot made of the changes that the results had, and the values.
data Kept = Kept {session :: Session, snapshot :: IORef Snapshot, values :: IORef (Map Hash ByteString), count :: IORef Int}

keeping :: Session -> Snapshot -> IORef (Map Hash ByteString) -> IO Kept
keeping session from values = do
    snapshot <- newIORef from
    count <- newIORef 0
    pure Kept{session, snapshot, values, count}

started :: Rig -> IO Kept
started rig = newIORef Map.empty >>= startedFrom rig empty

startedFrom :: Rig -> Snapshot -> IORef (Map Hash ByteString) -> IO Kept
startedFrom rig from values = do
    environment <- Map.fromList <$> getEnvironment
    session <- Interpreter.start rig.interpreter Home{directory = rig.directory, environment} (\hash -> Map.lookup hash <$> readIORef values) from
    keeping session from values

-- | The session ended, and made again from what was kept of it.
again :: Rig -> Kept -> IO Kept
again rig kept = do
    kept.session.end
    from <- readIORef kept.snapshot
    startedFrom rig from kept.values

ran :: Kept -> Code -> IO (Outcome, Result)
ran kept code = do
    number <- readIORef kept.count <* modifyIORef' kept.count (+ 1)
    (outcome', result) <- run kept.session (Text.pack (show number)) code
    modifyIORef' kept.snapshot (apply result.change)
    modifyIORef' kept.values (<> result.values)
    pure (outcome', result)

-- | All that a statement showed, as text.
data Outcome = Outcome {output :: Text, failed :: Bool}
    deriving (Eq, Show)

run :: Session -> StatementName -> Code -> IO (Outcome, Result)
run session name code = session.start name code >>= \statement -> outcome statement <* statement.forget

outcome :: Statement -> IO (Outcome, Result)
outcome statement = do
    (written, result) <- finished statement
    let ended = either id (maybe "" plain) result.shown
        joined = if Text.null written || Text.null ended || "\n" `Text.isSuffixOf` written then written <> ended else written <> "\n" <> ended
    pure (Outcome{output = joined, failed = either (const True) (const False) result.shown}, result)

showing :: Kept -> Code -> IO Text
showing kept code = do
    (outcome', _) <- ran kept code
    assertBool (Text.unpack outcome'.output) (not outcome'.failed)
    pure outcome'.output

failing :: Kept -> Code -> IO Text
failing kept code = do
    (outcome', _) <- ran kept code
    assertBool ("ran: " <> Text.unpack outcome'.output) outcome'.failed
    pure outcome'.output

says :: Text -> Text -> IO ()
says part whole = assertBool (Text.unpack whole) (part `Text.isInfixOf` whole)

sessions :: Rig -> TestTree
sessions rig =
    testGroup
        "sessions"
        [ testCase "two in one process don't see each other's names, directories or output" do
            one <- started rig
            other <- started rig
            void (showing one "x = 1 :: Int\ncd \"/\"")
            void (failing other "x")
            void (showing other "x = \"two\" :: Text")
            showing one "putStrLn \"one\"\n(x, \"/\")" >>= (@?= "one\n1\n/")
            showing other "x" >>= (@?= "two")
            showing one "pwd" >>= (@?= "Path \"/\"")
            showing other "pwd" >>= (@?= "Path " <> Text.pack (show rig.directory))
        , testCase "a session's variables are its own" do
            values <- newIORef Map.empty
            session <- Interpreter.start rig.interpreter Home{directory = rig.directory, environment = Map.fromList [("WHO", "one")]} (const (pure Nothing)) empty
            one <- keeping session empty values
            other <- started rig
            showing one "import Replumb.Scope\nvariable \"WHO\"" >>= says "one"
            showing other "import Replumb.Scope\nvariable \"WHO\"" >>= says "Nothing"
        , testCase "output comes while a statement runs, to each reader all of it, and the statement is found by its name until it is dropped" do
            kept <- started rig
            void (ran kept "import Control.Concurrent.MVar\ngo <- newEmptyMVar :: IO (MVar ())")
            statement <- kept.session.start "slow" "putStrLn \"begun\" >> takeMVar go >> putStrLn \"done\" >> pure (7 :: Int)"
            withStream statement.output \stream -> do
                stream.next >>= (@?= Just Chunk{stream = Standard, text = "begun\n"})
                void (ran kept "putMVar go ()")
                stream.next >>= (@?= Just Chunk{stream = Standard, text = "done\n"})
                stream.next >>= (@?= Nothing)
            result <- statement.result
            result.shown @?= Right (Just (Plain "7"))
            Just found <- kept.session.find "slow"
            fst <$> outcome found >>= (@?= Outcome{output = "begun\ndone\n7", failed = False})
            found.forget
            kept.session.find "slow" >>= maybe (pure ()) (const (assertFailure "it is still there"))
        , testCase "a statement that is stopped says so, and the others run on" do
            kept <- started rig
            void (ran kept "import Control.Concurrent")
            statement <- kept.session.start "forever" "threadDelay maxBound"
            showing kept "1 + 1" >>= (@?= "2")
            statement.stop
            result <- statement.result
            either pure (const (assertFailure "it ended")) result.shown >>= says "interrupted"
        , testCase "a statement never waits for a reader" do
            kept <- started rig
            showing kept "mapM_ print [1 .. 100000 :: Int]" >>= (@?= 100000) . length . Text.lines
        ]

snapshots :: Rig -> TestTree
snapshots rig =
    testGroup
        "snapshots"
        [ testCase "a session made again has its definitions, values, imports, extensions and directory" do
            kept <- started rig
            void (showing kept "import Data.Map.Strict qualified as Map\nimport Data.Char (ord)\n:set -XNoLambdaCase -XMagicHash")
            void (showing kept "data Colour = Red | Green deriving (Eq, Show)\nclass Named a where name :: a -> Text\ninstance Named Colour where name = Text.pack . show")
            void (showing kept "xs <- pure (Map.fromList [(1 :: Int, \"one\" :: Text)])\nlet twice f = f . f\ncd \"/\"")
            made <- again rig kept
            showing made "(Map.toList xs, twice (+ 1) (ord 'a'), map name [Red, Green])" >>= says "99"
            showing made "pwd" >>= (@?= "Path \"/\"")
            showing made "xs" >>= says "one"
        , testCase "a session made again is without the imports, and the names of an import, that are gone" do
            kept <- started rig
            void (showing kept "import Data.Char (ord)\nlet a = ord 'a'")
            let since text = if "import Data.Char" `Text.isPrefixOf` text then "import Data.Char (ord, sacks)" else text
                changed settings = Settings{imports = "import Granary" : map since settings.imports, extensions = settings.extensions}
            modifyIORef' kept.snapshot \now -> Snapshot{definitions = now.definitions, allSettings = fmap changed now.allSettings, scope = now.scope, settings = now.settings, place = now.place, number = now.number}
            made <- again rig kept
            showing made "(a, ord 'b')" >>= (@?= "97\n98")
            failing made "sacks" >>= says "sacks"
        , testCase "what a statement runs has the definitions of a session made again, and what it binds is kept" do
            kept <- started rig
            void (showing kept "let twice x = 2 * x :: Int\ncode <- pure (\"import Data.Char (ord)\\nput <- pure (twice 21)\\nput\" :: Text)")
            made <- again rig kept
            showing made "runInput code" >>= (@?= "42")
            further <- again rig made
            showing further "(put, ord 'a')" >>= (@?= "42\n97")
        , testCase "a session made again has the documentation of its definitions" do
            kept <- started rig
            void (showing kept "import Replumb.Introspection\n\n-- | Greets someone.\ngreet :: String -> String\ngreet who = \"hi \" <> who\n\n-- | A colour.\ndata Colour\n    = Red -- ^ As barley isn't.\n    | Green")
            let documented session = (,) <$> showing session "docOf \"greet\"" <*> showing session "docOf \"Colour\""
            before@(greet, colour) <- documented kept
            says "-- | Greets someone.\n" greet
            mapM_ (`says` colour) ["-- | A colour.\n", "-- ^ As barley isn't.\n"]
            made <- again rig kept
            documented made >>= (@?= before)
            further <- again rig made
            documented further >>= (@?= before)
        , testCase "values whose types are defined in modules that nothing can import are read" do
            kept <- started rig
            void (showing kept "import Data.ByteString (ByteString)\nimport Data.Time (UTCTime (..), fromGregorian)")
            void (showing kept "time <- pure (UTCTime (fromGregorian 2026 12 24) 60)\nbytes <- pure (\"barley\" :: ByteString)\nperhaps <- pure (Just 5 :: Maybe Int)")
            made <- again rig kept
            shown' <- showing made "(time, bytes, perhaps)"
            mapM_ (`says` shown') ["2026-12-24 00:01:00", "barley", "Just 5"]
        , testCase "what a command said is kept" do
            kept <- started rig
            void (showing kept "r <- [sh|echo barley|]")
            made <- again rig kept
            showing made "r.stdout" >>= says "barley"
        , testCase "a function uses what it was compiled with, whatever its names mean by now" do
            kept <- started rig
            void (showing kept "let f x = x + 1 :: Int")
            void (showing kept "let g y = f (f y)")
            void (showing kept "let f x = x * 10 :: Int")
            showing kept "(f 1, g 1)" >>= (@?= "10\n3")
            made <- again rig kept
            showing made "(f 1, g 1)" >>= (@?= "10\n3")
            further <- again rig made
            showing further "g 1" >>= (@?= "3")
        , testCase "a definition that hides an import says so when it is made, not when it is made again" do
            kept <- started rig
            showing kept "let words = 'w'" >>= says "words now hides"
            made <- again rig kept
            showing made "words" >>= (@?= "'w'")
        , testCase "a value of a type that was defined again is still of the type that it had" do
            kept <- started rig
            void (showing kept "import Codec.Serialise\nimport GHC.Generics (Generic)")
            void (showing kept "data P = P {first :: Int, second :: Int} deriving (Show, Generic)\ninstance Serialise P")
            void (showing kept "p <- pure (P 1 2)")
            void (showing kept "data P = P {second :: Int, first :: Int} deriving (Show, Generic)")
            made <- again rig kept
            showing made "p" >>= says "first = 1, second = 2"
            showing made "P 1 2" >>= says "second = 1, first = 2"
        , testCase "a value whose type has changed is not read" do
            kept <- started rig
            void (showing kept "x <- pure (Just 'a')")
            let otherwise' definition = case definition.content of
                    saved@Saved{} -> definition{content = saved{shape = hashOf ("another" :: Text)}}
                    _ -> definition
            modifyIORef' kept.snapshot \now -> Snapshot{definitions = Map.map otherwise' now.definitions, allSettings = now.allSettings, scope = now.scope, settings = now.settings, place = now.place, number = now.number}
            made <- again rig kept
            failing made "x" >>= says "'s type has changed since it was saved"
        , testCase "values of the session's own types are saved though the types have no Serialise instance, which code isn't given either" do
            kept <- started rig
            void (showing kept "import Codec.Serialise (Serialise (..), serialise)")
            void (showing kept "data Jar = Jar {size :: Int, lid :: Maybe Lid} deriving Show\ndata Lid = Cork [Jar] | Wax deriving Show\nnewtype Box a = Box a deriving Show")
            void (showing kept "size' <- pure (3 :: Int)\njars <- pure [(size', Jar 3 (Just (Cork [Jar 1 (Just Wax)])))]\nbox <- pure (Box (Jar 2 Nothing))")
            failing kept "serialise (Jar 1 Nothing)" >>= says "no Serialise instance for Jar"
            made <- again rig kept
            shown' <- showing made "(jars, box)"
            mapM_ (`says` shown') ["Cork", "Wax", "size = 2"]
            failing made "serialise (Jar 1 Nothing)" >>= says "no Serialise instance for Jar"
        , testCase "an instance that is written later is the one from then on, and what was saved before is still read" do
            kept <- started rig
            void (showing kept "import Codec.Serialise (Serialise (..))\ndata Jar = Jar Int deriving Show\nearly <- pure (Jar 1)")
            void (showing kept "instance Serialise Jar where { encode (Jar size) = encode (size + 100); decode = Jar <$> decode }")
            void (showing kept "late <- pure [Jar 2]")
            made <- again rig kept
            showing made "early" >>= says "Jar 1"
            showing made "late" >>= says "Jar 102"
        , testCase "a value that can't be saved says where it came from and what it showed" do
            kept <- started rig
            void (showing kept "data Press = Press (Int -> Int)\ninstance Show Press where show _ = \"a press\"")
            void (showing kept "press <- pure (Press (+ 1))")
            made <- again rig kept
            told <- failing made "case press of Press go -> go 1"
            mapM_ (`says` told) ["press <- pure (Press (+ 1))", "it showed: a press"]
        , testCase "a name bound to what can't be saved says so, and so does what uses it" do
            kept <- started rig
            void (showing kept "import Data.IORef\nr <- newIORef (1 :: Int)\nlet next = modifyIORef r (+ 1)\nother = 5 :: Int")
            Map.keys . staying <$> readIORef kept.snapshot >>= (@?= [Value "next", Value "r"])
            made <- again rig kept
            failing made "readIORef r" >>= says "r can't be saved, and stayed in the session that bound it: r <- newIORef (1 :: Int)"
            failing made "next" >>= says "uses r: r can't be saved"
            showing made "other" >>= (@?= "5")
            void (showing made "r <- pure (3 :: Int)")
            showing made "r" >>= (@?= "3")
        , testCase "instances and defaults that no name leads to are there" do
            kept <- started rig
            void (showing kept "data T = T\ndata U = U")
            void (showing kept "instance Show T where show _ = \"a T\"")
            void (showing kept "instance Num Text where { fromInteger = Text.pack . show; (+) = Text.append; (*) = undefined; abs = undefined; signum = undefined; negate = undefined }")
            made <- again rig kept
            showing made "T" >>= (@?= "a T")
            showing made "(1 + 2 :: Text)" >>= (@?= "12")
        , testCase "a snapshot has nothing that no name leads to any more" do
            kept <- started rig
            void (showing kept "let big = [1 .. 10] :: [Int]\ny <- pure (3 :: Int)")
            void (showing kept "let big = ()\ny <- pure 'c'")
            now <- readIORef kept.snapshot
            Map.size now.definitions @?= 2
            kept.session.snapshot >>= (@?= now)
        , testCase "a file that was loaded is loaded again as it was, though it is gone" do
            kept <- started rig
            let below = rig.directory </> "loaded"
            createDirectory below
            writeFile (below </> "Foo.hs") "module Foo where\nfoo :: Int\nfoo = 4\n"
            void (showing kept (Code{text = "load \"" <> Text.pack below <> "/Foo.hs\"\nlet bar = foo + 1", bindings = []}))
            writeFile (below </> "Foo.hs") "module Foo where\n"
            made <- again rig kept
            showing made "bar" >>= (@?= "5")
        , testCase "a module that was a statement is loaded again, and submitting it again replaces it" do
            kept <- started rig
            void (showing kept "module Foo where\nfoo :: Int\nfoo = 4\n")
            void (showing kept "let bar = foo + 1")
            made <- again rig kept
            showing made "(foo, bar)" >>= (@?= "4\n5")
            void (showing made "module Foo where\nfoo :: Int\nfoo = 6\n")
            showing made "(foo, bar)" >>= (@?= "6\n5")
        , testCase "a session is forked by making another from its snapshot, and what the two define after is their own" do
            kept <- started rig
            void (showing kept "let f x = x + 1 :: Int")
            from <- readIORef kept.snapshot
            fork <- startedFrom rig from kept.values
            void (showing kept "let f x = x + 2 :: Int")
            showing fork "f 0" >>= (@?= "1")
            showing kept "f 0" >>= (@?= "2")
        ]

-- | As a session from before modules were renamed was kept.
asBefore :: Snapshot -> Snapshot
asBefore snapshot = Snapshot{definitions = fmap definition snapshot.definitions, allSettings = Map.fromList [(hashOf old, old) | old <- map settings (Map.elems snapshot.allSettings)], scope = snapshot.scope, settings = rehashed <$> snapshot.settings, place = snapshot.place, number = snapshot.number}
  where
    definition :: Definition -> Definition
    definition found =
        found
            { content = case found.content of
                Written text -> Written (before text)
                Saved{variable, typeName, modules, shape, value, derived} -> Saved{variable, typeName = before typeName, modules = map before modules, shape, value, derived}
                stays -> stays
            , settings = rehashed found.settings
            }
    settings found = Settings{imports = map before found.imports, extensions = found.extensions}
    rehashed hash = maybe hash (hashOf . settings) (Map.lookup hash snapshot.allSettings)
    before = Text.replace "Dub" "Plain" . Text.replace "Replumb" "Golem" . Text.replace "Replumb.Client" "Replumb"

renames :: Rig -> TestTree
renames rig =
    testGroup
        "renames"
        [ testCase "a session from before modules were renamed has what it had" do
            kept <- started rig
            void (showing kept "import Replumb.Scope qualified\nimport Replumb.Files qualified as Goats\nimport Data.Char qualified as Plain")
            void (showing kept "import Replumb.Command qualified as Command\nran <- Command.capture (Command.command \"echo\" [\"barley\"])")
            void (showing kept "let who = Replumb.Scope.variable \"WHO\"\n    here = Goats.pwd\n    loud = map Plain.toUpper\n    greeting name = [text|hello #{Replumb.Text.toText name}|] :: Text\n    root = Replumb.pwd")
            void (showing kept "let path = \"golem/src/Golem/Files.hs says import Golem.Files\" -- Golem.Files")
            modifyIORef' kept.snapshot asBefore
            made <- again rig kept
            showing made "(loud \"goat\", greeting \"Ada\", path)" >>= \shown' -> mapM_ (`says` shown') ["GOAT", "hello Ada", "golem/src/Golem/Files.hs says import Golem.Files"]
            showing made "ran.stdout" >>= (@?= "barley\n")
            void (showing made "(,,) <$> who <*> here <*> root")
            -- what is defined now has the names of now, though the settings are from before
            void (showing made "let later = Replumb.pwd")
            later <- again rig made
            void (showing later "later >> here >> root")
            showing later "loud \"goat\"" >>= says "GOAT"
            void (failing later "import Golem.Files")
        , testCase "so has one that had loaded a file" do
            kept <- started rig
            let file = rig.directory </> "Granary.hs"
                source = "module Granary where\nimport Golem.Text qualified as Goat\nimport Plain qualified\nsacks :: String\nsacks = show (Goat.toText (\"nine Golem.Text\" :: String), Plain.toMarkdown True)\n"
            writeFile file (Text.unpack (Text.replace "Plain" "Dub" (Text.replace "import Golem" "import Replumb" source)))
            void (showing kept (Code{text = "load \"" <> Text.pack file <> "\"\nlet more = sacks <> \"!\"", bindings = []}))
            writeFile file (Text.unpack source)
            modifyIORef' kept.snapshot \now -> let old = asBefore now in Snapshot{definitions = old.definitions, allSettings = old.allSettings, scope = old.scope, settings = old.settings, place = old.place{files = [(file, hashOfBytes (encodeUtf8 source))]}, number = old.number}
            made <- again rig kept
            showing made "more" >>= says "nine Golem.Text"
            removeFile file
            later <- again rig made
            showing later "more" >>= says "nine Golem.Text"
        ]

daemons :: Rig -> TestTree
daemons rig =
    testGroup
        "daemons"
        [ testCase "a session in another process is as one in this, and another process makes it again from what its client kept" do
            keys <- loadKeyPair (rig.directory </> "identity")
            values <- newIORef Map.empty
            let attached :: FilePath -> SessionName -> Snapshot -> (Kept -> IO a) -> IO a
                attached path name from action = withSession (at (dial (UnixSocket path) >>= connect keys (== identity keys))) name home (\hash -> Map.lookup hash <$> readIORef values) from \session -> keeping session from values >>= action
            from <- serving rig keys 60 "first" \path -> attached path "main" empty \kept -> do
                writeFile (rig.directory </> "Gone.hs") "module Gone where\ngone :: Int\ngone = 4\n"
                void (showing kept "load \"Gone.hs\"\nx <- pure (20 :: Int)\nlet f y = x + y\nputStrLn \"hi\"")
                showing kept "f 1" >>= (@?= "21")
                failing kept "undefined :: Int" >>= says "undefined"
                -- another client of the same session
                attached path "main" empty \other -> do
                    (outcome', _) <- run other.session "of the other" "x"
                    outcome' @?= Outcome{output = "20", failed = False}
                attached path "another" empty \other -> void (failing other "x")
                readIORef kept.snapshot
            removeFile (rig.directory </> "Gone.hs")
            serving rig keys 60 "second" \path -> attached path "main" from \kept -> do
                showing kept "(f 2, gone)" >>= (@?= "22\n4")
        , testCase "a statement goes on without its client, which finds it again" do
            keys <- loadKeyPair (rig.directory </> "identity")
            serving rig keys 60 "third" \path -> do
                let attached = withSession (at (dial (UnixSocket path) >>= connect keys (== identity keys))) "main" home (const (pure Nothing)) empty
                attached \session -> void (session.start "slow" "import Control.Concurrent\nputStrLn \"begun\"\nthreadDelay 300000\nputStrLn \"done\"")
                attached \session -> session.find "slow" >>= maybe (assertFailure "it is gone") (fmap fst . outcome) >>= (@?= Outcome{output = "begun\ndone\n", failed = False})
        , testCase "a daemon ends once nothing has needed it for as long as it was told" do
            keys <- loadKeyPair (rig.directory </> "identity")
            socket <- listenAt (UnixSocket (rig.directory </> "idle"))
            withAsync (serveSessions rig.interpreter 0.2 (pure . (== identity keys)) Listener{keys, socket}) \running -> do
                withSession (at (dial (UnixSocket (rig.directory </> "idle")) >>= connect keys (== identity keys))) "main" home (const (pure Nothing)) empty \session -> do
                    threadDelay 500000
                    (outcome', _) <- run session "one" "1 + 1"
                    outcome'.output @?= "2"
                timeout 5000000 (wait running) >>= (@?= Just ())
        ]
  where
    home = Home{directory = rig.directory, environment = Map.empty}

serving :: Rig -> KeyPair -> NominalDiffTime -> FilePath -> (FilePath -> IO a) -> IO a
serving rig keys patience name action = do
    let path = rig.directory </> name
    socket <- listenAt (UnixSocket path)
    withAsync (serveSessions rig.interpreter patience (pure . (== identity keys)) Listener{keys, socket}) \_ -> action path
