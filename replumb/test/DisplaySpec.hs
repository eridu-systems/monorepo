-- | Tests of what values show as ("Replumb.Display").
module DisplaySpec (tests) where

import Codec.Serialise qualified as Serialise
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Time qualified as Time
import Replumb.Diff (FileDiff (..), Hunk (..), Line (..))
import Replumb.Display (Display (..))
import Replumb.Display qualified as Display
import Replumb.Entry (Entry (..), Kind (..))
import Replumb.Internal.Shown (readable)
import Replumb.REPL (REPL)
import Replumb.REPL.Statement (ExecResult (..))
import Support
import System.Directory qualified as Directory
import System.FilePath ((</>))
import System.IO.Temp qualified as Temp
import System.Posix.Files qualified as Posix
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests of what a statement's value shows as.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "display"
        [ HUnit.testCase "a value is shown by its type: text as itself, Markdown as prose, anything else that has Show by it, and what has neither as its type" do
            withLoaded (["import Replumb", "import Replumb.Display"] <> rc <> ["data Beast = Beast Int deriving (Show)", "data Tabled = Tabled", "instance ToDisplay Tabled where toDisplay _ = pure (Table [[Plain \"a\", Prose \"b\"]])", "data Mute = Mute"]) \Loaded{repl} -> do
                shownOf repl "Text.pack \"hi\"" >>= (@?= Just (Plain "hi"))
                shownOf repl "\"hi\" :: String" >>= (@?= Just (Plain "hi"))
                shownOf repl "Markdown (Text.pack \"*hi*\")" >>= (@?= Just (Prose "*hi*"))
                shownOf repl "beast + 1" >>= (@?= Just (Plain "667"))
                shownOf repl "Just beast" >>= (@?= Just (Plain "666"))
                shownOf repl "Beast 3" >>= (@?= Just (Plain "Beast 3"))
                shownOf repl "Tabled" >>= (@?= Just (Table [[Plain "a", Prose "b"]]))
                shownOf repl "Mute" >>= (@?= Just (Plain "Mute: can't be shown"))
                shownOf repl "Text.length" >>= (@?= Just (Plain "Text -> Int: can't be shown"))
                shownOf repl "()" >>= (@?= Nothing)
        , HUnit.testCase "write, edit and editAll show nothing, however big the change" $ Temp.withSystemTempDirectory "display" \directory ->
            withLoaded (["import Replumb"] <> rc) \Loaded{repl} -> do
                let file = Text.pack (show (directory </> "f"))
                shownOf repl ("write " <> file <> " (\"first\\n\" <> Text.replicate 2000 \"line\\n\")") >>= (@?= Nothing)
                shownOf repl ("edit " <> file <> " [(\"first\", \"1st\")]") >>= (@?= Nothing)
                shownOf repl ("editAll " <> file <> " \"line\" \"word\"") >>= (@?= Nothing)
        , HUnit.testCase "tuples, lists, Maybe and Either of displayable things stack their parts, and never show a Display's constructors" do
            withLoaded (["import Replumb", "import Replumb.Display", "import Data.Map qualified as Map"] <> rc) \Loaded{repl} -> do
                shownOf repl "(True, \"a\" :: String)" >>= (@?= Just (Stack [Plain "True", Plain "a"]))
                shownOf repl "(True, False, True, False, True)" >>= (@?= Just (Stack (Plain <$> ["True", "False", "True", "False", "True"])))
                shownOf repl "(Plain (Text.pack \"x\"), [Prose (Text.pack \"y\")])" >>= (@?= Just (Stack [Plain "x", Stack [Prose "y"]]))
                shownOf repl "[Just True, Nothing]" >>= (@?= Just (Stack [Plain "True", Plain "Nothing"]))
                shownOf repl "[Left True, Right (Plain (Text.pack \"r\"))] :: [Either Bool Display]" >>= (@?= Just (Stack [Plain "True", Plain "r"]))
                Just holder <- plainOf repl "Map.singleton (1 :: Int) (Plain (Text.pack \"x\"))"
                Text.isInfixOf "Plain" holder @?= False
        , HUnit.testCase "a map is a table, or each value below its key where one has several lines, and a set its elements" do
            withLoaded (["import Replumb", "import Data.Map qualified as Map", "import Data.Set qualified as Set"] <> rc) \Loaded{repl} -> do
                shownOf repl "Map.fromList [(1 :: Int, \"one\" :: String), (2, \"two\")]" >>= (@?= Just (Table [[Plain "1", Plain "one"], [Plain "2", Plain "two"]]))
                shownOf repl "Map.fromList [(1 :: Int, \"one\\nuno\" :: String), (2, \"two\")]" >>= (@?= Just (Stack [Plain "1", Plain "one\nuno", Plain "2", Plain "two"]))
                shownOf repl "Set.fromList [True, False]" >>= (@?= Just (Stack [Plain "False", Plain "True"]))
        , HUnit.testCase "what show says has its strings without escapes, but for characters that a terminal acts on, and a line for each field once it is wide" do
            readable (show (Just ("“a”" :: String), 'x', [1 :: Int, -2])) @?= "(Just \"“a”\",'x',[1,-2])"
            readable (show ["\ESC[1m\t\"" :: String]) @?= "[\"\\ESC[1m\t\"\"]"
            readable (show (Text.Encoding.encodeUtf8 "é — ✓")) @?= "\"é — ✓\""
            readable (show ("é\255" :: String)) @?= "\"éÿ\""
            readable (show (Hunk 1 1 1 1 [Removed "\"a"])) @?= "@@ -1,1 +1,1 @@\n-\"a"
            readable "it's (unbalanced" @?= "it's (unbalanced"
            readable (show (Candidate{name = "x'", notes = [Just "one\ntwo", Nothing], next = [Candidate{name = Text.unpack (Text.replicate 60 "y"), notes = [], next = []}]}))
                @?= Text.intercalate
                    "\n"
                    [ "Candidate"
                    , "  { name = \"x'\""
                    , "  , notes ="
                    , "      [ Just \"one"
                    , "          two\""
                    , "      , Nothing"
                    , "      ]"
                    , "  , next ="
                    , "      [ Candidate"
                    , "          { name = \"" <> Text.replicate 60 "y" <> "\""
                    , "          , notes = []"
                    , "          , next = []"
                    , "          }"
                    , "      ]"
                    , "  }"
                    ]
        , HUnit.testCase "JSON is shown as JSON, on one line where it is short, and is what a statement decodes to if it doesn't say" do
            withLoaded (["import Replumb.Display", "import Data.Aeson qualified as Aeson"] <> rc) \Loaded{repl} -> do
                shownOf repl "Aeson.decode \"{\\\"b\\\": [1, \\\"x\\\"], \\\"a\\\": null}\"" >>= (@?= Just (Plain "{\"a\":null,\"b\":[1,\"x\"]}"))
                shownOf repl "Aeson.object [(\"long\", Aeson.toJSON (replicate 2 (replicate 60 'x'))), (\"none\", Aeson.toJSON [()])]"
                    >>= (@?= Just (Plain ("{\n  \"long\": [\n    \"" <> Text.replicate 60 "x" <> "\",\n    \"" <> Text.replicate 60 "x" <> "\"\n  ],\n  \"none\": [[]]\n}")))
        , HUnit.testCase "a type shown by its Show instance says so by deriving via AsShow" do
            withLoaded (["import Replumb.Display"] <> rc <> ["data Pair = Pair Int Int deriving (Show)", "deriving via AsShow Pair instance ToDisplay Pair"]) \Loaded{repl} ->
                shownOf repl "Pair 1 2" >>= (@?= Just (Plain "Pair 1 2"))
        , HUnit.testCase "a type shown as its text says so by deriving via AsText, and values written at times are a table, a generation its directory" do
            let instant = read "2026-12-03 05:43:07 UTC"
            Display.timestampIn (Time.TimeZone 60 False "CET") instant @?= "2026-12-03 06:43:07 CET"
            Display.timestamp instant @?= "2026-12-03 05:43:07 UTC"
            withLoaded (["import Replumb.Display", "import Replumb.Generation", "import Replumb.Text", "import Data.Time"] <> rc <> ["newtype Name = Name Text.Text", "instance ToText Name where toText (Name text) = text <> \"!\"", "deriving via AsText Name instance ToDisplay Name"]) \Loaded{repl} -> do
                shownOf repl "Name (Text.pack \"x\")" >>= (@?= Just (Plain "x!"))
                shownOf repl "[(read \"2026-11-26 21:00:55 UTC\" :: UTCTime, Name (Text.pack \"y\"))]" >>= (@?= Just (Table [[Plain "2026-11-26 21:00:55 UTC", Plain "y!"]]))
                shownOf repl "Generation \"/a\"" >>= (@?= Just (Plain "/a"))
                shownOf repl "[Generation \"/a\", Generation \"/b\"]" >>= (@?= Just (Stack [Plain "/a", Plain "/b"]))
                shownOf repl "stacked [True, False]" >>= (@?= Just (Stack [Plain "True", Plain "False"]))
        , HUnit.testCase "paths are a grid of entries with their kinds, directories first and with no leading ./, as they are in the statement's directory" do
            Temp.withSystemTempDirectory "display" \directory -> do
                Directory.createDirectory (directory </> "folder")
                writeFile (directory </> "file") "x"
                writeFile (directory </> "program") "#!/bin/sh"
                Posix.setFileMode (directory </> "program") 0o755
                Posix.createSymbolicLink "folder" (directory </> "link")
                Posix.createSymbolicLink "nowhere" (directory </> "orphan")
                Posix.createNamedPipe (directory </> "pipe") 0o600
                withLoaded (["import Replumb"] <> rc) \Loaded{repl} -> do
                    _ <- exec repl (Text.pack ("cd " <> show directory))
                    shownOf repl "ls \".\""
                        >>= (@?= Just (Grid directory [Entry "folder" Directory True, Entry "link" Symlink True, Entry "file" Regular False, Entry "orphan" Orphan False, Entry "pipe" Pipe False, Entry "program" Executable False]))
                    shownOf repl "(\"fo*\" :: Glob)" >>= (@?= Just (Grid directory [Entry "folder" Directory True]))
                    plainOf repl "ls \".\"" >>= (@?= Just "folder/\nlink@\nfile\norphan@\npipe|\nprogram*")
        , HUnit.testCase "a command's result is what it wrote to stdout, then its stderr under a marker, then its exit code only if it failed" do
            withLoaded (["import Replumb"] <> rc) \Loaded{repl} -> do
                shownOf repl "[sh|printf out|]" >>= (@?= Just (Stack [Plain "out"]))
                shownOf repl "[sh|printf err >&2|]" >>= (@?= Just (Stack [Plain "stderr:\nerr"]))
                shownOf repl "[sh|sh -c 'printf out; printf err >&2; exit 3'|]" >>= (@?= Just (Stack [Plain "out", Plain "stderr:\nerr", Plain "exit code 3"]))
                plainOf repl "[sh|printf 'a\\n'; exit 1|]" >>= (@?= Just "a\n\nexit code 1")
        , HUnit.testCase "a command's result shows its output as a terminal would, the text that a carriage return overwrites left out" do
            withLoaded (["import Replumb"] <> rc) \Loaded{repl} -> do
                shownOf repl "[sh|printf 'Counting 1%%\\rCounting 100%%, done.\\r\\nnext\\n' >&2|]" >>= (@?= Just (Stack [Plain "stderr:\nCounting 100%, done.\nnext\n"]))
                shownOf repl "[sh|printf 'a\\rb\\nc'|]" >>= (@?= Just (Stack [Plain "b\nc"]))
                shownOf repl "(.stderr) <$> [sh|printf 'a\\rb' >&2|]" >>= (@?= Just (Plain "a\rb"))
        , HUnit.testCase "a diff shows a line of kilobytes and a rewrite of many lines cut short, and says how much it left out" do
            let long = Text.replicate 3000 "x"
                shown = Display.plain (Diff [FileDiff (Just "f") [Hunk 1 1 1 200 (Removed long : replicate 199 (Added "b"))]])
            Text.length shown < 6000 @?= True
            ("… (2761 more characters)" `Text.isInfixOf` shown, "… (81 more lines)" `Text.isInfixOf` shown) @?= (True, True)
        , HUnit.testCase "hunks are a diff, and a module's documentation Haskell" do
            withLoaded (["import Replumb", "import Replumb.Introspection"] <> rc) \Loaded{repl} -> do
                shownOf repl "diff (Text.pack \"a\\nb\\n\") (Text.pack \"a\\nc\\n\")"
                    >>= (@?= Just (Diff [FileDiff Nothing [Hunk{oldStart = 1, oldCount = 2, newStart = 1, newCount = 2, lines = [Context "a", Removed "b", Added "c"]}]]))
                shownOf repl "docOf \"Data.Maybe\"" >>= \case
                    Just (Stack [Stack (Haskell listing : _)]) -> HUnit.assertBool (Text.unpack listing) ("isJust :: Maybe a -> Bool" `Text.isInfixOf` listing)
                    other -> HUnit.assertFailure (show other)
        , HUnit.testCase "plain is the text a host that has only text shows" do
            Display.plain (Stack [Plain "a", Prose "b", Grid "/" [Entry "d" Directory True, Entry "f" Regular False], Table [[Plain " M", Prose "x\ny", Haskell "a :: Int"]], Diff [FileDiff (Just "f") [Hunk 1 1 1 1 [Removed "a", Added "b"]]]])
                @?= "a\nb\nd/\nf\n M  x y  a :: Int\nf\n@@ -1,1 +1,1 @@\n-a\n+b"
            Display.plain (Table [[Plain "a", Plain ""], [Plain "b", Plain "c"]]) @?= "a\nb  c"
        , HUnit.testCase "a display is kept as JSON and as CBOR, which read back what was written" do
            let display = Stack [Plain "a", Prose "b", Haskell "c", Grid "/" [Entry "d" Directory True], Table [[Plain "x", Prose "y"]], Diff [FileDiff (Just "f") [Hunk 1 1 1 2 [Context "c", Removed "a", Added "b"]]]]
            Aeson.eitherDecode (Aeson.encode display) @?= Right display
            Serialise.deserialise (Serialise.serialise display) @?= display
        ]

data Candidate = Candidate {name :: String, notes :: [Maybe String], next :: [Candidate]}
    deriving (Show)

shownOf :: REPL IO -> Text -> IO (Maybe Display)
shownOf repl statement = (.shown) <$> exec repl statement

plainOf :: REPL IO -> Text -> IO (Maybe Text)
plainOf = showing
