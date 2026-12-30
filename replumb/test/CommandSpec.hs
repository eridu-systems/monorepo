-- | Tests of "Replumb.Command": running commands, their output, limits and terminal.
module CommandSpec (tests) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Exception qualified as Exception
import Control.Monad (replicateM_)
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Replumb.Command
import Replumb.Internal.Command.Script (placeInterpolations)
import Replumb.Internal.Interpolation (Piece (..))
import Replumb.Message qualified as Message
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Support (Loaded (..), exec, rc, showing, statementIn, uninterrupted, withLoaded)
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.Exit qualified as Exit
import System.FilePath ((</>))
import System.IO qualified as IO
import System.IO.Temp qualified as Temp
import System.Posix.Files qualified as Files
import System.Posix.IO qualified as Posix
import System.Posix.Terminal qualified as Terminal
import System.Timeout qualified as Timeout
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

argumentsOf :: Command -> IO Text.Text
argumentsOf toRun = (.stdout) <$> capture toRun

placed :: [String] -> Either (Int, String) ()
placed = (() <$) . placeInterpolations . pieces

pieces :: [String] -> [Piece]
pieces =
    concatMap \case
        "HOLE" -> [Interpolated 0 "x"]
        chunk -> [Literal chunk]

-- | Tests of commands. Those of the environment run when no other does.
tests :: Tasty.TestTree
tests = Tasty.dependentTestGroup "commands" Tasty.AllFinish [Tasty.testGroup "at once" [commandTests, terminalTests], environmentTests]

commandTests :: Tasty.TestTree
commandTests =
    Tasty.testGroup
        "commands"
        [ HUnit.testCase "command runs one program with the arguments it is given" do
            argumentsOf (command "printf" ["<%s>", "a b", "|"]) >>= (@?= "<a b><|>")
        , HUnit.testCase "shell runs a script with sh -c: pipes, redirects, globs and && are the shell's" do
            argumentsOf (shell "cd / && printf 'b\\na\\nc\\n' | sort | head -n 2 2>/dev/null && echo $PWD /et?") >>= (@?= "a\nb\n/ /etc\n")
            result <- capture (shell "echo out; echo err >&2; exit 3" :: Command)
            (result.exitCode, result.stdout, result.stderr) @?= (Exit.ExitFailure 3, "out\n", "err\n")
        , HUnit.testCase "a shell pipeline passes megabytes through every stage" do
            argumentsOf (shell "head -c 3000000 /dev/zero | cat | wc -c") >>= (@?= "3000000\n")
        , HUnit.testCase "quote makes any text one word of a script, as it is" do
            let awkward = "a 'b' \"c\" $HOME `id` * \\ \n;|&"
            argumentsOf (shell ("printf '<%s>' " <> quote awkward)) >>= (@?= "<" <> awkward <> ">")
        , HUnit.testCase "a command that can't start throws" do
            Exception.try @CommandNotStarted (capture (command "/nonexistent/program" [])) >>= \case
                Left (CommandNotStarted why) -> why HUnit.@?= Message.noExecutable "/nonexistent/program"
                Right result -> HUnit.assertFailure ("started: " <> show result)
        , HUnit.testCase "stream calls back with the output as it comes and gives the exit code" do
            seen <- IORef.newIORef []
            code <- stream (command "sh" ["-c", "echo out; echo err >&2; exit 2"]) \output -> IORef.modifyIORef' seen (output :)
            code @?= Exit.ExitFailure 2
            Set.fromList <$> IORef.readIORef seen >>= (@?= Set.fromList [Stdout "out\n", Stderr "err\n"])
        , HUnit.testCase "a command started in one thread doesn't hold up the output of another's" do
            _ <- capture (command "echo" ["warm up"])
            let spawns = replicateM_ 20 (Async.async (stream (command "sleep" ["20"]) (\_ -> pure ())))
            Async.withAsync spawns \_ -> replicateM_ 50 do
                Timeout.timeout 10000000 (capture (command "echo" ["hi"])) >>= maybe (HUnit.assertFailure "a capture waited for another thread's command") (\result -> result.stdout @?= "hi\n")
        , HUnit.testCase "a command that is stopped takes with it what runs in process groups of its own, as under timeout" $
            Temp.withSystemTempDirectory "replumb" \directory -> do
                let started = directory </> "started"
                    running pid = Directory.doesDirectoryExist ("/proc" </> pid)
                    within tries condition = condition >>= \met -> if met || tries == (0 :: Int) then pure met else Concurrent.threadDelay 100000 >> within (tries - 1) condition
                Async.withAsync (capture (command "sh" ["-c", "timeout 60 sh -c 'echo $$ > \"$0.new\"; mv \"$0.new\" \"$0\"; exec sleep 60' \"$0\"; true", Text.pack started])) \_ ->
                    within 100 (Directory.doesFileExist started) >>= HUnit.assertBool "it starts"
                pid <- filter (/= '\n') <$> readFile started
                within 100 (not <$> running pid) >>= HUnit.assertBool "it ends"
        , HUnit.testCase "a command's memory is limited to 4 GiB of data" do
            (.stdout) <$> capture (command "sh" ["-c", "ulimit -d"]) >>= (@?= "4194304\n")
        , HUnit.testCase "a command has no descriptors but its standard streams, whatever the process has open and not close-on-exec" do
            leaked <- Posix.openFd "/dev/null" Posix.ReadOnly Posix.defaultFileFlags{Posix.cloexec = False}
            let listed = (.stdout) <$> capture (command "ls" ["/proc/self/fd"])
            (Set.fromList . Text.lines <$> listed `Exception.finally` Posix.closeFd leaked) >>= (@?= Set.fromList ["0", "1", "2", "3"])
        , HUnit.testCase "a command gets the whole environment of the process" do
            Environment.setEnv "REPLUMB_TEST_VARIABLE" "kept"
            (.stdout) <$> capture (command "printenv" ["REPLUMB_TEST_VARIABLE"]) >>= (@?= "kept\n")
        , HUnit.testCase "an interpolation may stand where a word of the script may start: bare, after other text, in a $(…) inside double quotes, after a comment or a here-document" do
            mapM_
                (\script -> (script, placed script) @?= (script, Right ()))
                [ ["grep x ", "HOLE", " | wc -l"]
                , ["cp ", "HOLE", "/a.txt ", "HOLE"]
                , ["echo \"n: $(wc -l < ", "HOLE", ")\""]
                , ["echo 'it''s' \"a \\\" b\" ", "HOLE"]
                , ["# don't\necho ", "HOLE"]
                , ["cat <<'EOF'\nit's\nEOF\necho ", "HOLE"]
                , ["cat <<-END > out; echo\n\tit's\n\tEND\necho ", "HOLE"]
                , ["cat <<< \"it\" ", "HOLE"]
                , ["a=$((1 + (2))); echo \"$(echo $(echo ", "HOLE", "))\""]
                ]
        , HUnit.testCase "an interpolation inside quotes closes them before it and opens them again after" do
            let hole = Interpolated 0 "x"
            placeInterpolations [Literal "echo \"$(echo \"a\") ", hole, Literal " b\" 'c", hole, Literal "d'"]
                @?= Right [Literal "echo \"$(echo \"a\") ", Literal "\"", hole, Literal "\"", Literal " b\" 'c", Literal "'", hole, Literal "'", Literal "d'"]
        , HUnit.testCase "an interpolation in the shell's backquotes or ${…} inside double quotes, or in a here-document, is refused" do
            let inExpansion script = HUnit.assertBool (show script) (either (("backquotes" `List.isInfixOf`) . snd) (const False) (placed script))
            inExpansion ["echo \"`cat ", "HOLE", "`\""]
            inExpansion ["echo \"${x:-", "HOLE", "}\""]
            HUnit.assertBool "a here-document" (either (("here-document" `List.isInfixOf`) . snd) (const False) (placed ["cat <<EOF > f\na ", "HOLE", "\nEOF\n"]))
        , HUnit.testCase "in a here-document with a quoted delimiter an interpolation is text, written as it was" do
            let written = [Literal "cat <<'EOF'\necho ", Interpolated 3 "HOME", Literal " ", Interpolated 9 "a {b} \"c\"", Literal "\nEOF\necho ", Interpolated 20 "x", Literal "\ncat <<\"A\" <<\\B\n", Interpolated 30 "y", Literal "\nA\n", Interpolated 40 "z", Literal "\nB\n"]
            placeInterpolations written
                @?= Right
                    [ Literal "cat <<'EOF'\necho "
                    , Literal "#{HOME}"
                    , Literal " "
                    , Literal "#{a {b} \"c\"}"
                    , Literal "\nEOF\necho "
                    , Interpolated 20 "x"
                    , Literal "\ncat <<\"A\" <<\\B\n"
                    , Literal "#{y}"
                    , Literal "\nA\n"
                    , Literal "#{z}"
                    , Literal "\nB\n"
                    ]
            HUnit.assertBool "an unquoted delimiter" (either (("here-document" `List.isInfixOf`) . snd) (const False) (placeInterpolations (pieces ["cat <<EOF\n", "HOLE", "\nEOF\n"])))
        ]

-- | The tests of commands on the host's terminal, which is the process's own, so they run one after another.
terminalTests :: Tasty.TestTree
terminalTests =
    Tasty.dependentTestGroup
        "on a terminal"
        Tasty.AllFinish
        [ HUnit.testCase "attach runs a command on the host's terminal, as the leader of a session whose controlling terminal it is" do
            (master, slave) <- Terminal.openPseudoTerminal
            useTerminal Terminal{variables = [("TERM", "replumb-test")], within = \run -> run slave}
            host <- Posix.fdToHandle master
            IO.hSetBuffering host IO.NoBuffering
            let heard = Timeout.timeout 10000000 (IO.hGetLine host) >>= maybe (HUnit.assertFailure "the terminal said nothing") pure
            Async.withAsync (attach (command "sh" ["-c", "test -t 0 && test -t 1 && test -t 2 && echo \"$TERM\" && echo hello > /dev/tty && read line && echo \"got $line\" >&2"])) \running -> do
                heard >>= (@?= "replumb-test\r")
                heard >>= (@?= "hello\r")
                IO.hPutStr host "typed\n"
                heard >>= \line -> HUnit.assertBool (show line) ("got typed\r" `List.isSuffixOf` line)
                Async.wait running
        , HUnit.testCase "attach throws the exit code of a command on the terminal that fails, and keeps the host's variables out of other commands" do
            (_, slave) <- Terminal.openPseudoTerminal
            useTerminal Terminal{variables = [("REPLUMB_TEST_TERMINAL", "1")], within = \run -> run slave}
            Exception.try @CommandFailed (attach (command "sh" ["-c", "exit 3"])) >>= (@?= Left (CommandFailed (Exit.ExitFailure 3)))
            (.stdout) <$> capture (command "env" []) >>= \environment -> HUnit.assertBool "not in a captured command" (not ("REPLUMB_TEST_TERMINAL" `Text.isInfixOf` environment))
        , HUnit.testCase "a command on the terminal has no descriptors but its standard streams" do
            (_, slave) <- Terminal.openPseudoTerminal
            useTerminal Terminal{variables = [], within = \run -> run slave}
            Temp.withSystemTempDirectory "replumb" \directory -> do
                attach (command "sh" ["-c", "ls /proc/self/fd > \"$1\"", "sh", Text.pack (directory </> "listed")])
                Set.fromList . lines <$> readFile (directory </> "listed") >>= (@?= Set.fromList ["0", "1", "2", "3"])
        , HUnit.testCase "[sh'|…|] runs the command on the host's terminal, shows nothing, and fails with the exit code" do
            (master, slave) <- Terminal.openPseudoTerminal
            host <- Posix.fdToHandle master
            withLoaded rc \Loaded{repl} -> do
                REPL.inSession repl (useTerminal Terminal{variables = [], within = \run -> run slave})
                _ <- exec repl "let target = (\"a b\" :: Text.Text)"
                showing repl "[sh'|printf '<%s>' #{target}|]" >>= (@?= Nothing)
                traverse (const (IO.hGetChar host)) [1 .. 5 :: Int] >>= (@?= "<a b>")
                showing repl "[sh'|true|]" >>= (@?= Nothing)
                statementIn repl uninterrupted "[sh'|false|]" >>= \case
                    Left failure -> REPLFailure.render failure @?= "exit code 1"
                    Right result -> HUnit.assertFailure ("ran: " <> show result)
        ]

-- | The list of variables is the process's environment, which every command started meanwhile reads, so these run when no other test does.
environmentTests :: Tasty.TestTree
environmentTests =
    Tasty.dependentTestGroup
        "REPLUMB_COMMAND_WITHOUT"
        Tasty.AllFinish
        [ HUnit.testCase "a relative executable is looked for in the session's directory" do
            withLoaded (["import Replumb"] <> rc) \Loaded{repl, directory} -> do
                let script = directory </> "here.sh"
                writeFile script "#!/bin/sh\necho ran\n"
                Files.setFileMode script 0o755
                _ <- exec repl ("cd " <> Text.pack (show directory))
                showing repl "[sh|./here.sh|]" >>= \shown -> HUnit.assertBool (show shown) (maybe False ("ran" `Text.isInfixOf`) shown)
        , HUnit.testCase "REPLUMB_COMMAND_WITHOUT lists the variables that programs don't get" do
            Environment.setEnv "REPLUMB_TEST_HIDDEN" "hidden"
            Environment.setEnv "REPLUMB_TEST_KEPT" "kept"
            Environment.setEnv "REPLUMB_COMMAND_WITHOUT" "REPLUMB_TEST_HIDDEN:REPLUMB_COMMAND_WITHOUT"
            stdout <- (.stdout) <$> capture (command "env" []) `Exception.finally` Environment.unsetEnv "REPLUMB_COMMAND_WITHOUT"
            let names = Set.fromList [Text.takeWhile (/= '=') line | line <- Text.lines stdout]
            (Set.member "REPLUMB_TEST_KEPT" names, Set.member "REPLUMB_TEST_HIDDEN" names, Set.member "REPLUMB_COMMAND_WITHOUT" names) @?= (True, False, False)
        , HUnit.testCase "program finds an executable on the session's PATH, the process's having none" do
            withLoaded rc \Loaded{repl, directory} -> Temp.withSystemTempDirectory "replumb" \nothing -> do
                path <- Environment.getEnv "PATH"
                window <- REPL.newSession repl directory (Map.fromList [("PATH", path)])
                Environment.setEnv "PATH" nothing
                found <- REPL.inSession window (program "ssh") `Exception.finally` Environment.setEnv "PATH" path
                HUnit.assertBool ("an absolute path, not the name: " <> found) ("/" `List.isPrefixOf` found)
        , HUnit.testCase "a session's own PATH finds every program, the process's having none" do
            withLoaded rc \Loaded{repl, directory} -> Temp.withSystemTempDirectory "replumb" \nothing -> do
                path <- Environment.getEnv "PATH"
                window <- REPL.newSession repl directory (Map.fromList [("PATH", path)])
                Environment.setEnv "PATH" nothing
                result <- REPL.inSession window (capture (command "printf" ["ok"])) `Exception.finally` Environment.setEnv "PATH" path
                result.stdout @?= "ok"
        , HUnit.testCase "a prlimit on the session's PATH doesn't start the commands" do
            withLoaded rc \Loaded{repl, directory} -> Temp.withSystemTempDirectory "replumb" \shadowing -> do
                writeFile (shadowing </> "prlimit") "#!/bin/sh\nexit 9\n"
                Files.setFileMode (shadowing </> "prlimit") 0o755
                path <- Environment.getEnv "PATH"
                window <- REPL.newSession repl directory (Map.fromList [("PATH", shadowing <> ":" <> path)])
                result <- REPL.inSession window (capture (command "printf" ["ok"]))
                result.stdout @?= "ok"
        ]
