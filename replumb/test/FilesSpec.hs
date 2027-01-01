-- | Tests of "Replumb.Files" and its globs.
module FilesSpec (tests) where

import Control.Exception qualified as Exception
import Data.ByteString qualified as ByteString
import Data.IORef qualified as IORef
import Data.List (isPrefixOf, isSuffixOf, nub)
import Data.Proxy (Proxy (..))
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Replumb.Complete (Complete (..), Completion (..))
import Replumb.Display qualified as Display
import Replumb.Entry (Kind (..))
import Replumb.Files
import Replumb.Internal.Session qualified as Session
import Replumb.Match (Match (..), Position (..))
import Replumb.Message qualified as Message
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.FilePath (takeFileName, (</>))
import System.IO.Temp qualified as Temp
import System.Posix.Files qualified as Posix
import System.Posix.User qualified as User
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

inTemporaryDirectory :: (FilePath -> IO a) -> IO a
inTemporaryDirectory action = Temp.withSystemTempDirectory "files" \directory -> do
    before <- Directory.getCurrentDirectory
    Exception.bracket_ (Directory.setCurrentDirectory directory) (Directory.setCurrentDirectory before) (action directory)

-- | In a temporary directory, with another that is on another file system: tests have theirs in @/dev/shm@.
betweenFileSystems :: (FilePath -> IO a) -> IO a
betweenFileSystems action = inTemporaryDirectory \here -> Temp.withTempDirectory "/tmp" "files" \there -> do
    devices <- traverse (fmap Posix.deviceID . Posix.getFileStatus) [here, there]
    HUnit.assertBool "two file systems" (length (nub devices) == 2)
    action there

failsWith :: IO a -> Text -> IO ()
failsWith action message =
    Exception.try action >>= \case
        Left (failure :: FilesFailure) -> Exception.displayException failure @?= Text.unpack message
        Right _ -> HUnit.assertFailure ("expected: " <> Text.unpack message)

failsWithPrefix :: IO a -> Text -> IO ()
failsWithPrefix action prefixText =
    Exception.try action >>= \case
        Left (failure :: FilesFailure) -> HUnit.assertBool (Exception.displayException failure) (Text.unpack prefixText `isPrefixOf` Exception.displayException failure)
        Right _ -> HUnit.assertFailure ("expected: " <> Text.unpack prefixText)

-- | The tests of the files.
tests :: Tasty.TestTree
tests =
    Tasty.dependentTestGroup
        "file operations"
        Tasty.AllFinish
        [ HUnit.testCase "cd changes the directory commands run in, and pwd says it" $ inTemporaryDirectory \directory -> do
            mkdir "a/b"
            cd "a/b"
            pwd >>= \(Path now) -> Directory.canonicalizePath now >>= \expected -> Directory.canonicalizePath (directory </> "a/b") >>= (@?= expected)
        , HUnit.testCase "cd to a file or a missing directory fails" $ inTemporaryDirectory \_ -> do
            writeFile "f" ""
            cd "f" `failsWith` Message.pathFailed "cd" "f" Message.isNotADirectory
            cd (literal "nope") `failsWith` Message.pathFailed "cd" "nope" Message.isNotADirectory
        , HUnit.testCase "mkdir makes parents and accepts a directory that is there" $ inTemporaryDirectory \_ -> do
            mkdir "a/b/c"
            mkdir "a/b/c"
            exists "a/b/c" >>= (@?= True)
            exists "a/x" >>= (@?= False)
        , HUnit.testCase "mkdir over a file fails" $ inTemporaryDirectory \_ -> do
            writeFile "f" ""
            mkdir "f" `failsWith` Message.pathFailed "mkdir" "f" Message.existsAndIsNotADirectory
        , HUnit.testCase "ls lists a directory's entries that aren't hidden, directories first and then by name, under its path (none for the current directory); a file lists as itself" $ inTemporaryDirectory \_ -> do
            mkdir "d"
            mkdir "d/z"
            mapM_ (\name -> writeFile ("d" </> name) "") ["b", "a", ".h"]
            ls "d" >>= (@?= ["d/z", "d/a", "d/b"])
            ls "d/a" >>= (@?= ["d/a"])
            ls "." >>= (@?= ["d"])
            ls "d/.h" >>= (@?= ["d/.h"])
            ls (literal "missing") `failsWith` Message.pathFailed "ls" "missing" Message.doesNotExist
        , HUnit.testCase "cp copies a file, replaces one, and goes into a directory" $ inTemporaryDirectory \_ -> do
            writeFile "a" "one"
            writeFile "b" "old"
            mkdir "d"
            cp "a" "b"
            readFile "b" >>= (@?= "one")
            cp "a" "d"
            readFile "d/a" >>= (@?= "one")
        , HUnit.testCase "cp refuses a directory and a missing file" $ inTemporaryDirectory \_ -> do
            mkdir "d"
            cp "d" "e" `failsWith` Message.pathFailed "cp" "d" Message.isADirectoryUseCpTree
            cp (literal "nope") "e" `failsWith` Message.pathFailed "cp" "nope" Message.doesNotExist
        , HUnit.testCase "cpTree copies a tree like cp -a, merging into a destination that is there" $ inTemporaryDirectory \_ -> do
            mkdir "s/sub"
            writeFile "s/sub/f" "x"
            writeFile "s/g" "y"
            ln "g" "s/link"
            ln "sub" "s/dirlink"
            ln "nowhere" "s/dangling"
            chmod True True True "s/g"
            cpTree "s" "t"
            readFile "t/sub/f" >>= (@?= "x")
            readFile "t/g" >>= (@?= "y")
            mapM_ (\name -> (Posix.isSymbolicLink <$> Posix.getSymbolicLinkStatus ("t/" <> name)) >>= (@?= True)) ["link", "dirlink", "dangling"]
            (Posix.readSymbolicLink "t/dirlink") >>= (@?= "sub")
            (Posix.readSymbolicLink "t/dangling") >>= (@?= "nowhere")
            ((,) <$> (Posix.modificationTimeHiRes <$> Posix.getFileStatus "s/g") <*> (Posix.modificationTimeHiRes <$> Posix.getFileStatus "t/g")) >>= \(original, copied) -> copied @?= original
            writeFile "s/g" "new"
            writeFile "t/extra" "kept"
            writeFile "t/link" "old"
            cpTree "s" "t"
            readFile "t/g" >>= (@?= "new")
            readFile "t/extra" >>= (@?= "kept")
            readFile "t/sub/f" >>= (@?= "x")
            (Posix.readSymbolicLink "t/link") >>= (@?= "g")
            exists "t/s" >>= (@?= False)
            mkdir "u/g"
            cpTree "s" "u" `failsWith` Message.pathFailed "cpTree" "u/g" Message.differentTypes
            cpTree "s/g" "v" `failsWith` Message.pathFailed "cpTree" "s/g" Message.isNotADirectory
        , HUnit.testCase "mv renames files and directories, and moves into a directory" $ inTemporaryDirectory \_ -> do
            writeFile "a" "one"
            mkdir "d"
            mv "a" "b"
            mv "b" "d"
            readFile "d/b" >>= (@?= "one")
            mv "d" "e"
            exists "e/b" >>= (@?= True)
            exists "d" >>= (@?= False)
            mv (literal "nope") "x" `failsWith` Message.pathFailed "mv" "nope" Message.doesNotExist
            ln "nowhere" "dangling"
            mv "dangling" "e/"
            Posix.readSymbolicLink "e/dangling" >>= (@?= "nowhere")
            mkdir "f/e/kept"
            mv "e" "f" `failsWith` Message.pathFailed "mv" "f/e" Message.isNotEmpty
            exists "e/b" >>= (@?= True)
        , HUnit.testCase "mv to another file system keeps permissions, times and links, and leaves nothing behind" $ betweenFileSystems \there -> do
            mkdir "s/sub"
            mkdir "s/locked"
            writeFile "s/sub/f" "barley"
            writeFile "s/locked/g" "goat"
            writeFile "s/.hidden" ""
            Posix.createLink "s/sub/f" "s/twin"
            ln "sub/f" "s/link"
            ln "nowhere" "s/dangling"
            Posix.createNamedPipe "s/pipe" 0o600
            Posix.setFileMode "s/sub/f" 0o751
            Posix.setFileMode "s/locked" 0o555
            mapM_ (\path -> Posix.setFileTimesHiRes path 1000 2000.5) ["s/sub/f", "s/sub", "s"]
            mv "s/" (literal there)
            Directory.doesPathExist "s" >>= (@?= False)
            Directory.listDirectory there >>= (@?= ["s"])
            let moved = there </> "s"
            readFile (moved </> "sub/f") >>= (@?= "barley")
            readFile (moved </> "locked/g") >>= (@?= "goat")
            Directory.doesFileExist (moved </> ".hidden") >>= (@?= True)
            traverse (Posix.readSymbolicLink . (moved </>)) ["link", "dangling"] >>= (@?= ["sub/f", "nowhere"])
            traverse (fmap Posix.modificationTimeHiRes . Posix.getFileStatus . (moved </>)) ["sub/f", "sub", "."] >>= (@?= [2000.5, 2000.5, 2000.5])
            traverse (fmap (Posix.intersectFileModes 0o777 . Posix.fileMode) . Posix.getFileStatus . (moved </>)) ["sub/f", "locked"] >>= (@?= [0o751, 0o555])
            traverse (fmap Posix.fileID . Posix.getFileStatus . (moved </>)) ["sub/f", "twin"] >>= \inodes -> length (nub inodes) @?= 1
            Posix.isNamedPipe <$> Posix.getFileStatus (moved </> "pipe") >>= (@?= True)
            Posix.setFileMode (moved </> "locked") 0o755
        , HUnit.testCase "mv to another file system replaces a file, a link and an empty directory, and nothing that is full" $ betweenFileSystems \there -> do
            writeFile "a" "new"
            writeFile (there </> "a") "old"
            ln "a" "link"
            mkdir "d/sub"
            mkdir (literal (there </> "d"))
            mv (files ["a", "link", "d"]) (literal there)
            readFile (there </> "a") >>= (@?= "new")
            Posix.readSymbolicLink (there </> "link") >>= (@?= "a")
            Directory.doesDirectoryExist (there </> "d/sub") >>= (@?= True)
            Directory.listDirectory "." >>= (@?= [])
            mkdir "d/mine"
            mv "d" (literal there) `failsWith` Message.pathFailed "mv" (Text.pack (there </> "d")) Message.isNotEmpty
            Directory.listDirectory "d" >>= (@?= ["mine"])
            Directory.listDirectory (there </> "d") >>= (@?= ["sub"])
        , HUnit.testCase "mv to another file system that can't copy all leaves the source, and no copy" $ betweenFileSystems \there -> do
            mkdir "s"
            writeFile "s/a" "barley"
            writeFile "s/unreadable" "goat"
            writeFile "s/z" "wool"
            Posix.setFileMode "s/unreadable" 0
            mv "s" (literal there) `failsWithPrefix` "mv: s: "
            ls "s" >>= (@?= ["s/a", "s/unreadable", "s/z"])
            Directory.listDirectory there >>= (@?= [])
        , HUnit.testCase "rm removes a file and refuses a directory or a missing path" $ inTemporaryDirectory \_ -> do
            writeFile "a" ""
            mkdir "d"
            rm "a"
            exists "a" >>= (@?= False)
            rm "d" `failsWith` Message.pathFailed "rm" "d" Message.isADirectoryUseRmTree
            rm (literal "a") `failsWith` Message.pathFailed "rm" "a" Message.doesNotExist
        , HUnit.testCase "rmdir removes an empty directory and refuses a full one and a file" $ inTemporaryDirectory \_ -> do
            mkdir "d"
            writeFile "f" "x"
            mkdir "full"
            writeFile "full/g" "x"
            rmdir "d"
            exists "d" >>= (@?= False)
            rmdir "f" `failsWith` Message.pathFailed "rmdir" "f" Message.isNotADirectory
            rmdir "full" `failsWithPrefix` "rmdir: full"
            exists "full/g" >>= (@?= True)
        , HUnit.testCase "rmTree removes a directory with its contents and refuses a file" $ inTemporaryDirectory \_ -> do
            mkdir "d/e"
            writeFile "d/e/f" ""
            rmTree "d"
            exists "d" >>= (@?= False)
            writeFile "f" ""
            rmTree "f" `failsWith` Message.pathFailed "rmTree" "f" Message.isNotADirectory
        , HUnit.testCase "find searches below a directory with a predicate" $ inTemporaryDirectory \_ -> do
            mkdir "r/sub/deep"
            mapM_ (\name -> writeFile name "") ["r/a.hs", "r/b.txt", "r/sub/c.hs", "r/sub/deep/d.hs"]
            find "r" (\(Path path) -> ".hs" `isSuffixOf` path) >>= (@?= ["r/a.hs", "r/sub/c.hs", "r/sub/deep/d.hs"])
            find "r" (\(Path path) -> takeFileName path == "sub") >>= (@?= ["r/sub"])
            find "r" (const False) >>= (@?= [])
            find (literal "nope") (const True) `failsWith` Message.pathFailed "ls" "nope" Message.doesNotExist
        , HUnit.testCase "ln makes a symbolic link, and refuses a link that is there" $ inTemporaryDirectory \_ -> do
            writeFile "a" "one"
            ln "a" "b"
            readFile "b" >>= (@?= "one")
            Posix.isSymbolicLink <$> Posix.getSymbolicLinkStatus "b" >>= (@?= True)
            ln "a" "b" `failsWith` Message.pathFailed "ln" "b" Message.alreadyExists
            ln "a" "nope/b" `failsWith` Message.pathFailed "ln" "nope/b" Message.doesNotExist
        , HUnit.testCase "chmod sets the owner's bits and leaves the others" $ inTemporaryDirectory \_ -> do
            writeFile "f" ""
            Posix.setFileMode "f" 0o644
            chmod True True True "f"
            Posix.fileMode <$> Posix.getFileStatus "f" >>= \mode -> mode `Posix.intersectFileModes` 0o777 @?= 0o744
            chmod True False False "f"
            Posix.fileMode <$> Posix.getFileStatus "f" >>= \mode -> mode `Posix.intersectFileModes` 0o777 @?= 0o444
            chmod True True True (literal "nope") `failsWith` Message.pathFailed "chmod" "nope" Message.doesNotExist
        , HUnit.testCase "which finds a program on the path, or says Nothing" $ inTemporaryDirectory \_ -> do
            which "sh" >>= \found -> HUnit.assertBool "sh is on the path" (found /= Nothing)
            which "no-such-program-here" >>= (@?= Nothing)
        , HUnit.testCase "size and modified say what a file is" $ inTemporaryDirectory \_ -> do
            writeFile "f" (replicate 400000 'x')
            size "f" >>= (@?= 400000)
            before <- modified "f"
            Posix.setFileTimes "f" 1000 1000
            after <- modified "f"
            HUnit.assertBool "the time went back" (after < before)
            size (literal "nope") `failsWith` Message.pathFailed "size" "nope" Message.doesNotExist
            modified (literal "nope") `failsWith` Message.pathFailed "modified" "nope" Message.doesNotExist
        , HUnit.testCase "grep finds lines in files and directories, and respects .gitignore" $ inTemporaryDirectory \_ -> do
            mkdir "r/sub"
            writeFile "r/.gitignore" "ignored.txt\n"
            writeFile "r/a.txt" "one\nfoo bar\n"
            writeFile "r/sub/b.txt" "  foo\n"
            writeFile "r/ignored.txt" "foo\n"
            grep "fo+" "r" >>= (@?= [Match (Position "r/a.txt" 2 1) "foo bar", Match (Position "r/sub/b.txt" 1 3) "  foo"])
            grep "fo+" "r/ignored.txt" >>= (@?= [Match (Position "r/ignored.txt" 1 1) "foo"])
            grep "zzz" "r" >>= (@?= [])
            grep "(" "r" `failsWithPrefix` Message.searchFailed "grep" "rg: regex parse error"
        , HUnit.testCase "grep searches the paths that exist and names the missing ones, and fails if all are missing" $ inTemporaryDirectory \_ -> do
            writeFile "a.txt" "foo\n"
            heard <- IORef.newIORef []
            context <- Session.snapshot Session.defaultSession Nothing Nothing (Just Session.Sink{write = \stream bytes -> IORef.modifyIORef' heard (<> [(stream, bytes)]), value = const (pure ()), colours = False, identity = 0})
            let missing path = Message.pathFailed "grep" path Message.doesNotExist
            Session.withContext context (grep "foo" (files ["nope", "a.txt", "gone"])) >>= (@?= [Match (Position "a.txt" 1 1) "foo"])
            IORef.readIORef heard >>= (@?= [(Session.Error, Encoding.encodeUtf8 (missing "nope" <> "\n" <> missing "gone" <> "\n"))])
            grep "foo" (files ["nope", "gone"]) `failsWith` (missing "nope" <> "\n" <> missing "gone")
            replace "foo" "bar" (files ["nope", "a.txt"]) `failsWithPrefix` Message.searchFailed "grep" "rg: nope"
            readFile "a.txt" >>= (@?= "foo\n")
        , HUnit.testCase "grep runs its own ripgrep, not one on the PATH" $ inTemporaryDirectory \directory -> do
            writeFile "a.txt" "foo\n"
            writeFile "rg" "#!/bin/sh\nexit 2\n"
            chmod True True True "rg"
            Exception.bracket (Environment.getEnv "PATH" <* Environment.setEnv "PATH" directory) (Environment.setEnv "PATH") \_ ->
                grep "foo" "a.txt" >>= (@?= [Match (Position "a.txt" 1 1) "foo"])
        , HUnit.testCase "replace rewrites the files that match and gives them, with capture groups" $ inTemporaryDirectory \_ -> do
            mkdir "r"
            writeFile "r/a.txt" (concat (replicate 20000 "alpha 1\nbeta\n"))
            writeFile "r/b.txt" "beta\n"
            replace "(alpha) (\\d)" "$2 $1 $$" "r" >>= (@?= ["r/a.txt"])
            readFile "r/a.txt" >>= (@?= concat (replicate 20000 "1 alpha $\nbeta\n"))
            readFile "r/b.txt" >>= (@?= "beta\n")
            replace "gamma" "x" "r" >>= (@?= [])
        , HUnit.testCase "a pattern with a line's end in it is found and replaced across lines" $ inTemporaryDirectory \_ -> do
            writeFile "a.txt" "one\ntwo\nthree\none\ntwo"
            grep "two\nthree" "a.txt" >>= (@?= ["two", "three"]) . map (.body)
            replace "one\ntwo" "1\n2" "a.txt" >>= (@?= ["a.txt"])
            readFile "a.txt" >>= (@?= "1\n2\nthree\n1\n2")
            replace "2\\nthree\n" "" "a.txt" >>= (@?= ["a.txt"])
            readFile "a.txt" >>= (@?= "1\n1\n2")
        , HUnit.testCase "replace keeps a missing final newline and CRLF line ends" $ inTemporaryDirectory \_ -> do
            mkdir "r"
            ByteString.writeFile "r/a.txt" "foo\r\nbar\r\nfoo"
            replace "foo" "baz" "r" >>= (@?= ["r/a.txt"])
            ByteString.readFile "r/a.txt" >>= (@?= "baz\r\nbar\r\nbaz")
        , HUnit.testCase "grep skips what ripgrep says of a binary file, and still finds the other matches" $ inTemporaryDirectory \_ -> do
            mkdir "r"
            ByteString.writeFile "r/a.bin" "a\0b\nfoo\n"
            writeFile "r/b.txt" "foo\n"
            matches <- grep "foo" "r/*"
            fmap (.location.path) matches @?= ["r/b.txt"]
        , HUnit.testCase "write replaces a file that is not UTF-8" $ inTemporaryDirectory \_ -> do
            ByteString.writeFile "f" "\xff\xfe"
            _ <- write "f" "text\n"
            readFile "f" >>= (@?= "text\n")
        , HUnit.testCase "a pattern expands to the sorted matches: *, ?, [..], [!..] and quoting" $ inTemporaryDirectory \_ -> do
            mapM_ (`writeFile` "") ["b.hs", "a.hs", "c.txt", "d1", "d2", "e", "star*", ".hidden.hs"]
            expand "*.hs" >>= (@?= ["a.hs", "b.hs"])
            expand "?.txt" >>= (@?= ["c.txt"])
            expand "d[12]" >>= (@?= ["d1", "d2"])
            expand "d[!1]" >>= (@?= ["d2"])
            expand "[a-c].*" >>= (@?= ["a.hs", "b.hs", "c.txt"])
            expand "star\\*" >>= (@?= ["star*"])
            expand "." >>= (@?= ["."])
        , HUnit.testCase "braces stand for each alternative, as a shell expands them before it globs, and what they match is sorted together" $ inTemporaryDirectory \_ -> do
            mkdir "d/e"
            mapM_ (`writeFile` "") ["a.hs", "b.md", "c.txt", "x{y}", "{z", "d/e/f.hs", "d/g.md"]
            expand "*.{hs,md}" >>= (@?= ["a.hs", "b.md"])
            expand "{c.txt,a.hs}" >>= (@?= ["a.hs", "c.txt"])
            expand "{a,b}.{hs,md}" >>= (@?= ["a.hs", "a.md", "b.hs", "b.md"])
            expand "{a.hs,{b.md,c.txt}}" >>= (@?= ["a.hs", "b.md", "c.txt"])
            expand "d/{e/*.hs,*.md}" >>= (@?= ["d/e/f.hs", "d/g.md"])
            expand "{*.nope,a.hs}" >>= (@?= ["a.hs"])
            expand "{*.nope,*.never}" `failsWith` Message.pathFailed "glob" "{*.nope,*.never}" Message.matchesNothing
            expand "x{y}" >>= (@?= ["x{y}"])
            expand "{z" >>= (@?= ["{z"])
            expand "\\{z" >>= (@?= ["{z"])
            expand "{a.hs}" >>= (@?= ["{a.hs}"])
        , HUnit.testCase "hidden names are matched only by a component that starts with a dot" $ inTemporaryDirectory \_ -> do
            mkdir ".h/x"
            mkdir "v/.w"
            mapM_ (`writeFile` "") [".a", "b", ".h/x/f", "v/.w/g", "v/h"]
            expand "*" >>= (@?= ["b", "v"])
            expand ".*" >>= (@?= [".a", ".h"])
            expand "*/*" >>= (@?= ["v/h"])
            expand "v/.*" >>= (@?= ["v/.w"])
            expand "**/*" >>= (@?= ["b", "v", "v/h"])
        , HUnit.testCase "** matches any number of directories, and everything below as the last component" $ inTemporaryDirectory \_ -> do
            mkdir "r/sub/deep"
            mapM_ (`writeFile` "") ["r/a.hs", "r/b.txt", "r/sub/c.hs", "r/sub/deep/d.hs"]
            expand "r/**/*.hs" >>= (@?= ["r/a.hs", "r/sub/c.hs", "r/sub/deep/d.hs"])
            expand "**/d.hs" >>= (@?= ["r/sub/deep/d.hs"])
            expand "r/**" >>= (@?= ["r/a.hs", "r/b.txt", "r/sub", "r/sub/c.hs", "r/sub/deep", "r/sub/deep/d.hs"])
        , HUnit.testCase "** does not enter symbolic links to directories" $ inTemporaryDirectory \_ -> do
            mkdir "r/real"
            writeFile "r/real/f" ""
            ln "real" "r/link"
            expand "r/**/f" >>= (@?= ["r/real/f"])
        , HUnit.testCase "a leading ~ is the home directory, and / starts at the root" $ inTemporaryDirectory \directory -> do
            Environment.lookupEnv "HOME" >>= \home -> expand "~" >>= (@?= maybe [] pure home)
            writeFile "f" ""
            expand (fromString (directory </> "f")) >>= (@?= [directory </> "f"])
            expand "/" >>= (@?= ["/"])
            Environment.lookupEnv "HOME" >>= \home -> do
                expand (literal "~/notes[1]") >>= (@?= maybe [] (pure . (<> "/notes[1]")) home)
                expand (literal "~/notes" <> "/x") >>= (@?= maybe [] (pure . (<> "/notes/x")) home)
            expand (literal "./~") >>= (@?= ["./~"])
        , HUnit.testCase "a pattern with a wildcard that matches nothing fails, naming the pattern; a name with none is that path, there or not" $ inTemporaryDirectory \_ -> do
            writeFile "a" ""
            expand "*.nope" `failsWith` Message.pathFailed "glob" "*.nope" Message.matchesNothing
            expand "nope/*" `failsWith` Message.pathFailed "glob" "nope/*" Message.matchesNothing
            expand "missing" >>= (@?= ["missing"])
            rm "missing" `failsWith` Message.pathFailed "rm" "missing" Message.doesNotExist
            expand (literal "missing") >>= (@?= ["missing"])
            expand (files ["x", "y"]) >>= (@?= ["x", "y"])
        , HUnit.testCase "a literal name with a * in it is not a pattern" $ inTemporaryDirectory \_ -> do
            mapM_ (`writeFile` "") ["a*", "ab"]
            rm (literal "a*")
            exists (literal "a*") >>= (@?= False)
            exists "ab" >>= (@?= True)
        , HUnit.testCase "ls, cp, mv, rm, rmTree, chmod and grep work on each match" $ inTemporaryDirectory \_ -> do
            mkdir "d"
            mapM_ (\name -> writeFile name name) ["a.txt", "b.txt", "c.md"]
            ls "*.txt" >>= (@?= ["a.txt", "b.txt"])
            cp "*.txt" "d"
            ls "d" >>= (@?= ["d/a.txt", "d/b.txt"])
            cp "*.txt" "c.md" `failsWith` Message.pathFailed "cp" "c.md" Message.isNotADirectory
            chmod True True True "d/*.txt"
            Posix.fileMode <$> Posix.getFileStatus "d/b.txt" >>= \mode -> mode `Posix.intersectFileModes` 0o700 @?= 0o700
            grep "txt" "d/*.txt" >>= (@?= [Match (Position "d/a.txt" 1 3) "a.txt", Match (Position "d/b.txt" 1 3) "b.txt"])
            replace "txt" "T" "d/*.txt" >>= (@?= ["d/a.txt", "d/b.txt"])
            mv "*.txt" "d"
            exists "a.txt" >>= (@?= False)
            rm "d/*.txt"
            ls "d" >>= (@?= [])
            mkdir "t1" >> mkdir "t2"
            rmTree "t?"
            exists "t1" >>= (@?= False)
            cpTree "d" "e"
            exists "e" >>= (@?= True)
        , HUnit.testCase "find takes each match as a root" $ inTemporaryDirectory \_ -> do
            mkdir "r1" >> mkdir "r2"
            mapM_ (`writeFile` "") ["r1/a", "r2/b"]
            find "r?" (const True) >>= (@?= ["r1/a", "r2/b"])
        , HUnit.testCase "cd takes one match" $ inTemporaryDirectory \directory -> do
            mkdir "only-dir"
            cd "only-*"
            pwd >>= \(Path now) -> Directory.canonicalizePath now >>= \expected -> Directory.canonicalizePath (directory </> "only-dir") >>= (@?= expected)
        , HUnit.testCase "an operation on one file fails when the pattern gives several" $ inTemporaryDirectory \_ -> do
            mapM_ (`writeFile` "x") ["a.txt", "b.txt"]
            mkdir "d1" >> mkdir "d2"
            let several operation = Message.severalPaths operation
            edit "*.txt" [("x", "y")] `failsWith` several "edit" ["a.txt", "b.txt"]
            editAll "*.txt" "x" "y" `failsWith` several "editAll" ["a.txt", "b.txt"]
            view "*.txt" `failsWith` several "view" ["a.txt", "b.txt"]
            size "*.txt" `failsWith` several "size" ["a.txt", "b.txt"]
            modified "*.txt" `failsWith` several "modified" ["a.txt", "b.txt"]
            cd "d?" `failsWith` several "cd" ["d1", "d2"]
            readFile "a.txt" >>= (@?= "x")
        , HUnit.testCase "~, ~/… and ~user/… are the home directory in every path, and Tab keeps the ~" $ inTemporaryDirectory \directory -> do
            Exception.bracket (Environment.lookupEnv "HOME" <* Environment.setEnv "HOME" directory) (maybe (Environment.unsetEnv "HOME") (Environment.setEnv "HOME")) \_ -> do
                mkdir "~/sub"
                _ <- write "~/sub/f" "x"
                _ <- write "~/notes/new/notes.md" "hi"
                readFile (directory </> "notes" </> "new" </> "notes.md") >>= (@?= "hi")
                exists "~/nope" >>= (@?= False)
                expand "~/n*/zzz*" `failsWith` Message.pathFailed "glob" "~/n*/zzz*" Message.matchesNothing
                expand "~/nope" >>= (@?= [directory </> "nope"])
                exists "~/sub/f" >>= (@?= True)
                readFile (directory </> "sub" </> "f") >>= (@?= "x")
                cd "~/sub"
                pwd >>= (@?= Path (directory </> "sub"))
                cd "~"
                pwd >>= (@?= Path directory)
                expand "~/s*/f" >>= (@?= [directory </> "sub" </> "f"])
                expand "~/" >>= (@?= [directory])
                fmap (\(Completion text _ _ _) -> text) <$> complete (Proxy @Path) "~/s" >>= (@?= ["~/sub/"])
                fmap (\(Completion text _ _ _) -> text) <$> complete (Proxy @Glob) "~/s" >>= (@?= ["~/sub/"])
                root <- User.homeDirectory <$> User.getUserEntryForName "root"
                expand "~root" >>= (@?= [root])
                exists "~root/" >>= (@?= True)
        , HUnit.testCase "a Glob completes as a file name" $ inTemporaryDirectory \_ -> do
            mkdir "dir"
            fmap (\(Completion text done _ _) -> (text, done)) <$> complete (Proxy @Glob) "d" >>= (@?= [("dir/", False)])
        , HUnit.testCase "a Glob with a pattern completes to what the pattern followed by anything matches" $ inTemporaryDirectory \_ -> do
            mkdir "src/alpha"
            mkdir "src/beta"
            writeFile "src/alpha/main.hs" ""
            writeFile "src/alpha/man.txt" ""
            writeFile "src/beta/main.hs" ""
            writeFile "src/.hidden" ""
            let completions partial = fmap (\(Completion text done _ _) -> (text, done)) <$> complete (Proxy @Glob) partial
            completions "src/*/ma" >>= (@?= [("src/*/main.hs", True), ("src/alpha/man.txt", True)])
            completions "src/*/*.h" >>= (@?= [("src/*/*.hs", True)])
            completions "s*" >>= (@?= [("src/", False)])
            completions "src/*" >>= (@?= [("src/alpha/", False), ("src/beta/", False)])
            completions "src/.*" >>= (@?= [("src/.hidden", True)])
            completions "src/*/zz" >>= (@?= [])
            completions "src/*/MAN" >>= (@?= [("src/alpha/man.txt", True)])
        , HUnit.testCase "a Glob completes to the longest pattern that matches the same files" $ inTemporaryDirectory \_ -> do
            mapM_ (\name -> writeFile name "") ["a.ogg", "b.ogg"]
            let completions partial = fmap (\(Completion text done _ _) -> (text, done)) <$> complete (Proxy @Glob) partial
            completions "*." >>= (@?= [("*.ogg", True)])
            completions "*.o" >>= (@?= [("*.ogg", True)])
            completions "*" >>= (@?= [("*.ogg", True)])
            mapM_ (\name -> writeFile name "") ["c.flac", "d.flac", "e.txt"]
            completions "*" >>= (@?= [("*.flac", True), ("*.ogg", True), ("*.txt", True)])
            writeFile "f.ogg" ""
            completions "*" >>= (@?= [("*.ogg", True), ("*.flac", True), ("*.txt", True)])
            completions "*.f" >>= (@?= [("*.flac", True)])
        , HUnit.testCase "paths complete directories first and then by name, as a listing orders them, each with its kind" $ inTemporaryDirectory \_ -> do
            writeFile "a" ""
            mkdir "b"
            writeFile "c" ""
            mkdir "d"
            let completions proxy partial = fmap (\(Completion text _ _ kind) -> (text, kind)) <$> complete proxy partial
            completions (Proxy @Path) "" >>= (@?= [("b/", Just Directory), ("d/", Just Directory), ("a", Just Regular), ("c", Just Regular)])
            completions (Proxy @Glob) "" >>= (@?= [("b/", Just Directory), ("d/", Just Directory), ("a", Just Regular), ("c", Just Regular)])
            completions (Proxy @Glob) "*" >>= (@?= [("b/", Just Directory), ("d/", Just Directory), ("a", Just Regular), ("c", Just Regular)])
        , HUnit.testCase "a Path completes as a file name" $ inTemporaryDirectory \_ -> do
            mkdir "dir"
            writeFile "dog" ""
            writeFile ".hidden" ""
            fmap (\(Completion text done _ _) -> (text, done)) <$> complete (Proxy @Path) "d" >>= (@?= [("dir/", False), ("dog", True)])
            fmap (\(Completion text done _ _) -> (text, done)) <$> complete (Proxy @Path) "." >>= (@?= [("./", False), ("../", False), (".hidden", True)])
            fmap (\(Completion text done _ _) -> (text, done)) <$> complete (Proxy @Path) "dir/." >>= (@?= [("dir/./", False), ("dir/../", False)])
        , HUnit.testCase "paths complete in any case, those with the typed one first" $ inTemporaryDirectory \_ -> do
            mkdir "DOCUMENTS/Inner"
            mkdir "documents"
            writeFile "docket" ""
            let completions partial = fmap (\(Completion text _ _ _) -> text) <$> complete (Proxy @Path) partial
            completions "doc" >>= (@?= ["documents/", "docket", "DOCUMENTS/"])
            completions "DOC" >>= (@?= ["DOCUMENTS/", "documents/", "docket"])
            completions "DOCUMENTS/in" >>= (@?= ["DOCUMENTS/Inner/"])
        , HUnit.testCase "write, view, edit and editAll" $ inTemporaryDirectory \_ -> do
            show <$> write "notes/a.txt" "one\ntwo\nthree\n" >>= (@?= "notes/a.txt: +3 -0")
            show . (.hunks) <$> write "notes/b.txt" "one\ntwo\nthree\n" >>= (@?= "@@ -0,0 +1,3 @@\n+one\n+two\n+three")
            view "notes/a.txt" >>= (@?= Display.Plain "     1→one\n     2→two\n     3→three\n")
            viewRange "notes/a.txt" 2 2 >>= (@?= "     2→two\n")
            viewRange "notes/a.txt" 0 2 `failsWith` Message.pathFailed "viewRange" "notes/a.txt" (Message.lineRangeInvalid "0" "2")
            show <$> edit "notes/a.txt" [("two", "2")] >>= (@?= "notes/a.txt: +1 -1\n@@ -1,3 +1,3 @@\n one\n-two\n+2\n three")
            edit "notes/a.txt" [("one", "1"), ("zzz", "y")] `failsWith` Message.pathFailed "edit" "notes/a.txt" (Message.oldTextAbsent "zzz")
            view "notes/a.txt" >>= (@?= Display.Plain "     1→one\n     2→2\n     3→three\n")
            _ <- edit "notes/a.txt" [("one", "1"), ("1\n2", "12")]
            view "notes/a.txt" >>= (@?= Display.Plain "     1→12\n     2→three\n")
            _ <- write "notes/a.txt" "x\nx\n"
            edit "notes/a.txt" [("x", "y")] `failsWith` Message.pathFailed "edit" "notes/a.txt" (Message.oldTextRepeated "x" "2")
            _ <- editAll "notes/a.txt" "x" "y"
            view "notes/a.txt" >>= (@?= Display.Plain "     1→y\n     2→y\n")
            view (literal "nope") `failsWith` Message.pathFailed "view" "nope" Message.doesNotExist
            ByteString.writeFile "binary" (ByteString.pack [255])
            view "binary" `failsWithPrefix` Message.pathFailed "view" "binary" ""
        , HUnit.testCase "view gives a picture as one, by its bytes and not its name" $ inTemporaryDirectory \_ -> do
            ByteString.writeFile "cat.txt" "\x89PNG\r\n\x1a\n\0\0\0\rIHDR\0\0\0\1\0\0\0\1"
            view "cat.txt" >>= (@?= Display.Picture "image/png" "iVBORw0KGgoAAAANSUhEUgAAAAEAAAAB")
        , HUnit.testCase "a 400 KB file is edited in the middle with a small diff" $ inTemporaryDirectory \_ -> do
            writeFile "big.txt" (Text.unpack (Text.unlines [Text.pack ("line " <> show n <> " " <> replicate 30 'x') | n <- [1 .. 10000 :: Int]]))
            change <- edit "big.txt" [("line 5000 ", "LINE 5000 ")]
            length (lines (show change.hunks)) @?= 1 + 3 + 2 + 3
        , HUnit.testCase "Glob composes with <> as pattern text, escaping literals and joining files" $ inTemporaryDirectory \_ -> do
            mkdir "src"
            writeFile "src/a.hs" ""
            writeFile "src/b.hs" ""
            writeFile "src/c.txt" ""
            expand (("src/" :: Glob) <> "*.hs") >>= (@?= ["src/a.hs", "src/b.hs"])
            expand ((("src" :: Glob) <> "/") <> "*.hs") >>= (@?= ["src/a.hs", "src/b.hs"])
            expand (("src" :: Glob) <> ("/" <> "*.hs")) >>= (@?= ["src/a.hs", "src/b.hs"])
            mkdir (literal "dir[1]")
            writeFile "dir[1]/x.hs" ""
            mkdir "dir1"
            writeFile "dir1/y.hs" ""
            expand (literal "dir[1]/" <> "*.hs") >>= (@?= ["dir[1]/x.hs"])
            expand (literal "dir[1]" <> literal "/x.hs") >>= (@?= ["dir[1]/x.hs"])
            mkdir (literal "~lit")
            writeFile "~lit/z.hs" ""
            expand (literal "~lit/" <> "*.hs") >>= (@?= ["~lit/z.hs"])
            expand (files ["a", "b"] <> files ["c"]) >>= (@?= ["a", "b", "c"])
            expand (files ["a"] <> literal "b") >>= (@?= ["a", "b"])
        ]
