-- | Tests of the quotations through their real entry points, statements and an RC file.
module RewriteSpec (tests) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import GHC qualified
import GHC.Types.Name.Occurrence qualified as GHC (mkVarOcc)
import GHC.Types.Name.Reader qualified as GHC (RdrName (Orig))
import GHC.Unit.Types qualified as GHC (stringToUnit)
import GHC.Utils.Outputable qualified as GHC (ppr, showSDocUnsafe)
import Replumb.Internal.Rewrite qualified as Rewrite
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Support
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.FilePath ((</>))
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

refusal :: Loaded IO -> Text.Text -> IO Text.Text
refusal Loaded{repl} statement =
    statementIn repl uninterrupted statement >>= \case
        Left failure -> pure (REPLFailure.render failure)
        Right result -> HUnit.assertFailure ("ran: " <> show result)

-- | The tests of the rewrite.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "the syntax passes"
        [ Tasty.testGroup
            "quotations"
            [ HUnit.testCase "[text|…|] puts values in through ToText, and takes any expression" do
                withLoaded rc \Loaded{repl} -> do
                    _ <- exec repl "let who = (\"you\" :: String)"
                    showing repl "[text|hi #{who}, #{beast + 1} and #{Text.length \"{}\"}, ${x} $HOME $(pwd) $|]" >>= (@?= Just "hi you, 667 and 2, ${x} $HOME $(pwd) $")
            , HUnit.testCase "[text|…|] is whatever a string literal is: a Text, a String, or a type of IsString" do
                withLoaded ("import Data.String qualified" : rc <> ["newtype Name = Name String deriving (Show)", "instance Data.String.IsString Name where fromString = Name . reverse"]) \Loaded{repl} -> do
                    showing repl "(Text.length [text|ab #{beast}|], [text|ab|] :: String, [text|ab|] :: Name)" >>= (@?= Just "(6,\"ab\",Name \"ba\")")
            , HUnit.testCase "a field is taken with a dot, and a block is dedented" do
                withLoaded
                    ( rc
                        <> [ "data Person = Person {name :: Text.Text}"
                           , "greeting :: Person -> Text.Text"
                           , "greeting person = [text|"
                           , "    Dear #{person.name},"
                           , "      bye"
                           , "    |]"
                           ]
                    )
                    \Loaded{repl} -> showing repl "greeting (Person \"Ada\")" >>= (@?= Just "Dear Ada,\n  bye\n")
            , HUnit.testCase "[text|…|] keeps the indentation of text that starts on the line of its opening, so that an edit's old text can be indented" do
                withLoaded rc \Loaded{repl} -> do
                    showing repl "[text|    old\n      text|]" >>= (@?= Just "    old\n      text")
                    showing repl "[text|\n    old\n      text\n|]" >>= (@?= Just "old\n  text\n")
            , HUnit.testCase "a |\\] in [text|…|] is a |] that doesn't end it, so that a text may hold an example of itself" do
                withLoaded rc \Loaded{repl} -> do
                    showing repl "[text|send [text|x|\\] and |\\\\] too|]" >>= (@?= Just "send [text|x|] and |\\] too")
            , HUnit.testCase "a quotation's text is kept as written, spaces before a closing parenthesis and the indentation of a line that holds only one included" do
                withLoaded rc \Loaded{repl} -> do
                    showing repl "[text|\n    foo (\n      bar\n    )\n|]" >>= (@?= Just "foo (\n  bar\n)\n")
                    showing repl "[text|\n    foo (\n      bar\n      )\n|]" >>= (@?= Just "foo (\n  bar\n  )\n")
                    showing repl "[text|foo (\n    bar\n  )|]" >>= (@?= Just "foo (\n    bar\n  )")
                    showing repl "[text|a   ) b|]" >>= (@?= Just "a   ) b")
                    showing repl "Prelude.length ([raw|a   ) b|] :: String)" >>= (@?= Just "7")

                    showing repl "(.stdout) <$> [sh|printf '%s' 'a   ) b'|]" >>= (@?= Just "a   ) b")
            , HUnit.testCase "[text|…|] that closes on a line of its own ends with a line break, and closed after its last word it doesn't" do
                withLoaded rc \Loaded{repl} -> do
                    showing repl "[text|\n    foo\n|]" >>= (@?= Just "foo\n")
                    showing repl "[text|\n    foo|]" >>= (@?= Just "foo")
                    showing repl "[text|\n    foo\n|] <> \"bar\"" >>= (@?= Just "foo\nbar")
            , HUnit.testCase "[sh|…|] runs its text with sh -c, and each interpolation is one word, single-quoted" do
                withLoaded rc \Loaded{repl} -> do
                    _ <- exec repl "let target = (\"a b'c $HOME *\" :: Text.Text)"
                    showing repl "(.stdout) <$> [sh|cd / && printf '<%s>' x #{target} | cat; echo \"$(printf '[%s]' #{target})\"|]" >>= (@?= Just "<x><a b'c $HOME *>[a b'c $HOME *]\n")
            , HUnit.testCase "an interpolation inside quotes of [sh|…|] is its value as it is, whatever it holds" do
                withLoaded rc \Loaded{repl} -> do
                    _ <- exec repl "let target = (\"a b'c \\\"$HOME\\\" `id` *\" :: Text.Text)"
                    showing repl "(.stdout) <$> [sh|printf '<%s>' \"x #{target} y\" 'x #{target} y'|]" >>= (@?= Just "<x a b'c \"$HOME\" `id` * y><x a b'c \"$HOME\" `id` * y>")
            , HUnit.testCase "a block of [sh|…|] is a script, dedented, so that a here-document's end is found" do
                withLoaded
                    ( rc
                        <> [ "script :: IO CommandResult"
                           , "script = [sh|"
                           , "    cat <<EOF"
                           , "    hi"
                           , "    EOF"
                           , "    echo done"
                           , "    |]"
                           ]
                    )
                    \Loaded{repl} -> showing repl "(.stdout) <$> script" >>= (@?= Just "hi\ndone\n")
            , HUnit.testCase "a #{…} in a here-document with a quoted delimiter reaches the shell as written" do
                withLoaded rc \Loaded{repl} -> do
                    showing repl "(.stdout) <$> [sh|a=x:y; echo ${a%%:*} \"${a#*:}\" ${unset:-${a}}|]" >>= (@?= Just "x y x:y\n")
                    showing repl "(.stdout) <$> [sh|echo before; echo ${unset}/; echo after|]" >>= (@?= Just "before\n")
                    showing repl "(.stdout) <$> [sh|cat <<'EOF'\necho ${HOME} #{home}\nEOF|]" >>= (@?= Just "echo ${HOME} #{home}\n")
            , HUnit.testCase "a whole quotation in the text of another is its text, and the outer one goes on" do
                withLoaded rc \Loaded{repl} -> do
                    showing repl "[raw|a [sh|x|] b [sh|y #{z}|] c|]" >>= (@?= Just "a [sh|x|] b [sh|y #{z}|] c")
                    showing repl "before = 1 :: Int\n[text|#{before + 1} [sh|ls\n|] now|]" >>= (@?= Just "2 [sh|ls\n|] now")
            , HUnit.testCase "[sh|…|] is a Command where one is wanted" do
                withLoaded rc \Loaded{repl} -> do
                    showing repl "(.stdout) <$> capture [sh|printf hi|]" >>= (@?= Just "hi")
                    showing repl "stream [sh|exit 4|] (\\_ -> pure ())" >>= (@?= Just "ExitFailure 4")
            , HUnit.testCase "[raw|…|] is a script, with nothing interpolated, where a Command is wanted" do
                withLoaded rc \Loaded{repl} -> showing repl "(.stdout) <$> capture [raw|x=hi; printf \"${x}\"|]" >>= (@?= Just "hi")
            , HUnit.testCase "a bare [sh|…|] statement runs as an action, and an expression of any Num is still a value" do
                withLoaded rc \Loaded{repl} -> do
                    showing repl "[sh|printf hi|]" >>= \shown -> HUnit.assertBool (show shown) (maybe False ("hi" `Text.isInfixOf`) shown)
                    showing repl "21 * 2" >>= (@?= Just "42")
            , HUnit.testCase "~ and globs are the shell's" do
                home <- Environment.getEnv "HOME"
                withLoaded rc \Loaded{repl, directory} -> do
                    let here = directory </> "glob"
                    Directory.createDirectoryIfMissing True here
                    mapM_ (\name -> writeFile (here </> name) "") ["b.txt", "a.txt", "c.md"]
                    path <- Environment.getEnv "PATH"
                    session <- REPL.newSession repl here (Map.fromList [("PATH", path), ("HOME", home)])
                    showing session "(.stdout) <$> [sh|printf '<%s>' *.txt ~|]" >>= (@?= Just (Text.pack ("<a.txt><b.txt><" <> home <> ">")))
            , HUnit.testCase "the modules that original names point into are the session's own, whichever unit the quotation was expanded in" $ withREPL \repl _ -> do
                let command = GHC.mkModuleName "Replumb.Command"
                    foreign' = GHC.mkModule (GHC.stringToUnit "replumb-0.1.0.0-another-unit") command
                    unitOf = \case
                        GHC.Orig m _ -> Just (GHC.moduleUnit m)
                        _ -> Nothing
                own <- REPL.onSession repl (GHC.lookupModule command Nothing)
                moved <- REPL.onSession repl (Rewrite.rescope (GHC.Orig foreign' (GHC.mkVarOcc "capture")))
                absent <- REPL.onSession repl (Rewrite.rescope (GHC.Orig (GHC.mkModule (GHC.stringToUnit "nobody-1") (GHC.mkModuleName "No.Such.Module")) (GHC.mkVarOcc "x")))
                let shownUnit = either (const "failed") (maybe "none" (GHC.showSDocUnsafe . GHC.ppr) . unitOf)
                    expectedOwn = either (const "failed") (GHC.showSDocUnsafe . GHC.ppr . GHC.moduleUnit) own
                (shownUnit moved, shownUnit absent) @?= (expectedOwn, "nobody-1")
            , HUnit.testCase "a name that is bound nowhere is GHC's to refuse" do
                withLoaded rc \loaded -> do
                    plain <- refusal loaded "[text|hello #{nobody}|]"
                    HUnit.assertBool (Text.unpack plain) ("nobody" `Text.isInfixOf` plain)
            , HUnit.testCase "a quotation that isn't one is refused, saying why" do
                withLoaded rc \loaded -> do
                    unclosed <- refusal loaded "[text|hello #{beast|]"
                    HUnit.assertBool (Text.unpack unclosed) ("never closed" `Text.isInfixOf` unclosed)
                    HUnit.assertBool (Text.unpack unclosed) ("1:13" `Text.isInfixOf` unclosed)
                    quoted <- refusal loaded "[sh|echo \"`cat #{beast}`\"|]"
                    HUnit.assertBool (Text.unpack quoted) ("write $(…) for backquotes" `Text.isInfixOf` quoted)
                    HUnit.assertBool (Text.unpack quoted) ("1:18" `Text.isInfixOf` quoted)
            ]
        ]
