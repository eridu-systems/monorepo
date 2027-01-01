{-# LANGUAGE Trustworthy #-}

-- | The words of replumb's failures, as the code that sees them or the person who reads them is told: the one place to rewrite them.
module Replumb.Message where

import Data.Text (Text)
import Data.Text qualified as Text

-- | A name that is no module, value or type of the session's scope.
nothingToUnscope :: Text -> Text
nothingToUnscope name = "can't unscope: '" <> name <> "' is no module, value or type in scope"

-- | A statement that was cancelled.
interrupted :: Text
interrupted = "interrupted"

-- | A statement that was stopped as it took so many bytes, half of the memory that was left.
exhausting :: Integer -> Text
exhausting bytes = "stopped, as it had taken half of the memory that was left: " <> Text.show (round (fromIntegral bytes / 1e9 :: Double) :: Int) <> " GB"

-- | A statement that ended after the scope was loaded again, which drops what it bound.
scopeReplaced :: Text
scopeReplaced = "the scope was loaded again while it ran: what it bound is dropped"

-- | A name that several things in scope have, which a quoted name or a qualified one tells apart.
ambiguousName :: Text -> [Text] -> Text
ambiguousName name candidates = name <> " is ambiguous: " <> Text.intercalate ", " candidates <> "; qualify it by its module"

-- | A name that is something else than a module, where one was asked for: @map is a value, not a module@.
notAModule :: Text -> [Text] -> Text
notAModule name kinds = name <> " is " <> Text.intercalate " and " kinds <> ", not a module"

-- | A name that GHC resolves but knows nothing of.
nothingKnown :: Text -> Text
nothingKnown name = "nothing is known of " <> name

-- | A name that the module it is qualified with doesn't export.
notExported :: Text -> Text -> Text
notExported module_ name = module_ <> " doesn't export " <> name <> " (exportsOf \"" <> module_ <> "\" lists what it does; hoogle \"" <> name <> "\" finds the name)"

-- | A name qualified with what is no module.
noSuchModule :: Text -> Text -> Text
noSuchModule module_ name = module_ <> "." <> name <> " is not in scope, and there is no module " <> module_

-- | A value of a type that has no way to be shown.
notShown :: Text -> Text
notShown type_ = type_ <> ": can't be shown"

-- | A name that was bound, and the qualified name of the import that it meant.
nowHides :: Text -> Text -> Text
nowHides name qualified = name <> " now hides " <> qualified <> ", which still works by that name"

-- | Which item of a block failed, the line it starts at, its source, and why.
itemFailed :: Text -> Text -> Text -> Text -> Text
itemFailed item line source inner =
    "item " <> item <> " (line " <> line <> ") failed:\n" <> source <> "\n" <> inner

-- | A quotation of that name, opened at that place, ended at a closing bracket that was meant as its text.
quotationEndedEarly :: Text -> Text -> Text
quotationEndedEarly name place = "this |] ended the [" <> name <> "|…|] opened at " <> place <> ", and nothing ran: write a |] inside a quotation as |\\]"

-- | Commands.
commandDidNotStart :: Text -> Text
commandDidNotStart why = "command didn't start: " <> why

-- | A command that wants a terminal, and the host has none to give.
noTerminal :: Text
noTerminal = "no terminal to run the command on"

-- | A command run on a terminal that ended with a failure: its exit code, which is negative if a signal ended it, as the signal's number.
commandFailed :: Int -> Text
commandFailed code = "exit code " <> Text.pack (show code)

-- | A command's executable that isn't there.
noExecutable :: Text -> Text
noExecutable executable = "no such executable '" <> executable <> "'"

-- | A command whose output can't be read.
outputNotPiped :: Text
outputNotPiped = "its output wasn't piped"

-- | @nix build@ failed, with what it said.
nixBuildFailed :: Text -> Text
nixBuildFailed stderr = "nix build failed:\n" <> stderr

-- | File operations: the operation's name, the path, and how it went wrong.
pathFailed :: Text -> Text -> Text -> Text
pathFailed operation path reason = operation <> ": " <> path <> ": " <> reason

-- | A path that isn't there.
doesNotExist :: Text
doesNotExist = "does not exist"

-- | A path that is already there.
alreadyExists :: Text
alreadyExists = "already exists"

-- | A path that can't be used.
permissionDenied :: Text
permissionDenied = "permission denied"

-- | A path that should be a directory.
isNotADirectory :: Text
isNotADirectory = "is not a directory"

-- | A path that should be made a directory, which is a file.
existsAndIsNotADirectory :: Text
existsAndIsNotADirectory = "exists and is not a directory"

-- | A file where the copy has a directory, or the reverse.
differentTypes :: Text
differentTypes = "is a file or link where a directory is wanted, or the reverse"

-- | A directory that something would be moved over.
isNotEmpty :: Text
isNotEmpty = "is a directory that isn't empty"

-- | A path moved to another that is the same file.
isTheSameAs :: Text -> Text
isTheSameAs path = "is the same file as " <> path

-- | A path that was copied in order to move it, and then couldn't all be removed.
copiedButNotRemoved :: Text -> Text -> Text
copiedButNotRemoved path reason = "was copied to " <> path <> ", but not all of it could be removed: " <> reason

-- | A directory given to @cp@.
isADirectoryUseCpTree :: Text
isADirectoryUseCpTree = "is a directory; cpTree copies directories"

-- | A directory given to @rm@.
isADirectoryUseRmTree :: Text
isADirectoryUseRmTree = "is a directory; rmTree removes directories"

-- | A search that failed, with what ripgrep said.
searchFailed :: Text -> Text -> Text
searchFailed operation output = operation <> ": " <> Text.strip output

-- | Scopes.
noScopeToExit :: Text
noScopeToExit = "exit: no scope to leave"

-- | @nix print-dev-env@ failed, with what it said.
nixDevelopFailed :: Text -> Text
nixDevelopFailed stderr = "nix print-dev-env failed:\n" <> stderr

-- | Git: what it said on stderr.
gitFailed :: Text -> Text
gitFailed stderr = "git: " <> Text.strip stderr

-- | Git: it exited with a code, after saying what was wrong itself.
gitExited :: Int -> Text
gitExited code = "git exited with " <> Text.pack (show code)

-- | Code with interpolated values: the type, and the module of it that the receiver lacks.
typeUnavailable :: Text -> Text -> Text
typeUnavailable typeName module_ = "type " <> typeName <> " isn't available here: no module " <> module_

-- | A file that isn't text.
isNotUTF8 :: Text
isNotUTF8 = "is not UTF-8 text"

-- | A range of lines that is empty or starts before the first.
lineRangeInvalid :: Text -> Text -> Text
lineRangeInvalid from to = "the line range " <> from <> "-" <> to <> " is empty or starts before line 1"

-- | The text to replace isn't in the file.
oldTextAbsent :: Text -> Text
oldTextAbsent old = beginning old <> " does not occur"

-- | The text to replace is in the file more than once.
oldTextRepeated :: Text -> Text -> Text
oldTextRepeated old count = beginning old <> " occurs " <> count <> " times; add context to make it unique, or use editAll"

-- | The first line of a text that says something, quoted.
beginning :: Text -> Text
beginning text = "\"" <> (if Text.length line > 60 then Text.take 60 line <> "…" else line) <> "\""
  where
    line = Text.strip (Text.takeWhile (/= '\n') (Text.stripStart text))

-- | A pattern that finds no path.
matchesNothing :: Text
matchesNothing = "matches nothing"

-- | An operation on one file whose pattern gave several.
severalPaths :: Text -> [Text] -> Text
severalPaths operation paths = operation <> ": expected one path, the pattern matches " <> Text.pack (show (length paths)) <> ": " <> Text.intercalate ", " paths

-- | A GHCi command that this REPL has, used wrongly: how it is written.
commandUsage :: Text -> Text
commandUsage usage = "usage: " <> usage

-- | A command that GHCi has and this REPL doesn't, and why.
commandAbsent :: Text -> Text -> Text
commandAbsent name reason = ":" <> name <> " isn't in this REPL: " <> reason

-- | A command that isn't GHCi's either, with the commands that the REPL has.
commandUnknown :: Text -> [Text] -> Text
commandUnknown name known = ":" <> name <> " is not a command of this REPL, which has " <> Text.intercalate ", " (map (":" <>) known)

-- | The GHCi commands that the REPL leaves out, by their names, each group with the reason.
absentCommands :: [([Text], Text)]
absentCommands =
    [ (["add", "unadd", "e", "edit"], "files are loaded as modules by :load, all of them or none: there is nothing to add, unadd or edit")
    , (["main", "run"], "no program is loaded; call its function as a statement")
    , (["break", "step", "steplocal", "stepmodule", "trace", "continue", "abandon", "back", "forward", "delete", "history", "force", "print", "sprint", "list"], "the REPL has no debugger; Debug.Trace prints from inside a function")
    , (["q", "quit"], "the REPL belongs to its host and ends when the host ends it")
    , (["cd", "!"], "cd and [sh|…|] are functions of the REPL: use them as statements")
    , (["def", "undef", "cmd"], "commands aren't user-defined; define a function")
    , (["type-at", "loc-at", "uses", "complete", "ctags", "etags", "where"], "it asks of loaded modules or serves an editor; typeOf, locationOf and docOf answer for what the session sees")
    , (["seti", "showi"], "the session has one set of flags, those of its statements: use :set and :show")
    ]

-- | Language extensions that GHC doesn't know.
unknownFlags :: [Text] -> Text
unknownFlags flags = "unknown flags: " <> Text.unwords flags
