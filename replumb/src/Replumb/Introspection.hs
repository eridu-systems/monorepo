{-# LANGUAGE Trustworthy #-}

-- | What a statement asks of the REPL that runs it, in IO. These are the types, kinds, instances, locations, exports and documentation of what it sees, one question each, as GHCi's @:type@, @:kind@, @:info@ and @:browse@ ask them. A host whose statements run in a monad of its own has these in that monad; this is for the REPL of an IO host, whose statements have no other way to reach it. A call outside a statement asks the REPL that ran the last. A failure is thrown. What a function takes where a name, an expression or a type is wanted is a string literal or a quoted name: @'map@ is a value's, @''Maybe@ a type's.
module Replumb.Introspection (
    typeOf,
    defaultedTypeOf,
    kindOf,
    instancesOf,
    locationOf,
    exportsOf,
    modulesUnder,
    bindings,
    imports,
    unscope,
    enable,
    disable,
    load,
    reload,
    hoogle,
    docOf,
    docOfEveryInstance,
    currentInput,
    runInput,
) where

import Control.Exception qualified as Exception
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.IO.Class qualified as MonadIO
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import GHC.LanguageExtensions.Type (Extension)
import Replumb.Display (Display (Plain))
import Replumb.Documentation (Documentation, Location)
import Replumb.Files qualified as Files
import Replumb.Haskell (Argument (..), Expression, Name, TypeExpression)
import Replumb.Internal.REPL.Bridge qualified as Bridge
import Replumb.Match (Match)
import Replumb.REPL (Asking (..), Introspection (..))
import Replumb.REPL.Failure (REPLFailure)
import Replumb.REPL.Statement (ExecResult (..))

asked :: (MonadIO m) => (Introspection -> query -> IO (Either REPLFailure response)) -> query -> m response
asked field query = MonadIO.liftIO (Bridge.introduced >>= \introspection -> field introspection query >>= either Exception.throwIO pure)

-- | The type of an expression.
typeOf :: (MonadIO m, Argument Expression source) => source -> m TypeExpression
typeOf = asked (.typeOf) . argument

-- | The type of an expression with its type variables defaulted as the prompt defaults them: @defaultedTypeOf "1"@ is @Integer@, where @typeOf "1"@ is @Num a => a@. As GHCi's @:type +d@.
defaultedTypeOf :: (MonadIO m, Argument Expression source) => source -> m TypeExpression
defaultedTypeOf = asked (.defaultedTypeOf) . argument

-- | The kind of a type constructor, as GHCi's @:kind@: @kindOf ''Maybe@ is @* -> *@.
kindOf :: (MonadIO m, Argument TypeExpression source) => source -> m TypeExpression
kindOf = asked (.kindOf) . argument

-- | The instances that the session knows of a class or for a type, as their types.
instancesOf :: (MonadIO m, Argument TypeExpression source) => source -> m [TypeExpression]
instancesOf = asked (.instancesOf) . argument

-- | The module that defines a name, and the class or type that it is a method, field or constructor of. A module is in its parent module, and a top-level module is nowhere. Of a name that several things have, defined in different modules, it is ambiguous.
locationOf :: (MonadIO m, Argument Name source) => source -> m (Maybe Location)
locationOf = asked (.locationOf) . argument

-- | What a module exports, in the order of its export list. A name that isn't a module is refused.
exportsOf :: (MonadIO m, Argument Name source) => source -> m [Name]
exportsOf = asked (.exportsOf) . argument

-- | The modules the session can see below a module name, imported or not, from its packages: @modulesUnder "Data"@ lists @Data.Char@ and the rest. A name that isn't a module or a prefix of modules is refused.
modulesUnder :: (MonadIO m, Argument Name source) => source -> m [Name]
modulesUnder = asked (.modulesUnder) . argument

-- | What the session has bound or declared.
bindings :: (MonadIO m) => m [Name]
bindings = asked (const . (.bindings)) ()

-- | The modules that the session's scope imports.
imports :: (MonadIO m) => m [Name]
imports = asked (const . (.imports)) ()

-- | Takes a module, a value or a type out of the session's scope, as GHCi's @:module -M@ does for a module: a quoted name or a 'Name' fixes its namespace, a string is any that has it. A value is taken out of the interpreter's loaded values too, without a promise that its memory is freed; a type goes with its constructors. What an import brings is in scope again by the import. As a statement it is recorded, and a restart does it again in its order.
unscope :: (MonadIO m, Argument Name source) => source -> m ()
unscope = asked (.unscope) . argument

-- | Turns a language extension on for the statements and declarations that follow, with those it implies, as @:set -XLambdaCase@ does: @enable LambdaCase@ with the constructor from @GHC.LanguageExtensions.Type@. As a statement it is recorded, and a restart does it again in its order.
enable :: (MonadIO m) => Extension -> m ()
enable = asked (.enable)

-- | Turns a language extension off, as @:unset -XLambdaCase@ does.
disable :: (MonadIO m) => Extension -> m ()
disable = asked (.disable)

-- | Compiles the file to optimised machine code as a module of the session and imports it into the scope, as GHCi's @:load@ does, to try a module before it goes into the RC or to use a repo's own: @load "src/Foo.hs"@, after which @Foo@'s exports are in scope. The modules it imports are found next to it, and loaded modules import one another. Loading a file again replaces its module (see 'reload'). A file that doesn't compile fails with GHC's messages, and the scope stays as it was. As a statement it is recorded, and a restart loads the file again as it is then. A statement that is a module (@module Render where …@) is loaded the same way, without a file. A module sees what it imports, not what the session has bound.
load :: (MonadIO m) => Files.Glob -> m ()
load glob = Files.only "load" glob >>= \(Files.Path path) -> asked (.load) path

-- | Compiles every file that 'load' has loaded again, as they are now, as GHCi's @:reload@ does.
reload :: (MonadIO m) => m ()
reload = asked (const . (.reload)) ()

-- | The names of every module that the session can see, imported or not, that the query finds, best first, each with its type, or for a type or class its declaration. A type (@"a -> [a] -> Bool"@) finds the names whose types it is an instance of, up to the renaming of variables and the order of arguments, an exact match before one that instantiates variables before one with the arguments reordered; anything else (@"lookup"@) is part of a name. A list of matches is shown as a table.
hoogle :: (MonadIO m) => Text -> m [Match Name TypeExpression]
hoogle = asked (.hoogle)

-- | What a name is, once for each thing that has it (a type and its constructor, say). A module: its header and the signatures of what it exports, in the order of its export list. A type or class: its declaration and its instances whose classes and types are all in scope. A method, field or constructor: its own signature, and the class or type it belongs to. Each says the module that defines it, and has its documentation above it. A name that only starts the names of modules (@"Agents"@) has only those.
docOf :: (MonadIO m, Argument Name source) => source -> m [Documentation]
docOf = asked (.docOf) . argument

-- | 'docOf' with every instance of a type or class that the session knows, those of types that aren't in scope too. As GHCi's @:info!@.
docOfEveryInstance :: (MonadIO m, Argument Name source) => source -> m [Documentation]
docOfEveryInstance = asked (.docOfEveryInstance) . argument

-- | The input that this statement is of, as it was submitted.
currentInput :: (MonadIO m) => m Text
currentInput = (.input) <$> asking

-- | Runs the text as input of this statement's session, and gives its last value as it is shown. What it binds and imports stays, and its output is this statement's.
runInput :: (MonadIO m) => Text -> m Display
runInput text = asking >>= \Asking{run} -> MonadIO.liftIO (run text >>= either Exception.throwIO (pure . fromMaybe (Plain "") . (.shown)))

asking :: (MonadIO m) => m Asking
asking = MonadIO.liftIO (Bridge.introduced >>= \Introspection{asking = found} -> maybe (ioError (userError "not inside a statement of a REPL")) pure found)
