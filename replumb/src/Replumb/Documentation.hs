{-# LANGUAGE Trustworthy #-}

-- | What a name is, where it is defined, and what its author says of it: what 'Replumb.Introspection.docOf' answers.
module Replumb.Documentation (
    Documentation (..),
    What (..),
    Location (..),
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Replumb.Display (Display (..), ToDisplay (..))
import Replumb.Haskell (Name (..), TypeExpression (..))

-- | What a documented name is. A prefix of module names is no module: only the modules below it.
data What = Module | Prefix | Function | Constructor | Method | Field | Type | Class
    deriving (Eq, Show)

-- | The module that defines a name, and the class or type that it is a method, a field or a constructor of. A module is in its parent module (the name without its last component), and a top-level module is nowhere.
data Location = Location {module_ :: Name, owner :: Maybe Name}
    deriving (Eq, Show)

-- | The module, and the owner in brackets.
instance ToDisplay Location where
    toDisplay Location{module_ = Name _ module_, owner} = pure (Plain (module_ <> maybe "" (\Name{text} -> " (" <> text <> ")") owner))

-- | What a module or a name is. A module has its header as 'comment', what it exports in the order of its export list, and the modules below it, imported or not; a name that only starts the names of modules has only those. A type or class has its declaration, with its constructors, fields or methods, and every instance of it that the session knows; a method, field or constructor its own signature and its owner in its 'location'.
data Documentation = Documentation
    { what :: What
    , name :: Name
    , location :: Maybe Location
    , declaration :: Text
    -- ^ Haskell source: a value's signature, a type's or class's declaration, a module's @module … where@ line.
    , comment :: Text
    -- ^ The documentation as plain prose.
    , instances :: [TypeExpression]
    , exports :: [Documentation]
    -- ^ Each as its signature, or the head of its declaration, with its doc comment.
    , modules :: [Name]
    }
    deriving (Eq, Show)

-- | As the Haskell source of a definition: a first comment line naming the module that defines it, and what owns it if something does, then the documentation as a comment, the declaration and its instances. A module has the signatures of its exports, without their documentation, which each has under its own name. A prefix of module names has the modules below it, one to a line.
instance ToDisplay Documentation where
    toDisplay documentation = pure (Stack ([Haskell source | not (Text.null source)] <> [Plain (Text.intercalate "\n" (("modules below " <> documentation.name.text <> ":") : [text | Name{text} <- documentation.modules])) | documentation.what == Prefix]))
      where
        source = Text.stripEnd (Text.unlines (provenance <> commented documentation.comment <> Text.lines documentation.declaration <> map ("instance " <>) [type_ | TypeExpression type_ <- documentation.instances] <> exported))
        provenance = case (documentation.what, documentation.location) of
            (Module, _) -> []
            (_, Just Location{module_ = Name _ module_, owner}) -> ["-- " <> Text.intercalate ", " (module_ : [Text.toLower (Text.pack (show documentation.what)) <> " of " <> text | Just Name{text} <- [owner]])]
            _ -> []
        commented prose = case Text.lines prose of
            [] -> []
            first : rest -> ("-- | " <> first) : [if Text.null line then "--" else "-- " <> line | line <- rest]
        exported = concat [Text.lines entry.declaration | entry <- documentation.exports]
