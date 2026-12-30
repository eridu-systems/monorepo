{-# LANGUAGE Trustworthy #-}

-- | The kinds of Haskell text a REPL is asked about or answers with: statements ('Code', "Replumb.Code"), an 'Expression', a 'TypeExpression', and the 'Name' of a value, a type or a module. Each is a string literal, and each but 'Code' can be a Template Haskell quoted name as well: @'map@ is a value's name, @''Maybe@ a type's, and a quoted name says the module that defines it, which fixes @[]@ and tells apart what a string leaves open.
module Replumb.Haskell (
    Namespace (..),
    Name (..),
    Expression (..),
    TypeExpression (..),
    IsCode (..),
    Argument (..),
    FromQuoted (..),
) where

import Codec.Serialise qualified as Serialise
import Data.Char qualified as Char
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics qualified as Generics
import Language.Haskell.TH.Syntax qualified as TH
import Replumb.Code (Code (..))
import Replumb.Code qualified as Code

-- | What a name is of: the values (functions, constructors, methods, fields), the types (also classes) or the modules.
data Namespace = Values | Types | Modules
    deriving (Eq, Ord, Show, Enum, Bounded, Generics.Generic)

instance Serialise.Serialise Namespace

-- | A name, as code writes it (@map@, @Data.Maybe.fromMaybe@, @Data.Maybe@), of the namespace it says, or of any that has it if it says none, which is what a string literal is.
data Name = Name {namespace :: Maybe Namespace, text :: Text}
    deriving (Eq, Ord, Show, Generics.Generic)

instance Serialise.Serialise Name

instance IsString Name where
    fromString = Name Nothing . Text.pack

-- | An expression, with the values interpolated in it as in 'Code'.
newtype Expression = Expression Code
    deriving (Eq, Show)
    deriving newtype (IsString, Serialise.Serialise)

-- | A type such as @Either Int@, which a host takes as a string, as GHCi's @:kind@ does.
newtype TypeExpression = TypeExpression Text
    deriving (Eq, Ord, Show)
    deriving newtype (IsString, Serialise.Serialise)

-- | What a hs quotation can be: any text that is code, 'Code' where nothing says which. A type has no values interpolated in it, so those of a snippet are dropped.
class IsCode a where
    toCode :: a -> Code
    fromCode :: Code -> a

instance {-# INCOHERENT #-} (a ~ Code) => IsCode a where
    toCode = id
    fromCode = id

instance IsCode Expression where
    toCode (Expression code) = code
    fromCode = Expression

instance IsCode TypeExpression where
    toCode (TypeExpression text) = Code.plain text
    fromCode code = TypeExpression code.text

-- | What a quoted name stands for where a @target@ is wanted.
class FromQuoted target where
    fromQuoted :: TH.Name -> target

instance FromQuoted Name where
    fromQuoted name = Name (Just (namespaceOf name)) (qualified name)

instance FromQuoted Expression where
    fromQuoted name = fromString (Text.unpack (callable (qualified name)))
      where
        callable written = if isOperator written then "(" <> written <> ")" else written
        isOperator written = maybe False (\(_, symbol) -> not (Char.isAlphaNum symbol || symbol `elem` ['_', '\'', ')', ']'])) (Text.unsnoc written)

instance FromQuoted TypeExpression where
    fromQuoted = TypeExpression . qualified

namespaceOf :: TH.Name -> Namespace
namespaceOf (TH.Name _ flavour) = case flavour of
    TH.NameG TH.TcClsName _ _ -> Types
    _ -> Values

qualified :: TH.Name -> Text
qualified (TH.Name (TH.OccName occurrence) flavour) = case flavour of
    TH.NameG _ _ (TH.ModName module_)
        | isInteractive module_ || isSyntax -> Text.pack occurrence
        | otherwise -> Text.pack module_ <> "." <> Text.pack occurrence
    _ -> Text.pack occurrence
  where
    isInteractive = maybe False (\rest -> not (Text.null rest) && Text.all Char.isDigit rest) . Text.stripPrefix "Ghci" . Text.pack
    isSyntax = occurrence `elem` ["[]", "()", ":"] || take 1 occurrence == "("

-- | What a function takes in place of a @target@: the target itself (so that a string literal is one), or a quoted name.
class Argument target source where
    argument :: source -> target

instance (FromQuoted target) => Argument target TH.Name where
    argument = fromQuoted

instance {-# INCOHERENT #-} (source ~ target) => Argument target source where
    argument = id
