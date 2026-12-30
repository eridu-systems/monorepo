{-# LANGUAGE Trustworthy #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Haskell code with typed interpolations, the value of @[hs|…|]@ ("Replumb.Internal.Quotation"). It is the snippet's text, and for each @#{expression}@ a variable the text names, with the type and the CBOR of the value that the receiving REPL binds it to, so that values cross as values and never as shown text. A string is code with no bindings.
--
-- A type is named by the modules its constructors are defined in, which the receiver imports qualified: one that the receiver doesn't have is refused. Functions have no 'Serialise.Serialise' instance, and can't be interpolated.
module Replumb.Code (
    Code (..),
    Binding (..),
    plain,
    binding,
    describe,
    variableName,
    decoded,
    restored,
    expression,
    block,
    bindingStatements,
    modulesNeeded,
) where

import Codec.Serialise qualified as Serialise
import Control.Exception qualified as Exception
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Char qualified as Char
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.TypeLits qualified as TypeLits
import Replumb.Wire (Binding (..), Code (..))
import Type.Reflection qualified as Reflection

instance
    (TypeLits.TypeError ('TypeLits.Text "a function can't be sent to another REPL: it has no Serialise instance, so it can't be interpolated into [hs|…|]")) =>
    Serialise.Serialise (a -> b)
    where
    encode = undefined
    decode = undefined

-- | Code with no interpolated values.
plain :: Text -> Code
plain text = Code{text, bindings = []}

-- | The binding of a variable to a value, with its type taken from 'Reflection.Typeable'.
binding :: forall value. (Reflection.Typeable value, Serialise.Serialise value) => Text -> value -> Binding
binding variable contents = Binding{variable, typeName, modules, bytes = ByteString.Lazy.toStrict (Serialise.serialise contents)}
  where
    (typeName, modules) = describe (Reflection.typeRep @value)

-- | A type with every constructor qualified by its defining module, and those modules.
describe :: Reflection.TypeRep value -> (Text, [Text])
describe = \case
    Reflection.Fun argument result -> let (a, as) = describe argument; (r, rs) = describe result in ("(" <> a <> " -> " <> r <> ")", as <> rs)
    Reflection.App function argument ->
        let (f, fs) = describe function
            (a, as) = describe argument
         in (f <> " " <> (if Text.any (== ' ') a then "(" <> a <> ")" else a), fs <> as)
    Reflection.Con constructor
        | isInteractive module_ -> (Text.pack (Reflection.tyConName constructor), [])
        | otherwise -> (module_ <> "." <> Text.pack (Reflection.tyConName constructor), [module_])
      where
        module_ = Text.pack (Reflection.tyConModule constructor)
        isInteractive = maybe False (\rest -> not (Text.null rest) && Text.all Char.isDigit rest) . Text.stripPrefix "Ghci"

-- | The variable that the quotation's interpolation of that number is bound to.
variableName :: Int -> String
variableName number = "replumbValue" <> show number

-- | The value of the CBOR in the string, one character a byte, as the receiver's code has it in a literal.
decoded :: (Serialise.Serialise value) => String -> value
decoded = Serialise.deserialise . ByteString.Lazy.fromStrict . ByteString.Char8.pack

-- | 'decoded', as an action that throws the decoder's failure when it runs, not when the value is used.
restored :: (Serialise.Serialise value) => String -> IO value
restored = Exception.evaluate . decoded

value :: Binding -> Text
value Binding{typeName, bytes} = "(Replumb.Code.decoded " <> Text.pack (show (ByteString.Char8.unpack bytes)) <> " :: " <> typeName <> ")"

-- | The snippet as an expression, as a client of the receiver's introspection asks about it: its variables let-bound.
expression :: Code -> Text
expression Code{text, bindings}
    | null bindings = text
    | otherwise = "let {" <> Text.intercalate "; " [variable <> " = " <> value binding' | binding'@Binding{variable} <- bindings] <> "} in (" <> text <> ")"

-- | The snippet as a @do@ block, which its variables scope over.
block :: Code -> Text
block code@Code{text} = Text.unlines ("do" : ["  " <> line | line <- Text.lines (bindingStatements code) <> Text.lines text])

-- | The statements that bind the variables, which run before the snippet.
bindingStatements :: Code -> Text
bindingStatements Code{bindings} = Text.unlines [variable <> " <- (Replumb.Code.restored " <> Text.pack (show (ByteString.Char8.unpack bytes)) <> " :: IO (" <> typeName <> "))" | Binding{variable, typeName, bytes} <- bindings]

-- | What the receiver imports qualified to name what the text uses.
modulesNeeded :: Code -> Set Text
modulesNeeded Code{bindings}
    | null bindings = Set.empty
    | otherwise = Set.insert "Replumb.Code" (Set.fromList (concatMap (.modules) bindings))
