{-# LANGUAGE FieldSelectors #-}
{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE NoOverloadedStrings #-}

-- | Types whose string literals tab-complete: the completion of a literal is found by the type its place expects.
module Replumb.Complete (
    Complete (..),
    Completion (..),
    Literal (..),
    Names (..),
    Path (..),
    completionsFor,
) where

import Control.Exception (IOException, try)
import Data.Functor ((<&>))
import Data.Proxy (Proxy (..))
import Data.String (IsString (..))
import Data.Text qualified as Text
import System.FilePath ((</>))

import Replumb.Code (Code)
import Replumb.Entry (Entry (..), Kind, entriesIn, entryOf, isHidden, ordered)
import Replumb.Haskell (Expression, Name, TypeExpression)
import Replumb.Internal.Completion.Prefix (startingWith)
import Replumb.Internal.Home (expandHome)
import Replumb.Text (ToText (..))

-- | One way to continue a literal.
data Completion = Completion
    { completed :: String
    -- ^ The literal's whole contents.
    , finished :: Bool
    -- ^ Whether it's whole, so that a space follows it.
    , subject :: Maybe String
    -- ^ What to show of it when selected.
    , kind :: Maybe Kind
    -- ^ What a path is, when it completes one: a host colours it and marks it as it does a listing.
    }

-- | Literals of a type that tab-complete.
class Complete a where
    -- | Ways to continue a literal with these contents.
    complete :: Proxy a -> String -> IO [Completion]
    complete _ _ = pure []

    -- | Which names the literal is made of, if of any that the REPL it is typed in knows and this can't: it completes the name at the literal's end.
    wants :: Proxy a -> Names
    wants _ = NoNames

-- | The names of a REPL that a literal is made of.
data Names = NoNames | NamesInScope | NamesAndModules
    deriving (Eq, Show)

-- | What a literal's place asks for: the completions the type gives, and the names of the REPL to be offered as well.
data Literal = Literal {wanted :: Names, completions :: [Completion]}

-- | A name given as a string, which completes like code does, inside the quotes, and as a module name of any module that the REPL can see.
instance Complete Name where
    wants _ = NamesAndModules

-- | An expression given as a string, which completes like code does.
instance Complete Expression where
    wants _ = NamesInScope

instance Complete TypeExpression where
    wants _ = NamesInScope

instance Complete Code where
    wants _ = NamesInScope

-- | A file path, with a leading @~@ for the home directory.
newtype Path = Path String
    deriving (Eq, Ord, Show)

instance IsString Path where
    fromString = Path

instance ToText Path where
    toText (Path path) = Text.pack path

-- | Completes the last component, whatever its case, in the order and with the marks that a listing has ('Replumb.Entry'). Directories aren't finished, so that completing again goes on into them. Dotfiles, `.` and `..` are only offered once a dot is typed.
instance Complete Path where
    complete _ partial = do
        listed <- try (expandHome (if null dir then "." else dir) >>= \directory -> (<>) <$> entriesIn directory <*> traverse (\name -> entryOf (directory </> name) <&> \entry -> entry{path = name}) [".", ".."])
        pure case listed :: Either IOException [Entry] of
            Left _ -> []
            Right entries -> candidate <$> startingWith prefix (.path) (ordered (filter offered entries))
      where
        dir = reverse (dropWhile (/= '/') (reverse partial))
        prefix = drop (length dir) partial
        offered entry = not (isHidden entry.path) || take 1 prefix == "."
        candidate entry = Completion (dir ++ entry.path ++ ['/' | entry.directory]) (not entry.directory) Nothing (Just entry.kind)

-- | Completions for a literal in the place of the function's argument. The prompt abstracts the literal being typed into that argument, so that the typechecker works out what it should be.
completionsFor :: forall a r. (Complete a) => (a -> r) -> String -> IO Literal
completionsFor _ contents = Literal (wants proxy) <$> complete proxy contents
  where
    proxy = Proxy :: Proxy a
