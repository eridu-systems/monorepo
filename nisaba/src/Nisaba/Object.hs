{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Objects in a short form, for anything that takes JSON. It needs @OverloadedLabels@, which a session has.
--
-- > valueOf [#team "FARM", #labels ["goats"], #filter [#state "open", #limit 5]]
--
-- A name that isn't a Haskell one goes in quotes, @#"in progress" True@, and one that a variable has is @Field (name .= value)@. A compiled module has to say what type a literal has, as only a session settles for 'Data.Text.Text' and 'Integer'.
module Nisaba.Object (Field (..), JSON (..)) where

import Control.Exception (throw)
import Data.Aeson (ToJSON (..), Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text qualified as Text
import GHC.OverloadedLabels (IsLabel (..))
import GHC.TypeLits (KnownSymbol, symbolVal)
import Nisaba.Value (Failure (..))

-- | A name in an object, and what is there: @#title "Goats"@.
newtype Field = Field Pair
    deriving newtype (Eq, Show)

instance (KnownSymbol name, JSON a, field ~ Field) => IsLabel name (a -> field) where
    fromLabel given = Field (Key.fromString (symbolVal (Proxy @name)), valueOf given)

-- | What can be in one: all that is 'ToJSON', lists of 'Field's, which are objects, and lists of those.
class JSON a where
    -- | Throws if a name is twice in an object.
    valueOf :: a -> Value

instance {-# OVERLAPPABLE #-} (ToJSON a) => JSON a where
    valueOf = toJSON

instance {-# OVERLAPPABLE #-} (JSON a) => JSON [a] where
    valueOf = toJSON . map valueOf

instance {-# OVERLAPPING #-} JSON [Field] where
    valueOf fields = Object (KeyMap.fromMap (Map.fromListWithKey twice [pair | Field pair <- fields]))
      where
        twice name _ _ = throw (Failure (Text.pack (show (Key.toText name)) <> " is there twice"))
