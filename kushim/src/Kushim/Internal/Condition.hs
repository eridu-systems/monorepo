{-# OPTIONS_GHC -Wno-orphans #-}

-- | Conditions, as "Kushim.Where" makes them and "Kushim.Internal.Views" puts them in SQL.
module Kushim.Internal.Condition (Where (..), Side (..), End (..), Sql (..)) where

import Codec.Serialise (Serialise (..))
import Codec.Serialise.Class (GSerialiseDecode (..), GSerialiseEncode (..))
import Data.String (IsString)
import Data.Text (Text)
import Database.SQLite.Simple (SQLData)
import GHC.Generics (Generic)
import GHC.Generics qualified as Generics
import Kushim.Event (Ref)

-- | A condition: SQL, and the values of its @?@s in order. Conditions joined with `<>` must all hold, and `mempty` holds of every event.
data Where
    = Where Sql [SQLData]
    | Both Where Where
    | Kind Text
    | Links Text Ref
    | Beside Side Ref
    | Most End Int Where
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise)

-- | Where in the order of arrival, against an event.
data Side = After | From | UpTo
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise)

-- | Which end of the events in their order.
data End = Newest | Oldest
    deriving stock (Eq, Show, Generic)
    deriving anyclass (Serialise)

-- | A piece of SQL. Values go in through @?@, not into the text.
newtype Sql = Sql Text
    deriving newtype (Eq, Show, IsString, Semigroup, Serialise)

instance Semigroup Where where
    (<>) = Both

instance Monoid Where where
    mempty = Where "TRUE" []

instance Serialise SQLData where
    encode = gencode . Generics.from
    decode = Generics.to <$> gdecode
