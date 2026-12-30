-- | The keys of a keyboard and the modifiers held with them, as terminals report them.
module Dub.Key (
    Key (..),
    Modifier (..),
) where

import GHC.Generics (Generic)

-- | A key.
data Key
    = KChar Char
    | KEnter
    | KEsc
    | KBS
    | KDel
    | KTab
    | KBackTab
    | KUp
    | KDown
    | KLeft
    | KRight
    | KHome
    | KEnd
    | KPageUp
    | KPageDown
    | KInsert
    | KFunction Int
    | -- | A modifier pressed or released by itself, which only terminals that report every key tell of.
      KModifier Modifier
    deriving (Eq, Generic, Ord, Show)

-- | A modifier key held with a key.
data Modifier = MShift | MCtrl | MAlt | MSuper
    deriving (Eq, Generic, Ord, Show)
