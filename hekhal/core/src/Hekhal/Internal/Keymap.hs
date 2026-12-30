-- | What keys do, by mode: sequences of chords bound to actions, which the shell looks up one chord at a time.
module Hekhal.Internal.Keymap (
    Mode (..),
    Keymap,
    Lookup (..),
    empty,
    bind,
    look,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)

import Hekhal.Keys (Chord, Keys (..))

-- | Whether keys are commands or text.
data Mode = Normal | Insert
    deriving (Eq, Ord, Show)

-- | The bindings of each mode, by the keys that run them.
newtype Keymap action = Keymap (Map Mode (Map Keys action))

-- | Of two bindings of the same keys, the later.
instance Semigroup (Keymap action) where
    Keymap one <> Keymap other = Keymap (Map.unionWith (flip Map.union) one other)

instance Monoid (Keymap action) where
    mempty = empty

-- | What a sequence of chords typed so far is: a binding, the start of one or more, or nothing.
data Lookup action = Bound action | Prefix | Unbound

-- | A keymap with nothing bound.
empty :: Keymap action
empty = Keymap Map.empty

-- | The keymap with the keys bound in the mode, replacing what they were bound to.
bind :: Mode -> Keys -> action -> Keymap action -> Keymap action
bind mode keys action (Keymap modes) = Keymap (Map.alter (Just . Map.insert keys action . fromMaybe Map.empty) mode modes)

-- | What the chords are in the mode. A binding is run as soon as its chords are typed, even if a longer one starts with them.
look :: Mode -> NonEmpty Chord -> Keymap action -> Lookup action
look mode chords (Keymap modes) = case Map.lookup mode modes of
    Nothing -> Unbound
    Just bindings -> case Map.lookup (Keys chords) bindings of
        Just action -> Bound action
        Nothing -> case Map.lookupGT (Keys chords) bindings of
            Just (Keys longer, _) | NonEmpty.toList chords == take (NonEmpty.length chords) (NonEmpty.toList longer) -> Prefix
            _ -> Unbound
