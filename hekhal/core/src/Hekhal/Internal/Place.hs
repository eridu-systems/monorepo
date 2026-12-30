{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Places in the state of a page, and what is changed at them.
module Hekhal.Internal.Place (
    Place,
    place,
    now,
    ($=),
    ($~),
    each,
    Change,
    asked,
    keeping,
    unkept,
    byTyped,
    given,
    pathOf,
    changing,
    changed,
    Did (..),
    made,
    same,
) where

import Data.Aeson (ToJSON (toJSON))
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Typeable (Typeable, eqT, (:~:) (Refl))
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import GHC.Records (HasField (..))
import GHC.TypeLits (KnownSymbol, symbolVal)
import Hekhal.Internal.State (Edit (..), Path, between)
import Optics.Core (AffineTraversal', An_AffineTraversal, FunctorWithIndex (imap), GField (gfield), Index, Is, IxKind, IxValue, Ixed (ix), castOptic, preview, set, simple, view, (%))

-- | A value and where it lives, which its path says too, the innermost part first. The place of a field is had with the dot: @task.done@.
--
-- It has no fields of its own, or no dot of any page would compile.
data Place a = forall whole. (Typeable whole) => Place a (AffineTraversal' whole a) [Text]

-- | As far as anybody sees, which is not where they are.
instance (Eq a) => Eq (Place a) where
    one == other = same (now one) (now other)

instance (GField field a a b b, KnownSymbol field) => HasField field (Place a) (Place b) where
    getField (Place whole optic path) = Place (view (gfield @field) whole) (optic % gfield @field) (Text.pack (symbolVal (Proxy @field)) : path)

-- | The place of a whole state.
place :: (Typeable whole) => whole -> Place whole
place whole = Place whole (castOptic simple) []

now :: Place a -> a
now (Place value _ _) = value

pathOf :: Place a -> Path
pathOf (Place _ _ path) = reverse path

infixr 2 $=, $~

($=) :: (Eq a, ToJSON a) => Place a -> a -> Change
at $= value = at $~ const value

($~) :: (Eq a, ToJSON a) => Place a -> (a -> a) -> Change
Place _ (optic :: AffineTraversal' here a) path $~ change = Change \_ (state :: whole, did) -> case eqT @here @whole of
    Just Refl
        | Just before <- preview optic state
        , after <- change before
        , not (same before after) ->
            (set optic after state, did{edits = did.edits <> between (reverse path) (Just (toJSON before)) (Just (toJSON after))})
    _ -> (state, did)

-- | Of a whole state, which nobody takes back.
changing :: forall here. (Typeable here) => (here -> here) -> Change
changing change = Change \_ (state :: whole, did) -> case eqT @here @whole of
    Just Refl -> (change state, did)
    Nothing -> (state, did)

-- | The places of what is in a list, a 'Maybe' or a map.
each :: (FunctorWithIndex (Index (several a)) several, Show (Index (several a)), Ixed (several a), IxValue (several a) ~ a, Is (IxKind (several a)) An_AffineTraversal) => Place (several a) -> several (Place a)
each (Place values optic path) = imap (\index value -> Place value (optic % castOptic @An_AffineTraversal (ix index)) (Text.show index : path)) values

-- | What is done to a state, one after the other, given what is typed before the cursor. States of other types than its places are in stay as they are.
newtype Change = Change (forall whole. (Typeable whole) => Maybe Text -> (whole, Did) -> (whole, Did))

instance Semigroup Change where
    Change one <> Change next = Change \before -> next before . one before

instance Monoid Change where
    mempty = Change (const id)

-- | What a change did to a state, in order, and where it asked something of the page's world.
data Did = Did {edits :: [Edit], asks :: [Path]}

instance Semigroup Did where
    one <> next = Did (one.edits <> next.edits) (one.asks <> next.asks)

instance Monoid Did where
    mempty = Did [] []

-- | What the page's world is to do, as to send something. Going back in time doesn't take it back, and going on again doesn't do it twice.
asked :: Change -> Change
asked (Change change) = Change \before (state, did) -> let (after, new) = change before (state, mempty) in (after, did{asks = did.asks <> map (.path) new.edits <> new.asks})

-- | Has what is at a place kept with the window from now on, as what only the page's world changes isn't.
keeping :: Place a -> Change
keeping at = Change \_ (state, did) -> (state, did{asks = did.asks <> [pathOf at]})

-- | In no step, and so neither kept with the window nor taken back.
unkept :: Change -> Change
unkept (Change change) = Change \before (state, did) -> (fst (change before (state, did)), did)

made :: (Typeable whole) => Change -> whole -> (whole, Did)
made (Change change) whole = change Nothing (whole, mempty)

changed :: (Typeable whole) => Change -> whole -> whole
changed change = fst . made change

-- | A change that depends on what is before the cursor in the text that is being typed, if one is.
byTyped :: (Maybe Text -> Change) -> Change
byTyped change = Change \before -> let Change known = change before in known before

given :: Maybe Text -> Change -> Change
given before (Change change) = Change (const (change before))

-- | Whether they are equal, which costs nothing where they are one and the same.
same :: (Eq a) => a -> a -> Bool
same !one !other = isTrue# (reallyUnsafePtrEquality# one other) || one == other
