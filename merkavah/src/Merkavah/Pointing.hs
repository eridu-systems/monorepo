-- | What the refs and marks in a message point at: @![this bit](ref:3f9a…#xywh=percent:50,0,50,50)@, @![who's on what](mark:tasks)@.
module Merkavah.Pointing (pointed, missing, nowhere, carried, unseen, inShort, upTo) where

import Control.Monad (filterM)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Haskcord qualified
import Kushim (Entry (..), Event (..), Mark (..), Transaction, Where (..), ofKind, refsIn)
import Kushim qualified
import Merkavah.Event (ofRef)
import Merkavah.Fragment (Fragment (Quoted), fragmentIn, quoted)
import Merkavah.Picture (Target (..), completed, link, linking, seenAs, seenOf, targetText, targetsIn)
import Merkavah.View (header)

-- | The text as it is heard on this ledger: a mark becomes the ref of what it points at now, and what isn't there says so.
pointed :: Text -> Transaction mode Text
pointed = linking \words' target -> either (\what -> link words' target <> " [no such " <> what <> "]") (link words') <$> aimed target

-- | The refs and marks in the text that aren't on this ledger, as they are written.
missing :: Text -> Transaction mode [Text]
missing text = filterM (fmap isLeft . aimed) (nubOrd (fst (linking (\_ target -> ([target], "")) text)))

-- | What whoever wrote them is told.
nowhere :: [Text] -> Text
nowhere targets = "there is no " <> Text.intercalate " and no " targets

-- | The target with a whole ref, or what there is none of.
aimed :: Text -> Transaction mode (Either Text Text)
aimed target
    | Just name <- Text.stripPrefix "mark:" place = orNo "mark" . fmap (`Target` part) <$> Kushim.lookup (Mark name)
    | "ref:" `Text.isPrefixOf` place = orNo "event" <$> completed target
    | otherwise = pure (Right target)
  where
    (place, part) = Text.break (== '#') target
    orNo what = maybe (Left what) (Right . targetText)

-- | What another ledger needs to show the text: its files, whole, and of other events what is seen of them. Those don't go along themselves: whoever listens there would hear them as said there. What is seen of an event shows nothing more, so one that does is somebody's own, and could show itself without end.
carried :: Text -> Transaction mode ([Entry], [Event])
carried text = do
    files <- concat <$> traverse (\ref -> Kushim.query (ofRef ref <> ofKind ".blob")) (nubOrd (refsIn text))
    let others = filter ((`notElem` map (.ref) files) . (.ref)) (targetsIn text)
    seen <- seenOf others
    new <- unseen others
    pure (files, [seenAs target what | (target, what) <- filter (null . targetsIn . snd) (Map.toList seen) <> [(target, inShort target.part entry) | (target, entry) <- new]])

-- | The events that aren't shown yet as the targets have them. A whole file is shown as itself.
unseen :: [Target] -> Transaction mode [(Target, Entry)]
unseen targets = do
    seen <- seenOf targets
    concat <$> traverse (\target -> map (target,) <$> Kushim.query (ofRef target.ref <> if Text.null target.part then Where "kind <> '.blob'" [] else mempty)) (nubOrd (filter (`Map.notMember` seen) targets))

-- | An event that is no file, or the words of it that the part says, under whose it is and from when.
inShort :: Text -> Entry -> Text
inShort part entry = header [entry.event.kind] (Map.restrictKeys entry.event.header (Set.fromList ["by", "in", "date", "at"])) <> "\n" <> words'
  where
    text = Haskcord.inWords entry.event.text
    words'
        | Text.null part = upTo 1_000 text
        | Just (Quoted quote) <- fragmentIn (Text.drop 1 part) = maybe "[these words aren't in it]" (upTo 1_000) (quoted quote text)
        | otherwise = "[it has no such part]"

upTo :: Int -> Text -> Text
upTo most text
    | Text.length text <= most = text
    | otherwise = Text.take most text <> "\n… " <> Text.show (Text.length text - most) <> " more characters …"
