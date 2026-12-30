-- | A branch as it is read: what was said is the page, and what the agent thought and ran is a quiet line each, which Enter opens and closes.
module Merkavah.Pages.Log (
    Passage (..),
    PassageOn (..),
    named,
    What (..),
    rows,
    inShort,
    waits,
    ago,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Char (isAlphaNum)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, localTimeOfDay, zonedTimeToLocalTime)
import Dub.Markdown (Markdown (..), blocks, literal, verbatim)
import GHC.Generics (Generic)
import Haskcord qualified
import Hekhal.App (Link, follow, write)
import Hekhal.Clock (Clock (..))
import Hekhal.LogRow (Folding (..), logRow, shortened)
import Hekhal.Widget
import Kushim (Entry (..), Event (..), Mark (..), Ref (..))
import Merkavah.Event (Ending (..), callIn, endingOf, known, linked, outputKinds, timeOf)
import Merkavah.Inference (Stop (..))
import Merkavah.Moment (Moment (..), instant)
import Merkavah.Moment qualified as Moment
import Merkavah.Replumb (sourceOf)

-- | Something on a branch. Who said it is there where the speaker changes, and when only where something came from outside. A new fork from it has an address, where one can be made.
data Passage = Passage {ref :: Ref, who :: Text, time :: Maybe Clock, what :: What, fresh :: Maybe Link}
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

data What
    = -- | In Markdown.
      Said Text
    | Thoughts Text
    | -- | What the model thinks about right now, and how long ago it got to that, once that is over a minute.
      Thinks Text (Maybe Text)
    | -- | That its next request waits for something.
      Waits Text
    | -- | What was run, and what came of it, once it has: whether it failed, and what it gave.
      Ran Text (Maybe (Bool, Text))
    | -- | Another branch leaves here, which has this name and is at this address.
      Leaves Text Link
    | -- | Something went wrong with the agent, or between it and its model.
      Broke Text
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | What it is called on its page.
named :: Passage -> Text
named passage = let Ref hash = passage.ref in hash

-- | A passage and whether it is unfolded.
data PassageOn = PassageOn Folding Passage
    deriving (Eq)

instance Widget PassageOn where
    shown (PassageOn folded passage) = logRow (Words (shortened passage.who)) passage.time case passage.what of
        Said text -> markdown text
        Thoughts text -> Some (Quiet (Italic (Words (if folded.isOpen then text else inShort text))))
        Thinks title since -> Some (Quiet (Italic (Words title) <> foldMap (Words . (" " <>)) since) <> Wet " ")
        Waits what -> Some (Quiet (Italic (Words what)))
        Ran source answer
            | folded.isOpen -> Some (markdown ("```haskell\n" <> source <> "\n```") : [markdown listing | Just (_, given) <- [answer], not (Text.null (Text.strip given)), let Markdown listing = verbatim given])
            | otherwise -> Some (Quiet (Code (Words (inShort source)) <> maybe (" " <> Wet "is running") outcome answer))
        Leaves branch link -> Some ("→ " <> Link link (Words branch))
        Broke why -> Some (Quiet (Italic (Words why)))
      where
        outcome (failed, given) = if failed then " " <> Italic (Words ("failed: " <> inShort given)) else mempty
    actions (PassageOn folded passage) =
        foldMap (\link -> action "fork" [follow link, write]) passage.fresh <> case passage.what of
            Thoughts _ -> folded.unfold
            Ran _ _ -> folded.unfold
            Leaves _ link -> action "open" [follow link]
            _ -> mempty
    name (PassageOn _ passage) = Just (named passage)

-- | The start of the first line that says anything, up to a whole word, and a mark if there is more.
inShort :: Text -> Text
inShort text = case dropWhile (not . Text.any isAlphaNum) (Text.lines (Text.strip text)) of
    [] -> Text.strip (Text.take 70 text)
    line : more
        | Text.length line > 70, (whole, _) <- Text.breakOnEnd " " (Text.take 70 line), not (Text.null whole) -> Text.stripEnd whole <> " …"
        | Text.length line > 70 || not (null more) -> Text.stripEnd (Text.take 70 line) <> " …"
        | otherwise -> Text.strip line

-- | What a branch's page shows of its events, oldest first, given the time, what the agent of a branch is called, the branch, the address of a fork by its name, and that of a new one from an event that so many leave already.
rows :: UTCTime -> (Mark -> Text) -> Mark -> (Text -> Link) -> (Int -> Ref -> Maybe Link) -> [Entry] -> [Passage]
rows time called branch linkOf freshOf entries = speakers "" (catMaybes (zipWith row (drop 1 names) entries))
  where
    -- what comes before a fork begins is the original's
    names = scanr (\entry later -> if entry.event.kind == ".began" then maybe later (called . Mark) (known "original" entry) else later) (called branch) entries
    answers = Map.fromList [(call, entry) | entry <- entries, entry.event.kind == "result", Just call <- [linked ".call" entry]]
    leaving = Map.fromListWith (+) [(from, 1) | entry <- entries, entry.event.kind == ".forked", Just from <- [linked ".from" entry]] :: Map Ref Int
    -- the newest title or wait, until something comes of the request
    goingOn = case filter ((`elem` [".held-back", ".thinking", ".answered", ".failed", ".died", ".began"] <> outputKinds) . (.event.kind)) (reverse entries) of
        newest : _ | newest.event.kind `elem` [".held-back", ".thinking"] -> Just newest.ref
        _ -> Nothing
    row agent entry = case entry.event.kind of
        "said" -> by agent (Said body)
        "thought"
            | known ".form" entry == Just "Redacted" -> by "" (Thoughts "thought")
            | Text.null (Text.strip body) -> Nothing
            | otherwise -> by "" (Thoughts body)
        ".thinking" | goingOn == Just entry.ref -> (\passage -> passage{fresh = Nothing}) <$> by "" (Thinks body (timeOf entry >>= lasting . diffUTCTime time . instant))
        ".held-back" | goingOn == Just entry.ref -> (\passage -> passage{fresh = Nothing}) <$> (timeOf entry >>= by "" . Waits . (`waits` body))
        "call" -> callIn entry >>= \call -> by "" (Ran (sourceOf call) (outcome <$> Map.lookup entry.ref answers))
        "told" -> heard (Said (Haskcord.inWords body))
        "heard" -> heard (said [slanted ("in " <> there "in" <> foldMap (\left -> ", in the fork from “" <> Text.drop 2 (snd (Text.breakOn ": " left)) <> "”") (known "fork" entry)), Markdown body])
        "discord" -> Haskcord.happening entry.event >>= \event -> heard . (\text -> said [slanted ("in " <> event.channel.name), text]) =<< wordsThere event.what
        "alarm" -> by "" (said [slanted "an alarm", literal body])
        ".asked" -> by agent (Said body)
        ".forked" -> by "" (Leaves (there "branch") (linkOf (there "branch")))
        ".answered" -> endingOf entry >>= broke >>= by "" . Broke
        ".died" -> by "" (Broke body)
        ".failed" -> by "" (Broke ("The model didn't answer, and is asked again: " <> body))
        _ -> Nothing
      where
        by who what = Just Passage{ref = entry.ref, who, time = Nothing, what, fresh = freshOf (Map.findWithDefault 0 entry.ref leaving) entry.ref}
        heard what = (\passage -> passage{time = clock <$> timeOf entry}) <$> by (there "by") what
        body = entry.event.text
        there field = fromMaybe "" (known field entry)
    wordsThere = \case
        Haskcord.Said{text, attachments} -> Just (blocks (Markdown (Haskcord.inWords text) : [literal ("[" <> file.name <> "]") | file <- attachments]))
        Haskcord.Reacted{emoji} -> Just (slanted ("reacted " <> emoji))
        _ -> Nothing
    said parts = let Markdown text = blocks parts in Said text
    slanted text = "*" <> literal text <> "*" :: Markdown
    outcome answer = (known "failed" answer == Just "yes", Haskcord.inWords answer.event.text)
    lasting long = if long < 60 then Nothing else Just (ago long)
    clock (Moment at) = Clock (localTimeOfDay (zonedTimeToLocalTime at))
    broke = \case
        Stopped Finished -> Nothing
        Stopped Truncated -> Just "The answer was cut off at the most that one may have."
        Stopped Refused -> Just "The model refused."
        BrokeOff why -> Just ("The answer broke off: " <> why)
        Rejected why -> Just ("The model can't answer: " <> why)

-- | That something is waited for, since then.
waits :: Moment -> Text -> Text
waits since what = "waits for " <> what <> " since " <> Text.takeEnd 5 (Moment.shown since)

-- | How long ago something was, in its largest unit.
ago :: NominalDiffTime -> Text
ago seconds
    | minutes < 1 = "now"
    | minutes < 60 = Text.show minutes <> " min ago"
    | minutes < 48 * 60 = Text.show (minutes `div` 60) <> " h ago"
    | otherwise = Text.show (minutes `div` (24 * 60)) <> " days ago"
  where
    minutes = floor (seconds / 60) :: Int

-- | Without the name on what the same one says next.
speakers :: Text -> [Passage] -> [Passage]
speakers before = \case
    [] -> []
    row : later
        | row.who == "" -> row : speakers before later
        | row.who == before, Nothing <- row.time -> row{who = ""} : speakers before later
        | otherwise -> row : speakers row.who later
