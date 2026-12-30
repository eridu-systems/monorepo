-- | How events look to the model: a list of events is a conversation, and each of its messages depends on what is before it alone, so a longer list begins with the same ones.
module Merkavah.View (messages, difference, estimate, header) where

import Data.Aeson.Text (encodeToLazyText)
import Data.Algorithm.Diff (PolyDiff (..), getGroupedDiff)
import Data.List (mapAccumL, partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Kushim (Entry (..), Event (..))
import Merkavah.Event
import Merkavah.Inference (CallID (..), Message (..), Part (..), Result (..), Rich, Thought (..), ThoughtForm (Unknown))
import Merkavah.Picture (Files, newestAsPictures, richOf)
import Text.Read (readMaybe)

-- | What the model has been shown so far: the header of the last event of each kind, the kind of the last message, if that had a header, and the parts of the prompt.
data Shown = Shown {headers :: Map Text (Map Text Text), latest :: Maybe Text, parts :: Map Text Text}

-- | The conversation that the events are, given the files that they show, and how many of them the context was last made anew with: of the pictures in those, the newest 5 MB are pictures, and the others are in words.
--
-- The parts and the folds that come first are the system prompt. A later part says how it differs from what it was.
--
-- What came from outside is set in under its header, after a dash, so that nothing in it can pass for one. A header leaves out what the last one of its kind said too, and the kind if the message before is of the same one, and is left out itself if nothing is new. If something that the last one said isn't so any more, it says all of it.
messages :: Files -> Int -> [Entry] -> [Message]
messages files base entries = catMaybes (newestAsPictures 5_000_000 anew <> since)
  where
    (anew, since) = splitAt base (snd (mapAccumL (next files) Shown{headers = Map.empty, latest = Nothing, parts = Map.empty} (zip opening entries)))
    opening = zipWith const (takeWhile id (map ((`elem` ["part", "folded"]) . (.event.kind)) entries) <> repeat False) entries

next :: Files -> Shown -> (Bool, Entry) -> (Shown, Maybe Message)
next files shown (isOpening, entry@Entry{event = event@Event{kind}}) = case kind of
    _ | isHidden entry -> (shown, Nothing)
    "said" -> plain (Assistant [Text body])
    "thought" -> plain (Thinking Thought{text = body, form = fromMaybe Unknown (known ".form" entry >>= readMaybe . Text.unpack), signature = known ".signature" entry})
    "call" -> plain (maybe (Assistant [Text body]) ToolCall (callIn entry))
    "running" -> plain (ToolRunning name [Text body])
    "note" -> plain (System (richOf files body))
    "part" ->
        let called = fromMaybe "" (known "name" entry)
            before = Map.findWithDefault "" called shown.parts
         in ( shown{latest = Nothing, parts = Map.insert called body shown.parts}
            , Just (System [Text (if isOpening then body else "changed " <> called <> "\n" <> difference before body)])
            )
    "result"
        | Nothing <- known "call" entry ->
            let own = Map.restrictKeys visible (Set.fromList ["date", "at"])
                line = fieldsIn (new (Map.lookup kind shown.headers) own)
             in (shown{headers = Map.insert kind own shown.headers, latest = Nothing}, Just (ToolResult (resulting (richOf files (if Text.null line then body else line <> "\n" <> body)))))
        | otherwise -> headed "answered" (LateResult . resulting)
    _ -> headed kind (if isOpening then System else User)
  where
    body = event.text
    plain message = (shown{latest = Nothing}, Just message)
    name = CallID (fromMaybe "" (known ".id" entry))
    resulting rich = Result{callID = name, failed = known "failed" entry == Just "yes", output = rich}
    visible = Map.filterWithKey (\field _ -> not ("." `Text.isPrefixOf` field)) entry.event.header
    headed :: Text -> (Rich -> Message) -> (Shown, Maybe Message)
    headed what asMessage =
        let fresh = new (Map.lookup what shown.headers) visible
            line = [header [what | shown.latest /= Just what] fresh | shown.latest /= Just what || not (Map.null fresh)]
         in ( shown{headers = Map.insert what visible shown.headers, latest = Just what}
            , Just (asMessage (richOf files (Text.unlines (line <> zipWith (<>) ("- " : repeat "  ") (Text.lines body)))))
            )
    new before now = case before of
        Just earlier | Map.null (earlier Map.\\ now) -> Map.differenceWith (\value old -> if value == old then Nothing else Just value) now earlier
        _ -> now

-- | A line of names and fields, with when it was last.
header :: [Text] -> Map Text Text -> Text
header names fields = Text.unwords (names <> [line | let line = fieldsIn fields, not (Text.null line)])

fieldsIn :: Map Text Text -> Text
fieldsIn fields = Text.unwords [field <> "=" <> quoted value | (field, value) <- others <> reverse times]
  where
    (times, others) = partition ((`elem` ["date", "at"]) . fst) (Map.toList fields)
    quoted value
        | Text.any (`elem` (" \"=\n" :: String)) value = Lazy.toStrict (encodeToLazyText value)
        | otherwise = value

-- | The lines that went and those that came.
difference :: Text -> Text -> Text
difference before after = Text.intercalate "\n" (concatMap lines' (getGroupedDiff (Text.lines before) (Text.lines after)))
  where
    lines' = \case
        First gone -> map ("- " <>) gone
        Second new -> map ("+ " <>) new
        Both _ _ -> []

-- | About how many tokens the events are. Numbers, and some languages, have far more.
estimate :: [Entry] -> Int
estimate = sum . map ((`div` 7) . (* 3) . size)
  where
    size entry
        | isHidden entry = 0
        -- a picture is as much, whatever its bytes
        | otherwise = Text.length (textOf entry) + 3500 * Text.count "](ref:" entry.event.text
