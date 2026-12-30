-- | Talking to an agent in a terminal.
module Merkavah.Terminal (chat, Line (..), line, dated, Busy (..), busy) where

import Control.Applicative ((<|>))
import Control.Concurrent.Async (link, withAsync)
import Control.Monad (unless)
import Data.Char (isAlphaNum)
import Data.Function (on)
import Data.IORef (atomicWriteIORef, newIORef, readIORef)
import Data.List (find, mapAccumL)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (LocalTime (localDay), NominalDiffTime, ZonedTime (zonedTimeToLocalTime), defaultTimeLocale, diffUTCTime, formatTime)
import Kushim (Entry (..), Event (..), Ledger, Mark (..), Mode (..), Transaction, ofKind)
import Kushim qualified
import Merkavah.Event
import Merkavah.Moment (Moment (..), instant, since)
import Merkavah.Projection (lastRequest)
import Merkavah.Replumb (sourceOf)
import Merkavah.Run (tell)
import Merkavah.Tool (unanswered, unfinished)
import System.Console.Haskeline (Settings (..), defaultSettings, getExternalPrint, getInputLine, outputStrLn, runInputT, withRunInBase)
import System.IO (hIsTerminalDevice, stdout)
import System.Timeout (timeout)

-- | Shows the person, who comes first, the end of what was said on the branch by the agent, whose name comes next, and then what comes, and what the agent is at, and tells the agent each line that they type, until they type Ctrl-D. @/code@ shows them the code that the agent ran since somebody last spoke to it.
chat :: Ledger -> Text -> Text -> Mark -> IO ()
chat ledger person agent branch = do
    styled <- hIsTerminalDevice stdout
    (end, past, now) <- Kushim.transact ledger do
        Kushim.lookup branch >>= \case
            Nothing -> pure (Nothing, [], Nothing)
            Just end -> Kushim.at end >> (Just end,,) <$> Kushim.query (Kushim.newest 60 (ofKinds ("told" : ".asked" : "alarm" : ".answered" : ".died" : outputKinds))) <*> busy
    -- whether the line above the prompt is what the agent is at, which the next one takes the place of
    standing <- newIORef False
    runInputT defaultSettings{autoAddHistory = True} do
        toTerminal <- getExternalPrint
        let write new status = do
                stood <- readIORef standing
                let shown = map (written styled agent) new <> [style styled "2" ("  " <> text) | styled, text <- maybeToList status]
                atomicWriteIORef standing (styled && isJust status)
                unless (null shown && not stood) (toTerminal (Text.unpack ((if stood then "\ESC[1A\ESC[K" else "") <> (if null shown then "\ESC[1A" else Text.intercalate "\n" shown) <> "\n")))
            following clock seen doing new = do
                status <- traverse (\(what, start) -> inProgress what <$> since start) doing
                write new status
                (if isJust doing then timeout 1_000_000 else fmap Just) (news seen) >>= \case
                    Nothing -> following clock seen doing []
                    Just (entries, doing') -> do
                        let (clock', lines') = dated clock entries
                        -- what the person types is on the screen already
                        following clock' (Just (last entries).ref) doing' (filter (not . isBy) lines')
            typing =
                getInputLine "> " >>= mapM_ \typed -> do
                    withRunInBase \_ -> atomicWriteIORef standing False
                    case Text.strip (Text.pack typed) of
                        "" -> pure ()
                        "/code" -> withRunInBase (\_ -> codeRun) >>= outputStrLn . Text.unpack
                        text -> withRunInBase \_ -> tell ledger branch person text
                    typing
            (clock0, before) = dated (Nothing, Nothing) past
        withRunInBase \run -> withAsync (following clock0 end now before) \follower -> link follower >> run typing
  where
    news seen = Kushim.transact ledger do
        Kushim.lookup branch >>= maybe Kushim.retry Kushim.at
        Kushim.query (foldMap Kushim.since seen) >>= \case
            [] -> Kushim.retry
            entries -> (entries,) <$> busy
    codeRun = Kushim.transact ledger do
        Kushim.lookup branch >>= mapM_ Kushim.at
        last' <- Kushim.query (Kushim.newest 1 (ofKind "told"))
        calls <- Kushim.query (foldMap (Kushim.since . (.ref)) last' <> ofKind "call")
        pure case map sourceOf (mapMaybe callIn calls) of
            [] -> "It has run no code since you last spoke."
            sources -> Text.intercalate "\n\n" sources
    isBy = \case
        Said (Just by) _ -> by == person
        _ -> False

-- | What an agent is at.
data Busy
    = -- | Its model is being asked.
      Answering
    | -- | Its code runs.
      Running
    deriving (Eq, Show)

-- | What the agent is at, and since when, unless it is done.
busy :: Transaction RO (Maybe (Busy, Moment))
busy =
    lastRequest >>= \case
        Nothing -> pure Nothing
        Just sent -> do
            ends <- Kushim.query (Kushim.links ".request" sent.ref <> ofKind ".answered")
            open <- (<>) <$> unanswered sent.ref <*> unfinished
            deaths <- Kushim.query (Kushim.since sent.ref <> ofKind ".died")
            pure case ends of
                _ | not (null deaths) -> Nothing
                [] -> (Answering,) <$> timeOf sent
                end : _
                    | Map.null open -> Nothing
                    | otherwise -> (Running,) <$> timeOf end

inProgress :: Busy -> NominalDiffTime -> Text
inProgress what long = (case what of Answering -> "thinking, "; Running -> "working, ") <> if seconds < 60 then Text.show seconds <> " s" else Text.show (seconds `div` 60) <> " min"
  where
    seconds = max 0 (floor long) :: Int

-- | An event, for a person.
data Line
    = -- | Words, of the agent if nobody else is named.
      Said (Maybe Text) Text
    | -- | What the agent does, in its own words.
      Does Text
    | -- | Why it can't answer.
      Trouble Text
    | -- | When what follows was.
      At Moment
    deriving (Eq, Show)

-- | What a person is shown of an event, if anything.
line :: Entry -> Maybe Line
line entry = case entry.event.kind of
    "told" -> Just (Said (known "by" entry) (textOf entry))
    "said" -> Just (Said Nothing entry.event.text)
    "thought" -> Does <$> firstSentence entry.event.text
    ".asked" -> Just (Said Nothing entry.event.text)
    ".failed" -> Just (Trouble (entry.event.text <> "\nIt tries again."))
    ".died" -> Just (Trouble entry.event.text)
    ".answered" | Just (Rejected why) <- endingOf entry -> Just (Trouble why)
    _ -> Nothing

-- | Without Markdown's stars, as the summaries of some models begin with a title.
firstSentence :: Text -> Maybe Text
firstSentence text = shortened . fst . Text.breakOn ". " . Text.strip . Text.filter (/= '*') <$> find (Text.any isAlphaNum) (Text.lines text)
  where
    shortened sentence
        | Text.length sentence > 100 = Text.stripEnd (Text.take 100 sentence) <> " …"
        | otherwise = Text.dropWhileEnd (== '.') sentence

-- | The lines of the events, with the time where it was another day or an hour had gone by. It takes and gives when something last happened, and when what was last shown did.
dated :: (Maybe Moment, Maybe Moment) -> [Entry] -> ((Maybe Moment, Maybe Moment), [Line])
dated before = fmap concat . mapAccumL next before
  where
    next (earlier, spoke) entry = case line entry of
        Nothing -> ((clock, spoke), [])
        Just shown -> ((clock, clock), [At at | Just at <- [clock], maybe True (apart at) spoke] <> [shown])
      where
        clock = timeOf entry <|> earlier
    apart at@(Moment here) before'@(Moment there) = diffUTCTime (instant at) (instant before') >= 3600 || ((/=) `on` localDay . zonedTimeToLocalTime) here there

-- | With the terminal's styles, if it has them.
written :: Bool -> Text -> Line -> Text
written styled agent = \case
    Said by text -> style styled "1" (maybe agent id by <> ":") <> " " <> text
    Does what -> style styled "2" ("  " <> what)
    Trouble why -> style styled "31" why
    At (Moment time) -> style styled "2" ("— " <> Text.pack (formatTime defaultTimeLocale "%A %-d %B, %H:%M" time) <> " —")

style :: Bool -> Text -> Text -> Text
style styled code text
    | styled = "\ESC[" <> code <> "m" <> text <> "\ESC[0m"
    | otherwise = text
