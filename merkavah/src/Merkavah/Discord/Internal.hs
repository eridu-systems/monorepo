-- | What "Merkavah.Discord" is made of, with the messages themselves in place of words of them.
module Merkavah.Discord.Internal (
    Account (..),
    account,
    tokenOf,
    Event (..),
    copyFrom,
    wakeWhen,
    pausedCall,
    wakeAfterSpeaking,
    pausedFollowUp,
    followsOwn,
    mentions,
    names,
    passing,
    passedOn,
    workingFor,
    unread,
    channels,
    talk,
    around,

    -- * Speaking
    say,
    reply,
    react,
    asBot,
    find,
    shortOf,
    findShown,
    files,
) where

import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Exception (displayException, throwIO)
import Control.Monad (filterM, forever, guard, unless, void, when)
import Data.Aeson (decodeStrictText)
import Data.Aeson.Text (encodeToLazyText)
import Data.ByteString qualified as ByteString
import Data.Char (isHexDigit)
import Data.Foldable (for_, toList, traverse_)
import Data.Functor ((<&>))
import Data.List qualified as List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Monoid (Any (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime, utcToZonedTime, zonedTimeToUTC, zonedTimeZone)
import Haskcord (Account (..), Action (..), Answered (..), Attachment (..), Channel (..), ChannelID, Event (..), Failure (TokenUnreadable), MessageID (..), Person (..), Ping (..), Typing (..), Upload (..), UserID, Who (Human, You), account)
import Haskcord qualified
import Kushim (Entry (..), Ledger, Mark (..), Mode (RO), Ref (..), Transaction, Where (..), ofKind)
import Kushim qualified
import Kushim.Stream (Stream (..), withStream)
import Merkavah.Agent hiding (wakeWhen)
import Merkavah.Channel.Internal (Served)
import Merkavah.Discord.Name (nameOf)
import Merkavah.Event (Ending (..), endingOf, known, linked, newEvent, ofKinds, woken)
import Merkavah.Feed.Source qualified as Source
import Merkavah.Inference (Stop (Finished))
import Merkavah.Listening (About (..), stretch)
import Merkavah.Listening qualified as Listening
import Merkavah.Projection (lastRequest)
import Merkavah.Standing (Doing (Working), Standing (..), standing)
import Merkavah.Viewing (viewed)
import Merkavah.Word (has, isWordIn, mayHave, word)
import System.Directory (XdgDirectory (XdgCache), createDirectoryIfMissing, getXdgDirectory, makeAbsolute)
import System.FilePath (takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import System.Timeout (timeout)

-- | Mirrors the account on a branch beside the agent's, and copies into the agent's what concerns it: each message that calls it, what was said in that channel for so long before, and what is said there for so long after that or after the agent's own words. A message that answers one the agent was never shown comes after that one. It also gets the reactions to its own messages, and the edits and deletions of those that it was shown. Meanwhile it is seen typing where it was called, until its turn ends.
--
-- What came while the agent was stopped is copied when it runs again, and what calls it then wakes it. An agent has one account.
copyFrom :: Account -> NominalDiffTime -> (Event -> Bool) -> Mark -> Agent
copyFrom bot window calls branch = Agent \ledger -> do
    token <- makeAbsolute bot.token
    let own = bot{token}
        Agent start = mirroring own branch <> passing window calls branch <> typing own branch
    start ledger

mirrorOf :: Mark -> Mark
mirrorOf branch = readerMark branch "discord"

mirroring :: Account -> Mark -> Agent
mirroring bot branch = Agent \ledger -> do
    let joined = newEvent ".discord-joined" [("mirror", (mirrorOf branch).name)] (Lazy.toStrict (encodeToLazyText bot))
    before <- onBranch ledger branch (Kushim.query (Kushim.newest 1 (ofKind ".discord-joined")))
    unless (map (.event) before == [joined]) (void (Kushim.transact ledger (Kushim.extend branch joined)))
    let trying last' = do
            failure <- Haskcord.mirror bot ledger (mirrorOf branch)
            unless (last' == Just failure) do
                hPutStrLn stderr ("not on Discord: " <> displayException failure)
                Listening.deaf ledger branch "Discord" (ofKind "discord") ("You aren't on Discord. " <> Text.pack (displayException failure))
            threadDelay case failure of
                TokenUnreadable _ -> 10_000_000
                _ -> 600_000_000
            trying (Just failure)
    trying Nothing

-- | The part of 'copyFrom' that copies.
passing :: NominalDiffTime -> (Event -> Bool) -> Mark -> Agent
passing window calls branch = Agent \ledger -> do
    let mirror = mirrorOf branch
        reader = readerMark mirror "passed-on"
    withStream (Kushim.follow ledger mirror reader (ofKind "discord")) \stream -> forever do
        next <- stream.next
        for_ (toList next) \entry -> for_ (Haskcord.happening entry.event) \this -> do
            past <- Kushim.transact ledger (recent (2 * window) entry.ref this)
            let events = passedOn window calls past this
                shownNow = [event.message | event <- events, isSaid event]
                hasSeen event = case event.what of
                    Edited{} -> (event.message `elem` shownNow ||) <$> wasShown ledger event.message
                    Deleted -> (event.message `elem` shownNow ||) <$> wasShown ledger event.message
                    _ -> pure True
            seen <- filterM hasSeen events
            answered <- concat <$> traverse (answeredBy ledger shownNow) (filter isSaid seen)
            viewed ledger [text | event <- answered <> seen, Said{text} <- [event.what]]
            Kushim.transact ledger do
                traverse_ (Kushim.extend branch . Haskcord.recorded) (List.nubBy (\one other -> one.message == other.message) answered <> seen)
                when (isSaid this && not (isOwn this) && this.message `notElem` shownNow) (Listening.missed branch this.channel.name (Haskcord.recorded this))
                Kushim.mark reader entry.ref
  where
    -- what the message answers, and what that answered, oldest first, back to what the agent was shown or said itself
    answeredBy ledger shownNow event = case event.what of
        Said{answers = Just answered}
            | answered.message `notElem` shownNow
            , not (isYou answered.by) -> do
                hasIt <- wasShown ledger answered.message
                mirrored <- onBranch ledger (mirrorOf branch) (Kushim.query (aboutMessage answered.message))
                case List.find isSaid (map snd (Haskcord.happened mirrored)) <|> asQuoted event answered of
                    Just one | not hasIt -> (<> [one]) <$> answeredBy ledger shownNow one
                    _ -> pure []
        _ -> pure []
    asQuoted event Answered{message, by, text = quoted} =
        quoted <&> \text -> Event{channel = event.channel, message, by, at = utcToZonedTime (zonedTimeZone event.at) (Haskcord.sentAt message), what = Said{text, answers = Nothing, forwarded = False, pings = Nothing, addressed = False, attachments = []}, before = Nothing}
    wasShown ledger message = not . null <$> onBranch ledger branch (Kushim.query (Kushim.newest 1 (aboutMessage message)))

-- | What happened to the message.
aboutMessage :: MessageID -> Where
aboutMessage (MessageID number) = Kushim.field ".message" (Text.show number) <> ofKind "discord"

-- | What happened in the event's channel for so long before it, oldest first.
recent :: NominalDiffTime -> Ref -> Event -> Transaction RO [Event]
recent window own this = Kushim.at own >> pagesTo own
  where
    pagesTo ref = do
        page <- filter ((/= ref) . (.ref)) <$> Kushim.query (Kushim.newest 101 (Kushim.upTo ref <> ofKind "discord"))
        let within = [one | (_, one) <- Haskcord.happened page, isWithin window one this]
        case page of
            oldest : _ | not (null within) -> (<> inChannel within) <$> pagesTo oldest.ref
            _ -> pure (inChannel within)
    inChannel = filter ((== this.channel.id) . (.channel.id))

-- | What the agent gets when something happens, itself and what it hasn't seen from before, oldest first, as 'Listening.passedOn' has it. Of reactions it gets those to its own messages.
passedOn :: NominalDiffTime -> (Event -> Bool) -> [Event] -> Event -> [Event]
passedOn window calls past this = filter concerns (Listening.passedOn window about past this)
  where
    about event = About{message = event.message, at = zonedTimeToUTC event.at, isSaid = isSaid event, isOwn = isOwn event, calls = calls event}
    concerns event =
        not (isOwn event) && case event.what of
            Reacted{to} -> isYou to
            Unreacted{to} -> isYou to
            _ -> True

isSaid :: Event -> Bool
isSaid event = case event.what of
    Said{} -> True
    _ -> False

isOwn :: Event -> Bool
isOwn event = isYou event.by

isYou :: Maybe Person -> Bool
isYou = maybe False ((== You) . (.who))

-- | Whether the first came no longer than that before the second.
isWithin :: NominalDiffTime -> Event -> Event -> Bool
isWithin window earlier later = zonedTimeToUTC later.at `diffUTCTime` zonedTimeToUTC earlier.at < window

-- | Has the agent act on what calls it once its sender has paused, so that it answers a burst of messages once: two seconds after the last of them, if they aren't typing the next, and at most a minute after the call. If a turn that went on anyway has read them all by then, none is started, and @.\@alice@ starts none.
wakeWhen :: (Event -> Bool) -> Mark -> Agent
wakeWhen called branch = Agent \ledger -> forever do
    (end, ()) <- awaitOn ledger branch (guard . not . null <$> bursts calls)
    getCurrentTime >>= Kushim.transact ledger . pausedCall calls branch >>= \case
        Just call -> void (appendAfter ledger branch end (void (Kushim.extend branch (woken call))))
        Nothing -> threadDelay 500_000
  where
    calls event = called event && not (isQuiet event.what)
    isQuiet = \case
        Said{pings} -> pings == Just Quiet
        _ -> False

-- | A call that is to wake the agent of the branch at the time, as its sender has paused by then.
pausedCall :: (Event -> Bool) -> Mark -> UTCTime -> Transaction RO (Maybe Ref)
pausedCall calls branch time = do
    isTyping <- typingAt branch time
    waiting <- reading branch (bursts calls)
    pure ((.call) <$> List.find (\burst -> time `diffUTCTime` burst.called > 60 || time `diffUTCTime` burst.latest > 2 && not (isTyping burst.from)) waiting)

-- | Whether somebody is typing in a channel at the time.
typingAt :: Mark -> UTCTime -> Transaction RO ((ChannelID, UserID) -> Bool)
typingAt branch time = do
    typings <- reading (mirrorOf branch) (typingSince <$> Kushim.query (Kushim.newest 100 mempty))
    pure \from -> maybe False (\typed -> time `diffUTCTime` typed <= 10) (Map.lookup from typings)

reading :: (Monoid a) => Mark -> Transaction RO a -> Transaction RO a
reading mark query = Kushim.lookup mark >>= foldMap (\end -> Kushim.at end >> query)

-- | Has the agent act on what is said to nobody in a channel where it was the last agent to speak, no longer ago than this, once the sender has paused for ten seconds. If a turn that went on anyway has read it by then, none is started.
wakeAfterSpeaking :: NominalDiffTime -> Mark -> Agent
wakeAfterSpeaking window branch = Agent \ledger -> forever do
    began <- getCurrentTime
    (end, ()) <- awaitOn ledger branch (guard . not . null <$> followUps window branch began)
    getCurrentTime >>= Kushim.transact ledger . pausedFollowUp window branch >>= \case
        Just this -> void (appendAfter ledger branch end (Kushim.extend branch (uncalled this) >>= void . Kushim.extend branch . woken))
        Nothing -> threadDelay 500_000
  where
    uncalled this = newEvent "uncalled" [("in", this.channel.name)] "Nobody called you, but you spoke last there before this. Saying nothing is the usual outcome. Speak or react if you have something that the room would miss."

-- | A message that is to wake the agent of the branch at the time though it calls nobody, as its sender has paused by then.
pausedFollowUp :: NominalDiffTime -> Mark -> UTCTime -> Transaction RO (Maybe Event)
pausedFollowUp window branch time = do
    isTyping <- typingAt branch time
    List.find (\this -> time `diffUTCTime` zonedTimeToUTC this.at > 10 && not (any (\person -> isTyping (this.channel.id, person.id)) this.by)) <$> followUps window branch time

-- | The last message of each channel, if no turn has read it or is about to, and it follows the agent's words.
followUps :: NominalDiffTime -> Mark -> UTCTime -> Transaction RO [Event]
followUps window branch time = do
    fresh <- reading branch do
        turn <- Kushim.query (Kushim.newest 1 (ofKinds [".request", ".woken"]))
        Haskcord.happened <$> Kushim.query (foldMap (Kushim.since . (.ref)) turn <> ofKind "discord")
    filterM isLast (Map.elems (Map.fromList [(this.channel.id, this) | (_, this) <- fresh, isSaid this]))
  where
    isLast this =
        getAny <$> reading (mirrorOf branch) do
            latest <- Kushim.query (Kushim.newest 1 (sayingsIn this.channel.name))
            Any . or <$> traverse (\entry -> (\past -> is ((== this.message) . (.message)) entry && followsOwn window time past this) <$> recent window entry.ref this) latest

-- | Whether the message and those that its sender sent just before it are to nobody, and the last other agent to speak before them was this one, no longer than the window before the time. The past is what happened in the channel, oldest first.
followsOwn :: NominalDiffTime -> UTCTime -> [Event] -> Event -> Bool
followsOwn window time past this = any (\one -> isOwn one && time `diffUTCTime` zonedTimeToUTC one.at < window) (listToMaybe earlier) && not (any isToSomebody burst)
  where
    (since, earlier) = break (\one -> one.by /= this.by && ((.who) <$> one.by) /= Just Human) (reverse (filter isSaid past))
    same = filter ((== this.by) . (.by)) since
    burst = this : map fst (takeWhile (uncurry (isWithin 60)) (zip same (this : same)))
    isToSomebody one = case one.what of
        Said{answers, pings, addressed} -> addressed || isJust answers || isJust pings
        _ -> False

-- | What somebody said in a channel from a call on that the agent hasn't acted on: its last call, when the first was, and when the last message was.
data Burst = Burst {from :: (ChannelID, UserID), call :: Ref, called, latest :: UTCTime}

-- | Those with something that no request has.
bursts :: (Event -> Bool) -> Transaction RO [Burst]
bursts calls = do
    request <- lastRequest
    read' <- maybe (pure []) (\entry -> Haskcord.happened <$> Kushim.query (Kushim.newest 100 (Kushim.upTo entry.ref <> ofKind "discord"))) request
    fresh <- Haskcord.happened <$> Kushim.query (foldMap (Kushim.since . (.ref)) request <> ofKind "discord")
    acted <- mapMaybe (linked ".by") <$> Kushim.query (Kushim.newest 100 (ofKind ".woken"))
    let bySender = Map.fromListWith (flip (<>)) [((this.channel.id, person.id), [(ref, this)]) | (ref, this) <- read' <> fresh, isSaid this, Just person <- [this.by]]
        new = Set.fromList (map fst fresh)
    pure
        [ Burst{from, call = fst (NonEmpty.last pending), called = instantOf (NonEmpty.head pending), latest = instantOf (last said)}
        | (from, said) <- Map.toList bySender
        , fst (last said) `Set.member` new
        , let isOpen (ref, this) = calls this && (ref `Set.member` new || instantOf (last said) `diffUTCTime` instantOf (ref, this) < 60)
        , Just pending <- [NonEmpty.nonEmpty (filter isOpen (takeWhileEnd ((`notElem` acted) . fst) said))]
        ]
  where
    instantOf (_, this) = zonedTimeToUTC this.at
    takeWhileEnd test = reverse . takeWhile test . reverse

-- | When each last typed who has sent nothing in the channel since.
typingSince :: [Entry] -> Map (ChannelID, UserID) UTCTime
typingSince = List.foldl' note Map.empty
  where
    note typists entry
        | Just Typing{channel, by, at} <- Haskcord.typing entry.event = Map.insert (channel, by) (zonedTimeToUTC at) typists
        | Just this@Event{channel, by = Just person} <- Haskcord.happening entry.event, isSaid this = Map.delete (channel.id, person.id) typists
        | otherwise = typists

-- | Whether it is a message that is addressed to the agent: a direct message, a mention of it or of a role it has, or a reply to it that pings.
mentions :: Event -> Bool
mentions event = case event.what of
    Said{pings} -> isJust pings
    _ -> False

-- | Whether it is a message with the name in it, as a word.
names :: Text -> Event -> Bool
names name event = case event.what of
    Said{text} -> name `isWordIn` text
    _ -> False

-- | The newest message that woke the agent and that it hasn't finished a turn on, whatever else has woken it since.
workingFor :: Transaction RO (Maybe Event)
workingFor = do
    wakes <- reverse <$> Kushim.query (Kushim.newest 50 (ofKind ".woken"))
    causes <- traverse (\wake -> map (\(_, event) -> (wake.ref, event)) . Haskcord.happened <$> traverse Kushim.get (toList (linked ".by" wake))) wakes
    case concat causes of
        [] -> pure Nothing
        (wake, event) : _ -> do
            since <- Kushim.query (Kushim.since wake <> ofKinds [".request", ".answered", "call"])
            let requests = [entry.ref | entry <- since, entry.event.kind == ".request"]
                called = mapMaybe (linked ".request") (filter ((== "call") . (.event.kind)) since)
                isLast entry = endingOf entry == Just (Stopped Finished) && maybe False (\request -> request `elem` requests && request `notElem` called) (linked ".request" entry)
            pure (if any isLast since then Nothing else Just event)

-- | Shows the agent typing in the channel of the message that woke it last, while its turn goes on.
--
-- Discord ends that by itself after ten seconds, and when the agent says something. It is shown again three seconds after that, if the turn hasn't ended by then: nothing can take it back.
typing :: Account -> Mark -> Agent
typing bot branch = Agent \ledger -> forever do
    (_, cause) <- awaitOn ledger branch working
    said <- onBranch ledger (mirrorOf branch) (saidIn cause.channel.id)
    void (Haskcord.showTyping bot cause.channel.id)
    spoke <- timeout 8_000_000 (awaitOn ledger (mirrorOf branch) ((\newest -> if newest == said then Nothing else Just ()) <$> saidIn cause.channel.id))
    when (isJust spoke) (threadDelay 3_000_000)
  where
    working = do
        cause <- workingFor
        end <- Kushim.query (Kushim.newest 1 mempty)
        doing <- maybe (pure Nothing) (standing (const False) . (.ref)) (cause >> listToMaybe end)
        pure (if ((.doing) <$> doing) == Just Working then cause else Nothing)
    -- the newest of the agent's own words there
    saidIn channel = take 1 . reverse . map fst . filter (\(_, this) -> isSaid this && isOwn this && this.channel.id == channel) . Haskcord.happened <$> Kushim.query (Kushim.newest 200 (ofKind "discord"))

-- | Says the text, which is Markdown, with the files, in the channel or to the person: @#general@, @\@alice@. Gives the names of the messages that it took. A name after an @\@@ pings its owner.
say :: Ledger -> Mark -> Text -> Text -> [Upload] -> IO [Text]
say ledger branch place text uploads = do
    bot <- joinedOn ledger branch
    Haskcord.say bot place text uploads >>= fmap named . accepted

-- | 'say', in answer to the message, which pings who sent it.
reply :: Ledger -> Mark -> Event -> Text -> [Upload] -> IO [Text]
reply ledger branch event text uploads =
    asBot ledger branch event (\bot answered -> Haskcord.reply bot answered text uploads) <&> named

-- | Reacts to the message with an emoji, or one of the server's, @":blob:"@.
react :: Ledger -> Mark -> Event -> Text -> IO ()
react ledger branch event emoji = asBot ledger branch event \bot message -> Haskcord.react bot message emoji

named :: [MessageID] -> [Text]
named = map (word . nameOf)

-- | Does something with a message as the agent's bot: @asBot ledger branch message Haskcord.delete@.
asBot :: Ledger -> Mark -> Event -> (Account -> Event -> IO (Either Failure a)) -> IO a
asBot ledger branch event action = joinedOn ledger branch >>= \bot -> action bot event >>= accepted

-- | The newest message with the words in it, by the agent itself or by others: one that the agent was shown, or any on its account, as its own messages are. The name that a message has in the memory finds it too, among the last thousand events, and so does the one that a "feed" event has for it.
find :: Bool -> Ledger -> Mark -> Text -> IO (Maybe Event)
find own ledger branch words' =
    findShown own ledger branch words' >>= \case
        Just message -> pure (Just message)
        Nothing -> joinedMirror ledger branch >>= maybe (pure Nothing) (\mirror -> if Text.length words' == 8 && Text.all isHexDigit words' then byName mirror Nothing else (<|>) <$> among mirror (Kushim.newest 1000 happenings) <*> among mirror (Kushim.newest 100 (happenings <> mayHave words')))
  where
    -- a thousand at a time, as most are new
    byName mirror before = do
        page <- onBranch ledger mirror (Kushim.query (Kushim.newest 1000 (foldMap Kushim.upTo before <> happenings)))
        case (List.find (\event -> isSaid event && shortOf event.message == words') (map snd (Haskcord.happened page)), listToMaybe page) of
            (Nothing, Just oldest) | Just oldest.ref /= before -> byName mirror (Just oldest.ref)
            (found, _) -> pure found
    among mirror condition = newestWith own words' <$> onBranch ledger mirror (Kushim.query condition)

-- | 'find' among those that the agent was shown alone.
findShown :: Bool -> Ledger -> Mark -> Text -> IO (Maybe Event)
findShown own ledger branch words' = newestWith own words' <$> onBranch ledger branch (Kushim.query (ofKind "discord"))

newestWith :: Bool -> Text -> [Entry] -> Maybe Event
newestWith own words' entries = List.find (\event -> isOwn event == own && (has words' (textOf event) || isSaid event && word (nameOf event.message) == Text.takeWhile (/= '-') words')) (reverse (map snd (Haskcord.happened entries)))

-- | The branch that mirrors the agent's account, which a fork reads too.
joinedMirror :: Ledger -> Mark -> IO (Maybe Mark)
joinedMirror ledger branch = (\joined -> Mark <$> (listToMaybe joined >>= known "mirror")) <$> onBranch ledger branch (Kushim.query (Kushim.newest 1 (ofKind ".discord-joined")))

-- | The newest fifty messages of the place that the agent wasn't shown and that came after those that this gave it before, oldest first, with their edits and deletions.
unread :: Ledger -> Mark -> Text -> IO [Entry]
unread ledger branch place = do
    mirror <- joinedMirror ledger branch >>= maybe (ioError (userError "you aren't on Discord")) pure
    shown <- messagesIn <$> onBranch ledger branch (Kushim.query happenings)
    new <- Listening.sinceRead ledger branch place
    (isKnown, messages, changes) <- Kushim.transact ledger do
        Kushim.lookup mirror >>= traverse_ Kushim.at
        anything <- Kushim.query (Kushim.newest 1 there)
        messages <- Listening.newestFifty (new <> there) (is \this -> isSaid this && not (isOwn this) && this.message `Set.notMember` shown)
        (not (null anything),messages,) <$> changesTo place messages
    unless isKnown (ioError (userError ("you know of nothing in " <> Text.unpack place)))
    let found = messages <> changes
    viewed ledger (map (.event.text) found)
    for_ (NonEmpty.nonEmpty messages) (Listening.hasRead ledger branch place)
    pure found
  where
    there = happeningIn place

-- | The conversation that the message is part of, oldest first, with its edits and deletions.
around :: Ledger -> Mark -> Event -> IO [Entry]
around ledger branch event = do
    mirror <- joinedMirror ledger branch >>= maybe (ioError (userError "you aren't on Discord")) pure
    (messages, changes) <- onBranch ledger mirror do
        own <- Kushim.query (Kushim.newest 1 (sayingsIn event.channel.name <> aboutMessage event.message))
        messages <- foldMap (\this -> stretch <$> Kushim.query (Kushim.newest 60 (Kushim.upTo this.ref <> there)) <*> Kushim.query (Kushim.oldest 60 (Kushim.since this.ref <> there))) own
        (messages,) <$> changesTo event.channel.name messages
    when (null messages) (ioError (userError "what was said around it isn't known"))
    viewed ledger (map (.event.text) (messages <> changes))
    Listening.hasOpened ledger branch messages
    pure (messages <> changes)
  where
    there = sayingsIn event.channel.name

-- | The messages of the place, without what happened to them.
sayingsIn :: Text -> Where
sayingsIn place = happeningIn place <> Where "header ->> '$.did' IS NULL" []

happenings :: Where
happenings = ofKind "discord"

happeningIn :: Text -> Where
happeningIn place = Kushim.field "in" place <> happenings

is :: (Event -> Bool) -> Entry -> Bool
is test entry = maybe False test (Haskcord.happening entry.event)

messagesIn :: [Entry] -> Set.Set MessageID
messagesIn = Set.fromList . map ((.message) . snd) . Haskcord.happened

-- | The edits and deletions of the messages, which are of the place and oldest first.
changesTo :: Text -> [Entry] -> Transaction RO [Entry]
changesTo place messages = filter (is \this -> isChange this && this.message `Set.member` chosen) <$> foldMap (\first -> Kushim.query (Kushim.since first.ref <> happeningIn place)) (listToMaybe messages)
  where
    chosen = messagesIn messages
    isChange this = case this.what of
        Edited{} -> True
        Deleted -> True
        _ -> False

-- | The channels of these names on the agent's account, for 'Merkavah.Feed.writeFeed', which never has a direct message.
channels :: [Text] -> Source.Source
channels places = Source.Source{name = "discord", opened = \ledger _ use -> use ledger, channels = \branch -> pure (Map.fromList [(place, channelOn (mirrorOf branch) place) | place <- places])}
  where
    channelOn mirror place = Source.Channel{branch = mirror, own = happeningIn place <> Where "header ->> '$.\".server\"' IS NOT NULL AND coalesce(header ->> '$.did', '') NOT IN ('reacted', 'unreacted')" [], shownAs}
    shownAs entry = pure entry.event{Kushim.header = foldMap (Map.singleton "name" . shortOf . (.message)) (Haskcord.happening entry.event) <> Map.delete "in" entry.event.header, Kushim.body = Kushim.Text (Haskcord.inWords entry.event.text)}

-- | The start of its name, by which 'find' finds it.
shortOf :: MessageID -> Text
shortOf message = let Ref hash = nameOf message in Text.take 8 hash

-- | Where 'Merkavah.Feed.feed' finds folds, of which there are none on the agent's account.
talk :: Maybe Served
talk = Nothing

textOf :: Event -> Text
textOf event = case event.what of
    Said{text} -> Haskcord.inWords text
    Edited{text} -> text
    _ -> ""

-- | Fetches the message's files, and gives where they are.
files :: Ledger -> Mark -> Event -> IO [FilePath]
files ledger branch event = do
    found <- asBot ledger branch event Haskcord.files
    cache <- getXdgDirectory XdgCache "merkavah"
    let directory = cache </> "files" </> Text.unpack (word (nameOf event.message))
    createDirectoryIfMissing True directory
    traverse (\(number, (file, bytes)) -> let path = directory </> show number <> "-" <> takeFileName (Text.unpack file.name) in path <$ ByteString.writeFile path bytes) (zip [1 :: Int ..] found)

accepted :: Either Failure a -> IO a
accepted = either throwIO pure

-- | The file of its bot's token, if the agent is on Discord.
tokenOf :: Ledger -> Mark -> IO (Maybe FilePath)
tokenOf ledger branch = fmap (.token) <$> joinedAs ledger branch

-- | The account that the agent is on Discord with, for its statements and forks.
joinedOn :: Ledger -> Mark -> IO Account
joinedOn ledger branch = joinedAs ledger branch >>= maybe (ioError (userError "you aren't on Discord")) pure

joinedAs :: Ledger -> Mark -> IO (Maybe Account)
joinedAs ledger branch = (\joined -> listToMaybe joined >>= decodeStrictText . (.event.text)) <$> onBranch ledger branch (Kushim.query (Kushim.newest 1 (ofKind ".discord-joined")))
