-- | An agent's memory: summaries of its past, and summaries of those, which its requests show in the place of what no longer fits.
--
-- Meant to be imported qualified, as @Folding@.
module Merkavah.Memory.Folding (past, writeFolds, writeFoldsBy, telling, pastUntilFull, foldWhenFull, isFoldBranch, foldMessages, unfolded) where

import Control.Applicative ((<|>))
import Control.Concurrent.Async (mapConcurrently)
import Control.Exception (throwIO)
import Control.Monad (forever, join, void, when)
import Data.Aeson.Text (encodeToLazyText)
import Data.Foldable (toList)
import Data.List (dropWhileEnd, find, partition)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Time (LocalTime, defaultTimeLocale, formatTime, parseTimeM)
import Haskcord qualified
import Kushim (Entry (..), Event (..), Ledger, Mark (..), Mode (..), Ref (..), SQLData (..), Transaction, ofKind)
import Kushim qualified
import Merkavah.Agent
import Merkavah.Conversation (send)
import Merkavah.Event
import Merkavah.Fork (nameOf)
import Merkavah.Inference (Stop (Refused))
import Merkavah.Memory.Cut (Node (..), Stretch (..), begins, cut, fitting, prices, size)
import Merkavah.Model (Model (..))
import Merkavah.Moment (now, sleep)
import Merkavah.Moment qualified as Moment
import Merkavah.Picture (naming)
import Merkavah.Projection
import Merkavah.View (estimate)
import Merkavah.Viewing (narrowed)
import System.IO (hPutStrLn, stderr)

-- | The branch as the model sees it: the newest 30,000 tokens raw, and before that what "Merkavah.Memory.Cut" chooses. It grows during a turn. When one begins, something that is older by now may be told by a fold, from where on the request is new to the model's cache: so an agent forgets a little at a time.
--
-- The folds that come first are in the system prompt, whose end the API's cache keeps.
past :: Model -> Projection
past = pastWith False

-- | 'past', but all raw until the context is full. Then it waits for the folds that it needs, which 'foldWhenFull' has to be there to write, and is made anew with them.
pastUntilFull :: Model -> Projection
pastUntilFull = pastWith True

pastWith :: Bool -> Model -> Projection
pastWith untilFull model = \case
    [] -> do
        full <- isFull model
        missing <- if untilFull && full then needed model else pure []
        when (not (null missing)) Kushim.retry
        memory <- remember
        room <- if untilFull && not full then pure model.limit else roomIn model
        showNodes memory (fitting room prices (recentTokens model) (pastOf memory))
    own ->
        lastRequest >>= \case
            Nothing -> pure own
            Just request' -> do
                new <- Kushim.query (Kushim.since request'.ref)
                let grown = own <> showStretch new
                if untilFull || ".woken" `notElem` map (.event.kind) new
                    then pure grown
                    else do
                        memory <- remember
                        let whole = pastOf memory
                        shown' <- shownIn memory whole own
                        let (count, nodes) = cutting model [(node, estimate entries) | (node, entries) <- shown'] whole
                            kept = concatMap snd (take count shown')
                        if count == length shown' && length (concatMap snd shown') == length own
                            then pure grown
                            else (kept <>) <$> showNodes memory nodes

-- | Half of the limit, in tokens as they are estimated, by what the model counted of the last request.
roomIn :: Model -> Transaction RO Int
roomIn model = do
    before <- previousRequest
    used <- maybe (pure Nothing) (counted . (.last)) before
    let half = model.limit `div` 2
    pure case (before, used) of
        (Just session, Just count) -> half * estimate session.shown `div` max 1 count
        _ -> half

-- | Whether the next request would be over the limit if it were the last one and what came since. While that is being answered, none is next.
isFull :: Model -> Transaction RO Bool
isFull model =
    previousRequest >>= \case
        Nothing -> pure False
        Just session -> do
            tokens <- fromMaybe (estimate session.shown) <$> counted session.last
            new <- filter ((`notElem` outputKinds) . (.event.kind)) <$> Kushim.query (Kushim.since session.last)
            ends <- Kushim.query (Kushim.links ".request" session.last <> ofKind ".answered")
            pure (not (null ends) && tokens + estimate (showStretch new) > model.limit)

cutting :: Model -> [(Node Folded Stretch, Int)] -> [Node Folded Stretch] -> (Int, [Node Folded Stretch])
cutting model shownNow whole = cut prices (recentTokens model) whole shownNow

recentTokens :: Model -> Int
recentTokens model = min 30_000 (model.limit `div` 4)

isFold :: Node name stretch -> Bool
isFold = \case
    Fold{} -> True
    Raw _ -> False

-- | The memory as a tree, whose stretches are numbered from the oldest.
pastOf :: Memory -> [Node Folded Stretch]
pastOf memory = map node memory.tops <> [Raw Stretch{start, tokens = estimate (withoutThoughts (showStretch stretch))} | (start, stretch) <- recentStretches memory]
  where
    node fold = Fold{name = fold, level = fold.level, tokens = estimate [memory.entries Map.! fold.ref], children = under fold}
    under fold = case fold.covers of
        Events{stretches} -> let first = firstOf Map.! fold.ref in NonEmpty.zipWith (\start tokens -> Raw Stretch{start, tokens}) (first :| [first + 1 ..]) stretches
        Folds refs -> node . (memory.folds Map.!) <$> refs
    firstOf = Map.fromList [(leaf.ref, first) | (first, leaf) <- numbered memory]

-- | The leaves, each with the number of its first stretch.
numbered :: Memory -> [(Int, Folded)]
numbered memory = zip (scanl (+) 0 (map (length . stretchesIn) memory.leaves)) memory.leaves

recentStretches :: Memory -> [(Int, [Entry])]
recentStretches memory = zip [sum (map (length . stretchesIn) memory.leaves) ..] memory.recent

-- | The events that show the nodes.
showNodes :: Memory -> [Node Folded Stretch] -> Transaction RO [Entry]
showNodes memory nodes = concat <$> traverse shownAs nodes
  where
    shownAs = \case
        Fold{name} -> pure [memory.entries Map.! name.ref]
        Raw stretch -> Map.findWithDefault (pure []) stretch.start raw
    -- a leaf is opened as a whole, so its first stretch shows it all
    raw = Map.fromList ([(first, withoutThoughts <$> showLeaf leaf) | (first, leaf) <- numbered memory] <> [(start, pure entries) | (start, entries) <- thoughtlessButLast [(start, showStretch stretch) | (start, stretch) <- recentStretches memory]])
    thoughtlessButLast = \case
        [] -> []
        [newest] -> [newest]
        (start, earlier) : after -> (start, withoutThoughts earlier) : thoughtlessButLast after

-- | The nodes that the events show, each with its events, up to the first that isn't of this memory.
--
-- A fold stands for what it covers, and not for the stretch in which it was written, which is why it's looked for only among what a stretch shows.
shownIn :: Memory -> [Node Folded Stretch] -> [Entry] -> Transaction RO [(Node Folded Stretch, [Entry])]
shownIn memory whole entries = do
    let named = Set.fromList (map (.ref) entries)
        visible node = case node of
            Fold{name, children}
                | name.ref `Set.member` named -> ([(name.ref, node)], [])
                | name.level == 1 -> ([], [(name, node)])
                | otherwise -> foldMap visible children
            Raw _ -> mempty
        (folds, open) = foldMap visible whole
    ofLeaves <- traverse (\(leaf, node) -> map (\entry -> (entry.ref, Left (leaf.ref, node))) <$> showLeaf leaf) open
    let places = Map.fromList ([(ref, Left (ref, node)) | (ref, node) <- folds] <> concat ofLeaves <> [(entry.ref, Right (Raw Stretch{start, tokens = 0})) | (start, stretch) <- recentStretches memory, entry <- showStretch stretch])
        grouped = NonEmpty.groupBy (\(one, _) (other, _) -> samePlace one other) (takeWhileJust [(,entry) <$> Map.lookup entry.ref places | entry <- entries])
        samePlace one other = case (one, other) of
            (Left (ref, _), Left (ref', _)) -> ref == ref'
            (Right node, Right node') -> begins node == begins node'
            _ -> False
        -- a leaf that is open counts as raw
        nodeOf = \case
            Left (_, node@Fold{name}) | name.ref `Set.notMember` named -> Raw Stretch{start = foldl' (\_ stretch -> stretch.start) 0 (toList node), tokens = 0}
            Left (_, node) -> node
            Right node -> node
    pure [(nodeOf (fst (NonEmpty.head group)), map snd (toList group)) | group <- grouped]
  where
    takeWhileJust = foldr (\found rest -> maybe [] (: rest) found) []

-- | The folds of a branch, oldest first, and what none covers yet.
data Memory = Memory
    { entries :: Map Ref Entry
    , folds :: Map Ref Folded
    , leaves :: [Folded]
    , tops :: [Folded]
    -- ^ Those that no other fold covers.
    , recent :: [[Entry]]
    }

remember :: Transaction RO Memory
remember = do
    written' <- Kushim.query (ofKind "folded")
    let all' = mapMaybe foldedIn written'
    leaves <- lastTelling (filter ((== 1) . (.level)) all')
    let order = Map.fromList (zip (map (.ref) leaves) [0 :: Int ..])
        -- the folds of folds that are all there, by their first leaf
        there = foldl' (\found fold -> maybe found (\first -> Map.insert fold.ref (first, fold) found) (firstLeaf found fold)) mempty all'
        firstLeaf found fold = case fold.covers of
            Events{} -> Map.lookup fold.ref order
            Folds refs -> NonEmpty.head <$> traverse (fmap fst . (`Map.lookup` found)) refs
        written = [fold | fold <- all', fold.ref `Map.member` there]
        covered = Set.fromList (concat [toList refs | Folded{covers = Folds refs} <- written])
        tops = map snd (Map.toAscList (Map.fromList [there Map.! fold.ref | fold <- written, fold.ref `Set.notMember` covered]))
        end = listToMaybe [last' | Folded{covers = Events{last = last'}} <- reverse leaves]
    events <- Kushim.query (maybe mempty Kushim.since end)
    pure Memory{entries = Map.fromList [(entry.ref, entry) | entry <- written'], folds = snd <$> there, leaves, tops, recent = split events}

-- | The leaves by what they cover, oldest first. One that covers something again takes the place of those written of it before, so a part of the past can be told anew by appending its leaves, all at once.
lastTelling :: [Folded] -> Transaction RO [Folded]
lastTelling leaves = do
    ends <- Kushim.query (Kushim.Where "ref IN (SELECT value FROM json_each(?))" [SQLText (Lazy.toStrict (encodeToLazyText [ref | Folded{covers = Events{first = Ref first, last = Ref end}} <- leaves, ref <- [first, end]]))])
    let places = Map.fromList (zip (map (.ref) ends) [0 :: Int ..])
        placed leaf = case leaf.covers of
            Events{first, last = end} -> (,,leaf) <$> Map.lookup first places <*> Map.lookup end places
            Folds _ -> Nothing
        tell earlier (start, end, leaf) =
            let (before, rest) = Map.spanAntitone (< start) earlier
                upTo = case Map.lookupMax before of
                    Just (other, (otherEnd, _)) | otherEnd >= start -> Map.delete other before
                    _ -> before
             in Map.insert start (end, leaf) (upTo <> Map.dropWhileAntitone (<= end) rest)
    pure (map snd (Map.elems (foldl' tell mempty (mapMaybe placed leaves))))

-- | The events by the request that they followed: each stretch has a request, its answer, the calls' answers and what else happened until the next.
split :: [Entry] -> [[Entry]]
split events = case break isRequest events of
    (before, after) -> [before | not (null before)] <> map toList (NonEmpty.groupBy (\_ entry -> not (isRequest entry)) after)
  where
    isRequest entry = entry.event.kind == ".request"

stretchesIn :: Folded -> [Int]
stretchesIn fold = case fold.covers of
    Events{stretches} -> toList stretches
    Folds _ -> []

-- | What of the events a model may see. What it said in answer to a request comes together, before what happened as it did.
showStretch :: [Entry] -> [Entry]
showStretch entries = answer <> others
  where
    (answer, others) = partition (isJust . linked ".request") (filter (\entry -> not (isHidden entry) && entry.event.kind /= "folded") entries)

showLeaf :: Folded -> Transaction RO [Entry]
showLeaf fold = concatMap showStretch . split <$> leafEvents fold

leafEvents :: Folded -> Transaction RO [Entry]
leafEvents fold = case fold.covers of
    Events{first, last = end} -> Kushim.query (Kushim.from first <> Kushim.upTo end)
    Folds _ -> pure []

-- | A model needs its thoughts back only while it works on what it thought them for.
withoutThoughts :: [Entry] -> [Entry]
withoutThoughts = filter ((/= "thought") . (.event.kind))

-- | Has the model write the folds: of each 3,000 tokens or so, and of each six folds of a level, all of up to 2,000 tokens, as Connectome does. So the first loses little, and what is older fades.
--
-- Whoever writes one is a fork of the agent, asked right after what the fold covers, in the context that the model's cache has.
writeFolds :: Model -> Mark -> Agent
writeFolds = writeFoldsBy telling

-- | 'writeFolds', by what the agent itself wants to be asked for in the place of 'telling'. What it covers and how long it may be is said around that.
writeFoldsBy :: Text -> Model -> Mark -> Agent
writeFoldsBy how model branch = Agent \ledger -> forever do
    (_, due) <- awaitOn ledger branch dueFold
    fold <- write how model ledger branch due
    void (Kushim.transact ledger (Kushim.extend branch fold))

-- | Writes the folds that 'pastUntilFull' waits for, all at once, and no others: a conversation that ends before it is full has none.
foldWhenFull :: Model -> Mark -> Agent
foldWhenFull model branch = Agent \ledger -> forever do
    (_, due) <- awaitOn ledger branch do
        full <- isFull model
        if full then NonEmpty.nonEmpty <$> needed model else pure Nothing
    folds <- mapConcurrently (write telling model ledger branch) due
    -- together, as each covers what follows the one before it
    Kushim.transact ledger (mapM_ (Kushim.extend branch) folds)

-- | Folds the messages of a branch that no agent works on, if a fold of them or of six folds is due, and says whether one was. The model has the instructions, and is asked for what the text says. The messages since the last fold are due once the function gives what is shown of them.
--
-- Where another branch has a fold after the same event, the branch goes on from that.
foldMessages :: Text -> Text -> Model -> ([Entry] -> Maybe [Entry]) -> Ledger -> Mark -> IO Bool
foldMessages instructions how model shownOf ledger branch = do
    prompted <- Kushim.transact ledger (Kushim.append Nothing (part "prompt" instructions) >>= Kushim.get)
    due <-
        Kushim.transact ledger $
            Kushim.lookup branch
                >>= fmap join . traverse \end -> do
                    Kushim.at end
                    memory <- remember
                    let session = Session{last = end, model = model.name, tools = [], toolRefs = [], effort = model.effort, at = Nothing, shown, base = length shown}
                        shown = prompted : latestFolds
                        latestFolds = map ((memory.entries Map.!) . (.ref)) (latest memory)
                    pure ((end,) <$> ((\one -> one{asked = question}) <$> merging "These are folds of the channel:" session memory <|> messagesOf session (concatMap showStretch memory.recent)))
    case due of
        Nothing -> pure False
        Just (end, one) -> do
            there <- Kushim.transact ledger (Kushim.query (covering one.covers <> ofKind "folded"))
            fold <- case find ((== Just end) . (.parent)) there of
                Just fold -> pure fold.ref
                Nothing -> write how model ledger branch one >>= Kushim.transact ledger . Kushim.append (Just end)
            True <$ Kushim.transact ledger (Kushim.mark branch fold)
  where
    -- a request needs a message that isn't the system's
    question = newEvent "asked" []
    covering = \case
        Events{last = end} -> Kushim.links ".last" end
        Folds refs -> Kushim.links ".folds" (NonEmpty.last refs)
    messagesOf session messages = do
        events <- NonEmpty.nonEmpty messages
        shown <- shownOf messages
        let times = map Moment.shown (mapMaybe timeOf messages)
            (from, to) = (listToMaybe times, listToMaybe (reverse times))
            end = (NonEmpty.last events).ref
        Just Due{level = 1, covers = Events{first = (NonEmpty.head events).ref, last = end, stretches = pure (estimate messages)}, from, to, place = end, session, context = session.shown <> shown, prompt = foldPrompt from to "These were the newest messages of the channel.", asked = question, instead = "(There is no fold of this: the model gave none.)"}

-- | The messages of the branch since its last fold.
unfolded :: Transaction RO [Entry]
unfolded = concatMap showStretch . (.recent) <$> remember

-- | The folds that none covers, with those that have one of the newest six leaves under them opened.
latest :: Memory -> [Folded]
latest memory = concatMap opened memory.tops
  where
    newest = Set.fromList (map (.ref) (take 6 (reverse memory.leaves)))
    opened fold = case fold.covers of
        Folds refs | any isNewest children -> concatMap opened children where children = map (memory.folds Map.!) (toList refs)
        _ -> [fold]
    isNewest fold = case fold.covers of
        Events{} -> fold.ref `Set.member` newest
        Folds refs -> any (isNewest . (memory.folds Map.!)) refs

-- | Whether a fold of some branch is written there.
isFoldBranch :: Mark -> Bool
isFoldBranch mark = foldsIn `Text.isInfixOf` mark.name

foldsIn :: Text
foldsIn = "/folds/"

-- | Has the model write the fold, until it does, on a fork of the branch that begins after what it covers. If it refuses, asking again would only have it refuse again, so the fold is what the due one has instead.
write :: Text -> Model -> Ledger -> Mark -> Due -> IO Event
write how model ledger branch due = do
    begunBefore <- Kushim.transact ledger (Kushim.lookup place)
    when (null begunBefore) held
    at <- now
    before <- Kushim.transact ledger (Kushim.at due.place >> previousRequest)
    Kushim.transact ledger do
        begun <- Kushim.lookup place
        when (null begun) do
            Kushim.mark place due.place
            void (Kushim.extend place (began place.name branch.name at))
            asking <- Kushim.extend place (due.asked (due.prompt how))
            let ask keep new = void (Kushim.extend place (request at due.session.model due.session.effort due.session.toolRefs keep new))
                context = map (.ref) due.context
                base = min due.session.base (length context)
                same = maybe [] (map (.ref) . (.shown)) before
            -- its requests are those of the branch, as far as they go, or the model's cache wouldn't have them
            if (length same, (.base) <$> before) == (length (takeWhile id (zipWith (==) same context)), Just base)
                then ask (length same) (drop (length same) context <> [asking])
                else ask 0 (take base context) >> ask base (drop base context <> [asking])
    answer
  where
    -- the branch says what its own request waits for
    held = model.before (\_ -> pure ())
    place = Mark (branch.name <> foldsIn <> nameOf end)
    end = case due.covers of
        Events{last = event} -> event
        Folds children -> NonEmpty.last children
    answer =
        lastAnswer >>= \case
            Just (session, Nothing, []) -> send model ledger place session >> answer
            Just (_, Just (Stopped Refused), _) -> do
                hPutStrLn stderr "the model refused to write a fold"
                foldedNow Nothing due.instead
            Just (session, ending, said)
                | Just (Stopped _) <- ending, Just text <- NonEmpty.nonEmpty (filter (not . Text.null . Text.strip . (.event.text)) said) -> naming ledger (Text.strip (foldMap (.event.text) text)) >>= foldedNow (Just (NonEmpty.last text).ref)
                | otherwise -> do
                    hPutStrLn stderr ("a fold wasn't written, and is asked for again: " <> maybe "its answer broke off" show ending)
                    sleep 60
                    held
                    at <- now
                    void (Kushim.transact ledger (Kushim.extend place (request at session.model session.effort session.toolRefs (length session.shown) [])))
                    answer
            Nothing -> throwIO (userError "a fold's branch has no request")
    lastAnswer = Kushim.transact ledger do
        Kushim.lookup place >>= mapM_ Kushim.at
        previousRequest >>= traverse \session -> do
            answers <- Kushim.query (Kushim.links ".request" session.last)
            pure (session, listToMaybe (mapMaybe endingOf answers), filter ((== "said") . (.event.kind)) answers)
    foldedNow said text = do
        narrowed ledger text
        at <- now
        pure (folded at due.level due.covers due.from due.to said text)

-- | A fold to be written, after this event of the branch, and what the model is shown before it's asked.
data Due = Due {level :: Int, covers :: Covered, from, to :: Maybe Text, place :: Ref, session :: Session, context :: [Entry], prompt :: Text -> Text, asked :: Text -> Event, instead :: Text}

dueFold :: Transaction RO (Maybe Due)
dueFold =
    previousRequest >>= \case
        Nothing -> pure Nothing
        Just session -> do
            memory <- remember
            pure (merging theirs session memory <|> (listToMaybe (fst (leavesDue memory)) >>= leafOf session))

-- | The folds without which the past doesn't fit into its room, if it is told as though each that can be written were there.
needed :: Model -> Transaction RO [Due]
needed model =
    previousRequest >>= \case
        Nothing -> pure []
        Just session -> do
            memory <- remember
            room <- roomIn model
            let there = pastOf memory
                (due, _) = leavesDue memory
                (folds, raw) = span isFold there
                asRaw (tokens, _) (Raw Stretch{start}) = Raw Stretch{start, tokens}
                asRaw _ node = node
                missing [] nodes = map (named Nothing) nodes
                missing ((number, stretches) : later) nodes =
                    let (these, others) = splitAt (length stretches) nodes
                     in [Fold{name = Just number, level = 1, tokens = min 1_200 (sum (fst <$> stretches) `div` 2), children} | Just children <- [NonEmpty.nonEmpty (zipWith asRaw (toList stretches) (map (named Nothing) these))]] <> missing later others
                chosen = fitting room prices (recentTokens model) (map (named Nothing) folds <> missing (zip [1 ..] due) raw)
                upTo = maximum (0 : [number | Fold{name = Just number} <- chosen])
            pure
                if
                    | upTo > 0 -> mapMaybe (leafOf session) (take upTo due)
                    | sum (map size chosen) > room -> toList (merging theirs session memory)
                    | otherwise -> []
  where
    named :: other -> Node name Stretch -> Node other Stretch
    named name = \case
        Raw stretch -> Raw stretch
        Fold{level, tokens, children} -> Fold{name, level, tokens, children = named name <$> children}

-- | The stretches, each with its tokens, of each leaf of 3,000 tokens or so that can be written, and those left over. The last stretch is still going on.
leavesDue :: Memory -> ([NonEmpty (Int, [Entry])], [(Int, [Entry])])
leavesDue memory = go [(estimate (withoutThoughts (showStretch stretch)), stretch) | stretch <- take (length memory.recent - 1) memory.recent]
  where
    go measured = case leafLength 3_000 measured of
        Just count | (first : others, later) <- splitAt count measured -> let (leaves, over) = go later in ((first :| others) : leaves, over)
        _ -> ([], measured)

-- | What an agent's folds are to it.
theirs :: Text
theirs = "These are memories of yours:"

-- | The fold of the first six of a level in a row, if there are so many, which the model is given under these words.
merging :: Text -> Session -> Memory -> Maybe Due
merging these session memory = case find ((>= 6) . length) levels of
    Just (first :| later) ->
        let children = first :| take 5 later
         in Just Due{level = first.level + 1, covers = Folds ((.ref) <$> children), from = first.from, to = (NonEmpty.last children).to, place = session.last, session, context = session.shown, prompt = foldPrompt first.from (NonEmpty.last children).to (these <> "\n\n" <> Text.intercalate "\n\n---\n\n" (toList ((.text) <$> children)) <> "\n\n---\n\nWrite the one that will stand for them once they are old."), asked = note, instead = cutShort (Haskcord.inWords . (.text) <$> toList children)}
    _ -> Nothing
  where
    -- those next to each other: where a part was told anew, some between them can be of another level
    levels = NonEmpty.groupBy (\one other -> one.level == other.level) memory.tops

leafOf :: Session -> NonEmpty (Int, [Entry]) -> Maybe Due
leafOf session stretches = do
    events <- NonEmpty.nonEmpty (concatMap snd stretches)
    let times = map Moment.shown (mapMaybe timeOf (toList events))
        covered = Set.fromList (map (.ref) (toList events))
        isCovered entry = entry.ref `Set.member` covered
        -- not with a thought: a prompt that quotes one and asks for the rest reads like asking for the model's reasoning, which it refuses
        opening = foldMap quoted (find isCovered (withoutThoughts session.shown))
    Just Due{level = 1, covers = Events{first = (NonEmpty.head events).ref, last = (NonEmpty.last events).ref, stretches = fst <$> stretches}, from = listToMaybe times, to = listToMaybe (reverse times), place = (NonEmpty.last events).ref, session, context = dropWhileEnd (not . isCovered) session.shown, prompt = foldPrompt (listToMaybe times) (listToMaybe (reverse times)) ("This conversation grows long. Write a summary of what happened in it from this message up to here, which will stand in its place:\n\n" <> opening), asked = note, instead = cutShort [textOf entry | entry <- concatMap (showStretch . snd) (toList stretches), entry.event.kind `notElem` ["thought", "call", "result", "running", "part", "note"]]}

-- | The beginnings of the texts, some 2,000 tokens together.
cutShort :: [Text] -> Text
cutShort texts = Text.intercalate "\n\n" ("(No summary was written of this. It is the beginning of each thing that was said.)" : map short texts)
  where
    short text = if Text.length text > each then Text.stripEnd (Text.take each text) <> " …" else Text.strip text
    each = max 80 (7_000 `div` max 1 (length texts))

-- | How many of the stretches, each with its tokens, the next leaf of so many covers: up to the end of a turn if one comes before it is half as long again as it should be.
leafLength :: Int -> [(Int, [Entry])] -> Maybe Int
leafLength leaf measured = case span ((<= longest) . total) enough of
    (within, over)
        | Just turnEnd <- find endsTurn within -> Just (count turnEnd)
        | null over -> Nothing
        | otherwise -> count <$> listToMaybe (reverse within <> over)
  where
    longest = leaf * 3 `div` 2
    enough = dropWhile ((< leaf) . total) (zip3 [1 ..] (drop 1 (scanl (+) 0 (map fst measured))) (map snd measured))
    total (_, tokens, _) = tokens
    count (number, _, _) = number
    endsTurn (_, _, events) = null [() | entry <- events, entry.event.kind == "call"]

-- | Enough of an event to know it by.
quoted :: Entry -> Text
quoted entry = "> " <> Text.intercalate "\n> " (Text.lines (Text.take 300 (textOf entry)))

foldPrompt :: Maybe Text -> Maybe Text -> Text -> Text -> Text
foldPrompt from to what how =
    what
        <> foldMap (\(start, end) -> "\n\nIt was from " <> withWeekday start <> " to " <> withWeekday end <> ".") ((,) <$> from <*> to)
        <> "\n\n"
        <> how
        <> "\n\n\
           \It gets a line of its own with its times above it, so write no title or heading, and begin with what happened.\n\
           \\n\
           \At most 2,000 tokens, and call no tool."

-- | What a fold is to be, if the agent doesn't say it.
telling :: Text
telling =
    "Tell it to whoever you'll be later. They'll have only your words for it.\n\
    \\n\
    \What happened, who said what, what you made and found out, what's settled and why, what's still open. The words that mattered, as they were said. The small things people let slip about themselves. And how it was: leave them more than the work.\n\
    \\n\
    \A picture that you'd want to see again you can keep: write its line, as in ![the goat](ref:3f9a2c17), or ![the goat|300](ref:3f9a2c17) to have it no more than 300 pixels wide. It costs you about its width times its height, divided by 750, in tokens, so of small ones you can keep more."

-- | @Sunday, 2026-12-27 17:00@, of the time as 'shown' has it.
withWeekday :: Text -> Text
withWeekday time = maybe time (\day -> Text.pack (formatTime defaultTimeLocale "%A, " (day :: LocalTime)) <> time) (parseTimeM False defaultTimeLocale "%Y-%m-%d %H:%M" (Text.unpack time))
