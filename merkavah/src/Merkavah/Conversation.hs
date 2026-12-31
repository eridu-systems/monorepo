-- | An agent's conversation with its model.
module Merkavah.Conversation (conversation, isResting, requestOf, send) where

import Control.Concurrent.Async (race_)
import Control.Exception (displayException, try)
import Control.Monad (forever, unless, void)
import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (for_, toList)
import Data.Functor ((<&>))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (addUTCTime, utcToLocalZonedTime)
import Kushim (Entry (..), Event (..), Ledger, Mark (..), Mode (..), Ref, Transaction, ofKind)
import Kushim qualified
import Merkavah.Agent
import Merkavah.Event
import Merkavah.Feed.Reading (tellFeed)
import Merkavah.Inference (Call (..), Coming (..), InferenceFailed (..), Request (..), Response (..), Stop (Truncated), Usage (..), askedToWait, inferEach, takesFiles, wait)
import Merkavah.Inference qualified as Inference
import Merkavah.Listening (tellUnread)
import Merkavah.Model (EffortChange (..), LateResults (..), Model (..))
import Merkavah.Moment (Moment (..), instant, now, shown, since, sleep, sleepUntil)
import Merkavah.Picture qualified as Picture
import Merkavah.Projection
import Merkavah.Standing (waitingFor)
import Merkavah.Tool (Tool (..), answering, unanswered)
import Merkavah.View (estimate, messages)
import Merkavah.Viewing (fitted, looked)

-- | Asks the model, whose requests are what the projection makes of the branch, and runs the calls of its tool. A turn starts with a 'woken' and goes on until the model answers without a call. It waits for the calls of an answer, unless something wakes the agent or one has the argument `later` as true.
--
-- What to do next is read from the ledger each time, so that an agent that was killed goes on where it was.
conversation :: Model -> Tool -> Projection -> Mark -> Agent
conversation model tool projection branch = answering tool branch <> Agent (\ledger -> declare ledger >> forever (step ledger))
  where
    step ledger =
        awaitOn ledger branch ready >>= \case
            (_, Send) -> onBranch ledger branch (toList <$> previousRequest) >>= mapM_ (send model ledger branch)
            (_, Break request') -> conclude ledger branch request' (BrokeOff "the agent stopped") Nothing Nothing
            _ -> do
                model.before (saying ledger)
                -- by now there may be more to ask with
                awaitOn ledger branch ready >>= \case
                    -- the projection may wait for folds, which move the branch
                    (end, Ask{anew, begins, open}) -> do
                        isTold <- (||) <$> tellUnread ledger branch end <*> if begins then tellFeed ledger branch end else pure False
                        unless isTold (whileAt ledger branch end (ask model tool projection anew open ledger branch end))
                    _ -> pure ()
    ready =
        next <&> \case
            Just Await -> Nothing
            Just Ask{open} | model.lateResults == Unsupported, not (Map.null open) -> Nothing
            other -> other
    -- once, also if the agent was stopped since
    saying ledger what = do
        at <- now
        (end, said) <- awaitOn ledger branch (Just <$> waitingFor)
        unless (fmap snd said == Just what) do
            done <- appendAfter ledger branch end (void (Kushim.extend branch (heldBack at what)))
            unless done (saying ledger what)
    declare ledger = do
        declared <- Kushim.transact ledger do
            Kushim.lookup branch >>= traverse \end -> do
                Kushim.at end
                tools <- newestTools
                pure (end, [toolDeclared one | one <- toolsOf, one `notElem` map snd (Map.elems tools)])
        done <- case declared of
            Nothing -> True <$ Kushim.transact ledger (mapM_ (Kushim.extend branch . toolDeclared) toolsOf)
            Just (_, []) -> pure True
            Just (end, events) -> appendAfter ledger branch end (mapM_ (Kushim.extend branch) events)
        unless done (declare ledger)
    toolsOf = Inference.Tool{name = tool.name, description = tool.description, schema = tool.schema} : [wait | model.lateResults == Native]

newestTools :: Transaction RO (Map.Map Text (Ref, Inference.Tool))
newestTools = (\entries -> Map.fromList [(one.name, (entry.ref, one)) | entry <- entries, Just one <- [toolIn entry]]) <$> Kushim.query (ofKind ".tool")

data Next
    = -- | Send the last request, which has had no answer.
      Send
    | -- | Nothing more will come of the answer to the request, of which there is some.
      Break Ref
    | -- | The turn goes on once its calls have their results, or at a wake.
      Await
    | -- | Make the next request, anew if this one can't be answered, which may begin a turn, with a stub for each open call.
      Ask {anew, begins :: Bool, open :: Map.Map Ref Text}

-- | Whether the turn is over: there is nothing to do, and no call that it waits for.
isResting :: Transaction RO Bool
isResting = isNothing <$> next

next :: Transaction RO (Maybe Next)
next =
    lastRequest >>= \case
        Nothing -> fmap (const Ask{anew = False, begins = True, open = Map.empty}) . listToMaybe <$> Kushim.query (Kushim.oldest 1 (ofKind ".woken"))
        Just request' -> do
            ends <- Kushim.query (Kushim.links ".request" request'.ref <> ofKind ".answered")
            outputs <- outputsOf request'.ref
            open <- unanswered request'.ref
            isWoken <- not . null <$> Kushim.query (Kushim.oldest 1 (Kushim.since request'.ref <> ofKind ".woken"))
            pure case listToMaybe ends >>= endingOf of
                Nothing
                    | null outputs -> Just Send
                    | otherwise -> Just (Break request'.ref)
                Just ending
                    | not (Map.null open || isWoken || any isLater (mapMaybe callIn outputs)) -> Just Await
                    | Rejected _ <- ending -> if isWoken || known ".keep" request' /= Just "0" then Just Ask{anew = True, begins = isWoken, open} else Nothing
                    | unfinished ending || any ((== "call") . (.event.kind)) outputs -> Just Ask{anew = False, begins = False, open}
                    | isWoken -> Just Ask{anew = False, begins = True, open}
                    | otherwise -> Nothing
  where
    isLater call = case call.arguments of
        Object fields -> KeyMap.lookup "later" fields == Just (Bool True)
        _ -> False
    unfinished = \case
        BrokeOff _ -> True
        Stopped Truncated -> True
        _ -> False

outputsOf :: Ref -> Transaction RO [Entry]
outputsOf request' = Kushim.query (Kushim.links ".request" request' <> ofKinds outputKinds)

-- | Appends the next request, after a stub for each of the open calls, if the branch still ends at the event.
ask :: Model -> Tool -> Projection -> Bool -> Map.Map Ref Text -> Ledger -> Mark -> Ref -> IO ()
ask model tool projection anew open ledger branch end = do
    (before, used) <- Kushim.transact ledger do
        Kushim.at end
        before <- previousRequest
        (before,) <$> traverse cacheUsed before
    cold <- maybe (pure False) (fmap (> model.cached) . since) used
    at <- now
    let next' isAnew = Kushim.transact ledger do
            Kushim.at end
            toolsNow <- map fst . Map.elems . Map.filter (\(_, one) -> one.name == tool.name || one == wait && model.lateResults == Native) <$> newestTools
            let fresh = (\all' -> (model.effort, toolsNow, 0, all')) <$> projection []
            case before of
                Just session
                    | not isAnew
                    , session.model == model.name -> do
                        all' <- projection session.shown
                        let kept = length (takeWhile id (zipWith (\one other -> one.ref == other.ref) session.shown all'))
                            new = drop kept all'
                        tokens <- fromMaybe (estimate session.shown) <$> counted session.last
                        let filled = tokens + estimate (filter ((`notElem` outputKinds) . (.event.kind)) new)
                        if
                            | filled > model.limit -> fresh
                            | kept == length session.shown -> pure (if model.effortChange == Keeps then model.effort else session.effort, session.toolRefs, kept, new)
                            | kept == 0 -> pure (model.effort, toolsNow, 0, all')
                            | otherwise -> pure (model.effort, session.toolRefs, kept, new)
                _ -> fresh
        -- an API takes no more than 32 MB, of Base64, and a context that is made anew begins with 5 MB of pictures at most
        tooHeavy (_, _, kept, new) = case before of
            Just session | kept > 0 -> do
                let texts = map (.event.text) (drop session.base session.shown <> new)
                (> 15_000_000) . (`Picture.weight` texts) <$> filesFor model.name ledger texts
            _ -> pure False
        -- before it is weighed, and before the model is shown it
        looking choice@(_, _, _, new) = choice <$ looked ledger [entry.event.text | entry <- new, entry.event.kind `notElem` outputKinds]
    chosen <- next' (anew || cold) >>= looking
    heavy <- tooHeavy chosen
    (effort, tools, keep, new) <- if heavy then next' True >>= looking else pure chosen
    void $ appendAfter ledger branch end do
        stubs <- traverse (\(call, callID) -> Kushim.extend branch (running call callID at (tool.whileRunning call))) (Map.toList open)
        void (Kushim.extend branch (request at model.name effort tools keep (map (.ref) new <> stubs)))

-- | When the model last read the request, by all that says what the API counted for it.
cacheUsed :: Session -> Transaction RO Moment
cacheUsed session = do
    of' <- Kushim.query (Kushim.links ".request" session.last)
    pure (maximum (toList session.at <> mapMaybe timeOf (filter ((/= Nothing) . usageOf) of')))

-- | The files that the texts show, as far as the model takes them.
filesFor :: Text -> Ledger -> [Text] -> IO Picture.Files
filesFor name ledger texts = (if takesFiles name then id else Picture.withoutSounds) <$> fitted ledger texts

-- | The last request on the branch, as it is sent.
requestOf :: Model -> Ledger -> Mark -> Session -> IO Request
requestOf model ledger Mark{name} session = do
    files <- filesFor session.model ledger (map (.event.text) session.shown)
    pure Request{endpoint = model.endpoint, model = session.model, effort = session.effort, thoughts = model.thoughts, messages = messages files session.base session.shown, tools = session.tools, session = Just name, maxOutput = Nothing}

-- | Has the last request on the branch answered, and appends the answer as it comes. If the model couldn't be reached, there is none yet.
send :: Model -> Ledger -> Mark -> Session -> IO ()
send model ledger branch session = do
    let request' = session.last
        append = void . Kushim.transact ledger . Kushim.extend branch
        saying = \case
            Title title -> now >>= \at -> append (thinking request' at title)
            Whole message -> for_ (output request' message) append
    result' <- try (requestOf model ledger branch session >>= inferEach saying)
    begun <- not . null <$> onBranch ledger branch (outputsOf request')
    case result' of
        Right Response{stop = how, usage, cost} -> conclude ledger branch request' (Stopped how) usage cost
        Left failure
            | begun -> conclude ledger branch request' (BrokeOff (reason failure)) Nothing Nothing
            | passing failure -> do
                at <- now
                again <- traverse (\wait' -> Moment <$> utcToLocalZonedTime (addUTCTime wait' (instant at))) (askedToWait failure)
                it <- Kushim.transact ledger (Kushim.extend branch (failed request' at (foldMap (\time -> "to be asked again at " <> shown time <> ": ") again <> reason failure)))
                failures <- onBranch ledger branch (Kushim.query (Kushim.links ".request" request' <> ofKind ".failed"))
                race_
                    (maybe (sleep (min 300 (2 ^ min 9 (length failures)))) (sleepUntil . instant) again)
                    (awaitOn ledger branch (listToMaybe <$> Kushim.query (Kushim.oldest 1 (Kushim.since it <> ofKind ".woken"))))
            | otherwise -> conclude ledger branch request' (Rejected (reason failure)) Nothing Nothing

-- | Ends the answer, and tells the model if it wasn't done.
conclude :: Ledger -> Mark -> Ref -> Ending -> Maybe Usage -> Maybe Double -> IO ()
conclude ledger branch request' ending usage cost = do
    at <- now
    Kushim.transact ledger do
        void (Kushim.extend branch (answered request' at ending usage cost))
        for_ interruption (Kushim.extend branch . note)
  where
    interruption = case ending of
        BrokeOff why -> Just ("Your answer broke off here: " <> why <> ". Go on from there.")
        Stopped Truncated -> Just "Your answer was cut off here, at the most tokens that one may have. Go on from there."
        _ -> Nothing

reason :: InferenceFailed -> Text
reason = Text.pack . displayException

-- | Whether the same request may get an answer later.
passing :: InferenceFailed -> Bool
passing = \case
    Unreachable _ -> True
    StreamBroken _ -> True
    APIRefused{status} -> status `elem` [401, 403, 408, 409, 429] || status >= 500
    Unsendable _ -> False
    AnswerRejected _ _ -> False
