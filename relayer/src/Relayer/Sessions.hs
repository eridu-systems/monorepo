-- | The sessions of Claude Code that the server holds, and the rule that maps a stateless request onto one of them.
--
-- A session is at a prefix of a conversation: the messages up to the model's last answer ("Relayer.Prefix" names it). A request carries the whole conversation, so it finds its session by the longest prefix of its own, short of its last message, that a session is at ('respond'). What follows the prefix must be one user message that the session can take: a message of text and images when the model has finished, the results of the tool calls when it waits for them. Then the session is resumed, from its process or, when that has been stopped, from its transcript. Any other request (a new conversation, a rewind, an edit, a second request for the prefix a session is busy at, a message that isn't what the session waits for) starts a session of its own, seeded with the messages before the last, which the prompt cache serves as it did the first time ("Relayer.Antigravity.Session" has what that takes with Gemini). A last message that has tool results can't be sent as a message, since Claude Code resumes a history that ends in a tool call as one that was interrupted: it is seeded in the history, and the process goes on with the turn. A session whose reply fails, or whose client goes away, is discarded.
--
-- A session at a prefix has its process stopped after 'idleGrace'. A prompt cache that can be refreshed is kept warm by a refresh each nine tenths of the cache's lifetime, as many times as 'refreshes' allows (ski rental: as many as cost one miss), and the session goes when the last refresh's cache is about to expire, or, with no refresh, after the first nine tenths. One that waits for tool results goes after 'toolTimeout', or once a request has gone past it.
--
-- Meant to be imported qualified, as @Sessions@.
module Relayer.Sessions (
    Sessions,
    new,
    respond,
    callsOf,
    evict,
) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import Relayer.Antigravity.Session qualified as Antigravity.Session
import Relayer.ClaudeCode.Session qualified as ClaudeCode.Session
import Relayer.Configuration (Backend (..), Configuration (..))
import Relayer.Messages qualified as Messages
import Relayer.Messages.Event qualified as Event
import Relayer.Prefix qualified as Prefix
import Relayer.Session qualified as Session
import Relayer.ToolBridge qualified as ToolBridge

-- While its process is being stopped (@suspending@), a request that finds the session waits.
data Entry = Entry {session :: Session.Session, awaiting :: [Session.Pending], version :: Int, suspending :: Bool}

-- | The sessions held.
data Sessions = Sessions
    { configuration :: Configuration
    , entries :: STM.TVar (Map.Map Prefix.Hash Entry)
    , named :: STM.TVar (Map.Map Text Session.Session)
    , counter :: STM.TVar Int
    , agyVersion :: Antigravity.Session.VersionCheck
    }

-- | No sessions, and no transcripts left by an earlier server: nothing maps onto them any more.
new :: Configuration -> IO Sessions
new configuration = do
    ClaudeCode.Session.forgetEarlier configuration
    Antigravity.Session.forgetEarlier configuration
    Sessions configuration <$> STM.newTVarIO mempty <*> STM.newTVarIO mempty <*> STM.newTVarIO 0 <*> Antigravity.Session.newVersionCheck

-- | The tool calls of the session that a shim names.
callsOf :: Sessions -> Text -> IO (Maybe ToolBridge.Calls)
callsOf sessions bridgeKey = fmap (.calls) . Map.lookup bridgeKey <$> STM.readTVarIO sessions.named

-- | Ends every session, as their lifetimes would, and forgets the prefixes they were at.
evict :: Sessions -> IO ()
evict sessions = do
    STM.atomically (STM.writeTVar sessions.entries mempty)
    STM.readTVarIO sessions.named >>= mapM_ (discardSession sessions) . Map.elems

-- | Answers the request, telling when a session has its conversation and passing on the model's events as they come, and holds the session for the request that follows. The answer is the model's reply, or why there is none; an event may have been passed on before a failure.
respond :: Sessions -> Messages.Request -> (Session.Origin -> IO ()) -> (Event.Event -> IO ()) -> IO (Either Session.Failure Session.Outcome)
respond sessions request ready emit
    | sessions.configuration.backend == Antigravity && Maybe.isJust request.wait = pure (Left Session.Rejected{status = 400, kind = Session.kindOfStatus 400, message = request.model <> " does not support async tools"})
    | otherwise = do
        emitted <- IORef.newIORef False
        let passOn event = IORef.writeIORef emitted True >> emit event
            chain = Prefix.prefixes request
        (claimed, passed) <- STM.atomically (claim sessions request chain)
        -- Stopping them isn't the request's to wait for.
        Monad.void (Async.async (mapM_ (discardSession sessions . (.session)) passed))
        case claimed of
            Just (entry, input) -> do
                ready Session.Held
                run sessions request entry.session input passOn chain >>= \case
                    Left (Session.Broken _) -> do
                        spoken <- IORef.readIORef emitted
                        if spoken then pure (Left (Session.Broken "the session failed")) else seed passOn chain
                    result -> pure result
            Nothing -> seed passOn chain
  where
    seed passOn chain =
        Exception.try @IOError (create sessions request history) >>= \case
            Left failure -> pure (Left (Session.Broken (Text.pack (show failure))))
            Right session -> do
                STM.atomically (STM.modifyTVar' sessions.named (Map.insert session.bridgeKey session))
                ready Session.Seeded
                run sessions request session input passOn chain
      where
        (history, input)
            | any isResult latest || null spoken = (request.messages, Session.Continue)
            | otherwise = (init request.messages <> [Messages.Message{role = Messages.User, content = files} | not (null files)], Session.Message spoken)
        latest = (last request.messages).content
        (files, spoken) = List.partition isFile latest

create :: Sessions -> Messages.Request -> [Messages.Message] -> IO Session.Session
create sessions request history
    | sessions.configuration.backend == Antigravity = Antigravity.Session.create sessions.agyVersion sessions.configuration request history
    | otherwise = ClaudeCode.Session.create sessions.configuration request history

-- | The session for the request and what to give it, if there is one, and the sessions that the request leaves behind: they wait for the results of calls that it has answered in another way, with a message beside them, so nothing will ever come for them.
claim :: Sessions -> Messages.Request -> [Prefix.Hash] -> STM.STM (Maybe (Entry, Session.Input), [Entry])
claim sessions request chain = do
    held <- STM.readTVar sessions.entries
    let candidates = [(hash, drop prefixLength request.messages) | (prefixLength, hash) <- reverse (zip [0 ..] chain), prefixLength >= 1, prefixLength < length request.messages]
        usable = [(hash, entry, input) | (hash, tail') <- candidates, Just entry <- [Map.lookup hash held], Just input <- [inputFor entry tail']]
    case usable of
        (_, entry, _) : _ | entry.suspending -> STM.retry
        (hash, entry, input) : _ -> (Just (entry, input), []) <$ STM.writeTVar sessions.entries (Map.delete hash held)
        [] -> do
            let passed = Map.filter (not . null . (.awaiting)) (Map.restrictKeys held (Set.fromList (fst <$> candidates)))
            (Nothing, Map.elems passed) <$ STM.writeTVar sessions.entries (Map.withoutKeys held (Map.keysSet passed))

isFile :: Messages.Block -> Bool
isFile = \case
    Messages.FileBlock{} -> True
    _ -> False

isResult :: Messages.Block -> Bool
isResult = \case
    Messages.ToolResultBlock{} -> True
    _ -> False

-- | What a held session is given for the messages; nothing if it can't take them, as a file, or a result that says its call is running, which have to be in the conversation that a session starts with.
inputFor :: Entry -> [Messages.Message] -> Maybe Session.Input
inputFor entry = \case
    [Messages.Message{role = Messages.User, content}]
        | null entry.awaiting, not (any isResult content || any isFile content) -> Just (Session.Message content)
        | not (null entry.awaiting), all isResult content, length content == length entry.awaiting -> Session.Results <$> traverse (answered content) entry.awaiting
    _ -> Nothing
  where
    answered content pending =
        Maybe.listToMaybe [ToolBridge.Result output (status == Messages.Failed) | Messages.ToolResultBlock{callID, output, status} <- content, callID == pending.callID, status /= Messages.Running]
            <&> (pending,)
    (<&>) = flip fmap

run :: Sessions -> Messages.Request -> Session.Session -> Session.Input -> (Event.Event -> IO ()) -> [Prefix.Hash] -> IO (Either Session.Failure Session.Outcome)
run sessions request session input passOn chain = do
    result <- Exception.try @IOError (session.exchange request input passOn) `Exception.onException` discardSession sessions session
    case result of
        Right (Right outcome)
            -- What answers a wait is another call's result, which the CLI has no call open for.
            | Maybe.isJust request.wait && any ((== "wait") . (.name)) outcome.pending -> Right outcome <$ discardSession sessions session
            -- The last call of a response that was cut may be half written, and the CLI may have made it or not.
            | outcome.stopReason /= "tool_use", any Messages.isCall outcome.content -> Right outcome <$ discardSession sessions session
            | otherwise -> Right outcome <$ keep sessions session outcome (last chain)
        Right (Left why) -> Left why <$ discardSession sessions session
        Left failure -> Left (Session.Broken (Text.pack (show failure))) <$ discardSession sessions session

discardSession :: Sessions -> Session.Session -> IO ()
discardSession sessions session =
    -- Until its process has stopped, a call it makes has to find the session: the refusal would go to the model.
    session.discard `Exception.finally` STM.atomically (STM.modifyTVar' sessions.named (Map.delete session.bridgeKey))

keep :: Sessions -> Session.Session -> Session.Outcome -> Prefix.Hash -> IO ()
keep sessions session outcome base = do
    let hash = Prefix.extend base Messages.Message{role = Messages.Assistant, content = outcome.content}
    version <- STM.atomically (STM.stateTVar sessions.counter \count -> (count + 1, count + 1))
    let entry = Entry{session, awaiting = outcome.pending, version, suspending = False}
    displaced <- STM.atomically (STM.stateTVar sessions.entries (Map.insertLookupWithKey (\_ replacement _ -> replacement) hash entry))
    mapM_ (discardSession sessions . (.session)) displaced
    Monad.void (Async.async (age sessions hash entry))

age :: Sessions -> Prefix.Hash -> Entry -> IO ()
age sessions hash entry = case entry.awaiting of
    [] -> do
        sleep sessions.configuration.idleGrace
        held <- setSuspending True
        mapM_ (\found -> found.session.suspend `Exception.finally` setSuspending False) held
        let remaining = interval - sessions.configuration.idleGrace
        case entry.session.refresh of
            Nothing -> sleep remaining >> withEntry (discardSession sessions . (.session))
            Just refreshing -> keepWarm refreshing sessions.configuration.refreshes remaining
    _ -> sleep sessions.configuration.toolTimeout >> withEntry (discardSession sessions . (.session))
  where
    interval = 0.9 * sessions.configuration.cacheLifetime
    keepWarm refreshing left wait = do
        sleep wait
        if left <= 0
            then withEntry (discardSession sessions . (.session))
            else do
                held <- STM.atomically (current <$> STM.readTVar sessions.entries)
                case held of
                    Nothing -> pure ()
                    Just _ ->
                        refreshing >>= \case
                            Right () -> keepWarm refreshing (left - 1) interval
                            Left _ -> keepWarm refreshing 0 0
    current entries = case Map.lookup hash entries of
        Just found | found.version == entry.version -> Just found
        _ -> Nothing
    withEntry action = do
        held <- STM.atomically do
            entries <- STM.readTVar sessions.entries
            case Map.lookup hash entries of
                Just found | found.version == entry.version -> Just found <$ STM.writeTVar sessions.entries (Map.delete hash entries)
                _ -> pure Nothing
        mapM_ action held
    setSuspending suspending = STM.atomically do
        entries <- STM.readTVar sessions.entries
        let found = current entries
        found <$ mapM_ (\held -> STM.writeTVar sessions.entries (Map.insert hash held{suspending} entries)) found

sleep :: NominalDiffTime -> IO ()
sleep time = Concurrent.threadDelay (max 0 (ceiling (realToFrac time * 1000000 :: Double)))
