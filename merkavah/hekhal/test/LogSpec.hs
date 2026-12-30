-- | What a branch's page shows.
module LogSpec (tests) where

import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, readTVar, readTVarIO)
import Control.Monad (void)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (TimeOfDay (..), UTCTime, addUTCTime, getCurrentTime, hoursToTimeZone, utcToZonedTime)
import Data.Typeable (Typeable, eqT, (:~:) (Refl))
import Day
import Haskcord qualified
import Hekhal.App (Page (..), Presence (..), World (..))
import Hekhal.Clock (Clock (..))
import Hekhal.Internal.Lanes (Lanes (..), Road (..))
import Hekhal.Internal.Place (changed, place)
import Hekhal.LogRow (Folding (..), folding)
import Hekhal.Widget (actions)
import Kushim (Entry (..), Mark (..), Ref (..))
import Kushim qualified
import Merkavah.Agent (Agent (..))
import Merkavah.Event hiding (answered, asked, running, thinking)
import Merkavah.Event qualified
import Merkavah.Fork (forking)
import Merkavah.Moment (Moment (..), instant)
import Merkavah.Pages (At (..), Branch (..), Conversation (..), Unsent (..), branchAt, conversation, forkAt, forkTo, linkTo, say)
import Merkavah.Pages.Log
import Merkavah.Run (forkTold, withForks)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "a branch's page"
        [ testCase "has what was said, and what was thought and run on a line each" $ withLedger \ledger -> do
            Kushim.transact ledger do
                void (say "nammu" (told "ninshubur" (clock 9 15) "How many jars?"))
                first <- asked "nammu" (clock 9 15)
                calls <- answered "nammu" first (clock 9 16) [thinking "I count them.", saying "I'll count.", running "length jars"]
                mapM_ (\call -> Kushim.extend "nammu" (result call "one" (clock 9 17) False False [] "41")) (drop 2 calls)
                second <- asked "nammu" (clock 9 17)
                void (answered "nammu" second (clock 9 18) [saying "41."])
            entries <- Kushim.transact ledger (Kushim.query mempty)
            [(row.who, row.time, row.what) | row <- rows (instant (clock 9 30)) named' "nammu" ("agent:" <>) (\_ _ -> Nothing) entries]
                @?= [ ("ninshubur", Just (Clock (TimeOfDay 9 15 0)), Said "How many jars?")
                    , ("", Nothing, Thoughts "I count them.")
                    , ("Nammu", Nothing, Said "I'll count.")
                    , ("", Nothing, Ran "length jars" (Just (False, "41")))
                    , ("", Nothing, Said "41.")
                    ]
        , testCase "has the newest title of a thought that goes on, and how long ago that came, until the thought is there" $ withLedger \ledger -> do
            sent <- Kushim.transact ledger do
                sent <- asked "nammu" (clock 9 15)
                sent <$ mapM_ (\(minute, title) -> Kushim.extend "nammu" (Merkavah.Event.thinking sent (clock 9 minute) title)) [(16, "Counting the goats."), (20, "Counting the sacks.")]
            let shownAt time = map (.what) . rows (instant time) named' "nammu" ("agent:" <>) (\_ _ -> Nothing) <$> Kushim.transact ledger (Kushim.query mempty)
            shownAt (clock 9 20) >>= (@?= [Thinks "Counting the sacks." Nothing])
            shownAt (clock 10 0) >>= (@?= [Thinks "Counting the sacks." (Just "40 min ago")])
            void (Kushim.transact ledger (answered "nammu" sent (clock 10 1) [thinking "Counting the goats.\nCounting the sacks.\n"]))
            shownAt (clock 10 1) >>= (@?= [Thoughts "Counting the goats.\nCounting the sacks.\n"])
        , testCase "says what the next request waits for until something comes of it" $ withLedger \ledger -> do
            void (Kushim.transact ledger (Kushim.extend "nammu" (heldBack (clock 1 20) "the harvest")))
            let shownNow = map (.what) . rows (instant (clock 9 30)) named' "nammu" ("agent:" <>) (\_ _ -> Nothing) <$> Kushim.transact ledger (Kushim.query mempty)
            shownNow >>= (@?= [Waits "waits for the harvest since 01:20"])
            Kushim.transact ledger (asked "nammu" (clock 9 15) >>= \sent -> void (answered "nammu" sent (clock 9 16) [saying "Here."]))
            shownNow >>= (@?= [Said "Here."])
        , testCase "has a picture as its name, and no row for its bytes" $ withLedger \ledger -> do
            Kushim.transact ledger do
                picture <- Kushim.extend "nammu" (Haskcord.blob "image/png" "\x89PNG\r\n\x1a\n\0\0\0\rIHDR\0\0\0\x04\0\0\0\x04\x08\x02\0\0\0&\x93\t)\0\0\0\x15IDATx\xda\x63\&81M\x03\x88\xe4\xa2\x16\0\x11\x03q\x1c\0+\xf2\x14\xf1\xd7S\x19\x8e\0\0\0\0IEND\xae\x42`\x82")
                void (say "nammu" (told "ninshubur" (clock 9 15) ("Look: " <> Haskcord.showing "goat.png" picture)))
            entries <- Kushim.transact ledger (Kushim.query mempty)
            [row.what | row <- rows (instant (clock 9 30)) named' "nammu" ("agent:" <>) (\_ _ -> Nothing) entries] @?= [Said "Look: ![goat.png]"]
        , testCase "shows each time with the offset of its own day" $ withLedger \ledger -> do
            let at offset = Moment (utcToZonedTime (hoursToTimeZone offset) (instant (clock 17 15)))
            Kushim.transact ledger (mapM_ (\offset -> Kushim.extend "nammu" (told "ninshubur" (at offset) "Hello.")) [-8, -7])
            entries <- Kushim.transact ledger (Kushim.query mempty)
            [row.time | row <- rows (instant (clock 9 30)) named' "nammu" ("agent:" <>) (\_ _ -> Nothing) entries] @?= map (\hour -> Just (Clock (TimeOfDay hour 15 0))) [9, 10]
        , testCase "says which fork leaves where, and what went wrong" $ withLedger \ledger -> do
            Kushim.transact ledger do
                sent <- asked "nammu" (clock 9 15)
                void (Kushim.extend "nammu" (failed sent (clock 9 16) "overloaded"))
                void (Kushim.extend "nammu" (forked "scout" sent))
                void (Kushim.extend "nammu" (died (clock 9 17) 3 "It stopped."))
            entries <- Kushim.transact ledger (Kushim.query mempty)
            [row.what | row <- rows (instant (clock 9 30)) named' "nammu" ("agent:" <>) (\_ _ -> Nothing) entries] @?= [Broke "The model didn't answer, and is asked again: overloaded", Leaves "scout" "agent:scout", Broke "It stopped."]
        , testCase "on a fork, what the original said before is the original's" $ withLedger \ledger -> do
            Kushim.transact ledger do
                sent <- asked "nammu" (clock 9 15)
                void (answered "nammu" sent (clock 9 16) [saying "Here."])
                void (Kushim.extend "nammu" (began "scout" "nammu" (clock 9 17)))
                again <- asked "nammu" (clock 9 18)
                void (answered "nammu" again (clock 9 19) [saying "There."])
            entries <- Kushim.transact ledger (Kushim.query mempty)
            [row.who | row <- rows (instant (clock 9 30)) named' "scout" ("agent:" <>) (\_ _ -> Nothing) entries] @?= ["Nammu", "scout"]
        , testCase "Enter opens what is on a line, and closes it, and leaves what was said as it is" $ withLedger \ledger -> do
            Kushim.transact ledger do
                sent <- asked "nammu" (clock 9 15)
                void (answered "nammu" sent (clock 9 16) [saying "Here.", running "one\ntwo"])
            [said, ran] <- rows (instant (clock 9 30)) named' "nammu" ("agent:" <>) (\_ _ -> Nothing) <$> Kushim.transact ledger (Kushim.query mempty)
            let unfolded passage before = foldr changed before (Map.lookup "unfold" (actions (PassageOn (folding (place before) (named passage)) passage)))
                isUnfolded passage now = (folding (place now) (named passage)).isOpen
            map (isUnfolded ran) [unfolded ran mempty, unfolded ran (unfolded ran mempty)] @?= [True, False]
            unfolded said mempty @?= mempty
        , testCase "what is sent again is said once, and wakes the agent once" $ withLedger \ledger -> do
            let asking = told "ninshubur" (clock 9 15)
            mapM_ (Kushim.transact ledger . say "nammu") [asking "How many jars?", asking "How many jars?", asking "And bowls?"]
            (said, wakes) <- Kushim.transact ledger ((,) <$> Kushim.query (Kushim.ofKind "told") <*> Kushim.query (Kushim.ofKind ".woken"))
            (map (.event.text) said, length wakes) @?= (["How many jars?", "And bowls?"], 2)
        , testCase "a fork can begin at anything there, and has another address once there is one" $ withLedger \ledger -> do
            let entries = Kushim.transact ledger (Kushim.query mempty)
                fresh = map (.fresh) . rows (instant (clock 9 30)) named' "nammu" ("agent:" <>) (\count -> Just . forkTo nammu count)
            first <- Kushim.transact ledger (Kushim.extend "nammu" (told "ninshubur" (clock 9 15) "How many jars?"))
            fresh <$> entries >>= (@?= [Just (forkTo nammu 0 first)])
            left <- Kushim.transact ledger (Kushim.extend "nammu" (forked "scout" first))
            fresh <$> entries >>= (@?= [Just (forkTo nammu 1 first), Just (forkTo nammu 0 left)])
        , testCase "a new fork's page asks the agent for it, and is that one's then" $ withLedger \ledger -> do
            let Agent start = withForks forking "nammu"
            from <- Kushim.transact ledger do
                Kushim.extend "nammu" (told "scout" (clock 9 15) "Count the jars.") <* Kushim.extend "nammu" (told "scout" (clock 9 16) "Later.")
            let begun = Conversation{at = From nammu from, passages = [], unfolded = mempty, lanes = mempty, sending = [Unsent "Only the lids." Nothing Nothing], draft = "", trouble = Nothing}
            page <- newTVarIO begun
            time <- getCurrentTime
            let world = conversation (.name) "ada" (\action -> action ledger) begun.at `on` worldOf page time
                isThere now = null now.sending && [row.what | row <- now.passages] == [Said "Count the jars.", Said "Only the lids."]
            stopped <- timeout 20_000_000 (withAsync (start ledger) \_ -> withAsync world \_ -> atomically (readTVar page >>= check . isThere))
            now <- readTVarIO page
            (stopped, now.at == begun.at, [who | Passage{who} <- now.passages]) @?= (Just (), False, ["scout", "ada"])
        , testCase "the forks of a branch lie beside it, by what is on the page, also seen from a fork, and from one that is about to begin" $ withLedger \ledger -> do
            (first, second) <- Kushim.transact ledger do
                first <- Kushim.extend "nammu" (told "ada" (clock 9 15) "Count the jars.")
                -- what a request says is on no page
                hidden <- Kushim.extend "nammu" (newEvent ".request" [] "")
                second <- Kushim.extend "nammu" (told "ada" (clock 9 16) "And the lids.")
                mapM_ (\(name, from) -> forkTold (clock 9 17) (told "ada" (clock 9 17) "Go.") "nammu" (Just from) name) [("late", second), ("early", hidden), ("again", hidden)]
                pure (first, second)
            let beside at = do
                    page <- newTVarIO (startOf at)
                    time <- getCurrentTime
                    found <- timeout 20_000_000 (withAsync (conversation (.name) "ada" (\action -> action ledger) at `on` worldOf page time) \_ -> atomically (readTVar page >>= \now -> (now.lanes, length now.passages) <$ check (not (null now.passages))))
                    pure (maybe [] (\(there, _) -> map (.to) (reverse there.left) <> ["here"] <> map (.to) there.right) found)
                to' = linkTo . Branch "@Nammu"
            beside (On nammu) >>= (@?= ["here", to' "late", to' "early", to' "again"])
            beside (On (Branch "@Nammu" "early")) >>= (@?= [to' "nammu", to' "late", "here", to' "again"])
            beside (From nammu second) >>= (@?= [to' "nammu", to' "late", "here", to' "early", to' "again"])
            page <- newTVarIO (startOf (On nammu))
            time <- getCurrentTime
            ways <- timeout 20_000_000 (withAsync (conversation (.name) "ada" (\action -> action ledger) (On nammu) `on` worldOf page time) \_ -> atomically (readTVar page >>= \now -> now.lanes.right <$ check (not (null now.lanes.right))))
            fmap (map (.from)) ways @?= Just [hash second, hash first, hash first]
        , testCase "what was to be said long ago is in the row again, but for what has been said" $ withLedger \ledger -> do
            let asking = told "ninshubur" (clock 9 15)
            _ <- Kushim.transact ledger (say "nammu" (asking "How many jars?"))
            time <- getCurrentTime
            page <- newTVarIO Conversation{at = On nammu, passages = [], unfolded = mempty, lanes = mempty, sending = [Unsent "How many jars?" (Just (clock 9 15)) Nothing, Unsent "And bowls?" (Just (clock 9 15)) Nothing, Unsent "And lids?" Nothing Nothing], draft = "Well?", trouble = Nothing}
            stopped <- timeout 20_000_000 (withAsync (conversation (.name) "ninshubur" (\action -> action ledger) (On nammu) `on` worldOf page (addUTCTime (-600) time)) \_ -> atomically (readTVar page >>= check . null . (.sending)))
            now <- readTVarIO page
            said <- Kushim.transact ledger (Kushim.query (Kushim.ofKind "told"))
            (stopped, now.draft, map (.event.text) said) @?= (Just (), "And bowls?\nAnd lids?\nWell?", ["How many jars?"])
        , testCase "a mark that isn't there is said before anything is sent, and sent as it is if one sends it again" $ withLedger \ledger -> do
            _ <- Kushim.transact ledger (say "nammu" (told "scout" (clock 9 15) "How many goats?"))
            time <- getCurrentTime
            page <- newTVarIO (startOf (On nammu)){sending = [Unsent "All of ![them](mark:goats)." Nothing Nothing]}
            let saidBy = map (.event.text) <$> Kushim.transact ledger (Kushim.query (Kushim.ofKind "told" <> Kushim.field "by" "ada"))
            done <- timeout 20_000_000 $ withAsync (conversation (.name) "ada" (\action -> action ledger) (On nammu) `on` worldOf page time) \_ -> do
                atomically (readTVar page >>= check . (== [Just "there is no mark:goats"]) . map (.failure) . (.sending))
                before <- saidBy
                atomically (modifyTVar' page \now -> now{sending = [Unsent unsent.text unsent.at Nothing | unsent <- now.sending]})
                atomically (readTVar page >>= check . null . (.sending))
                (before,) <$> saidBy
            done @?= Just ([], ["All of ![them](mark:goats) [no such mark]."])
        , testCase "a branch has an address, in whichever ledger" $ do
            let branches = [nammu, Branch "/home/ada/ledger.db" "scout"]
            map (branchAt . linkTo) branches @?= map Just branches
            (linkTo nammu, branchAt "agents") @?= ("agent:@Nammu/nammu", Nothing)
            let from = Ref "7a"
            map (\branch -> forkAt (forkTo branch 2 from)) branches @?= map (\branch -> Just (branch, from)) branches
            map branchAt [forkTo branch 2 from | branch <- branches] @?= map (const Nothing) branches
        ]
  where
    nammu = Branch "@Nammu" "nammu"
    hash (Ref it) = it
    startOf at = Conversation{at, passages = [], unfolded = mempty, lanes = mempty, sending = [], draft = "", trouble = Nothing}
    named' :: Mark -> Text
    named' branch = if branch == "nammu" then "Nammu" else branch.name

worldOf :: (Typeable state) => TVar state -> UTCTime -> World state
worldOf page since = World{state = readTVar page, change = \change -> atomically (modifyTVar' page \now -> changed (change (place now)) now), linked = \_ -> pure (), presence = pure Present, since}

-- | The world of a conversation's page, on a state that is the test's.
on :: Page -> World Conversation -> IO ()
on Page{world} here = case world of
    (run :: World state -> IO ()) | Just Refl <- eqT @state @Conversation -> run here
    _ -> fail "another page"
