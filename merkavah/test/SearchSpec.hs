-- | An agent finds its own past by its words.
module SearchSpec (tests) where

import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, void)
import Data.Aeson (Value, object, (.=))
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (LocalTime (..), TimeOfDay (..), ZonedTime (..), fromGregorian, utc)
import Goat
import Haskcord (Action (..), Channel (..), ChannelID (..), Event (..), MessageID (..), Person (..), Ping (..), UserID (..), Who (..), recorded, showing)
import Kushim (Ledger, Mark, Ref (..))
import Kushim qualified
import Merkavah.Discord.Name (nameOf)
import Merkavah.Event hiding (told)
import Merkavah.Event qualified
import Merkavah.Inference (Call (..), Message (..))
import Merkavah.Me (meOn, mustKnow)
import Merkavah.Memory.Search
import Merkavah.Moment (Moment (..))
import Merkavah.Run (fork)
import Merkavah.Word (word)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "search"
        [ testCase "words are found in what was said, read, done and remembered, whatever their form" $ withLedger \ledger -> do
            told ledger "nammu" 1 "enki" "The tariff on rye is due."
            ran ledger "nammu" "grep tariffs accounts" "nobody paid"
            Kushim.transact ledger (void (Kushim.extend "nammu" (folded (day 4) 1 (Folds (pure (Ref (Text.replicate 64 "a")))) (Just "2026-12-01 09:00") (Just "2026-12-02 09:00") Nothing "Enki wanted a tariff.")))
            sort . map (Text.takeWhile (/= ' ') . (.header)) <$> search (meOn ledger "nammu") "tariff" >>= (@?= ["call", "folded", "told"])
            texts ledger "paid" >>= (@?= ["nobody paid"])
            map (.excerpt) <$> search (meOn ledger "nammu") "rye" >>= (@?= ["The tariff on «rye» is due."])
            told ledger "nammu" 5 "enki" "Rye again."
            map (.text) <$> latest (meOn ledger "nammu") "rye" >>= (@?= ["Rye again.", "The tariff on rye is due."])
        , testCase "what happened on Discord is found by who said it and where, and by the message's name" $ withLedger \ledger -> do
            let message = MessageID 7
                happening what = recorded Event{channel = Channel{id = ChannelID 1, name = "#general", server = Nothing, within = Nothing}, message, by = Just Person{id = UserID 1, name = "alice", who = Human}, at = let Moment at = day 1 in at, what, before = Nothing}
            Kushim.transact ledger do
                _ <- Kushim.extend "nammu" (happening Said{text = "the rye", answers = Nothing, forwarded = False, pings = Just Loud, addressed = True, attachments = []})
                void (Kushim.extend "nammu" (happening Reacted{emoji = "👍", to = Nothing}))
            [hit] <- search (meOn ledger "nammu") "by=alice in=#general rye"
            (.event) <$> around (meOn ledger "nammu") (word (nameOf message)) >>= (@?= hit{excerpt = "the rye"})
        , testCase "a message with a picture is found by its words, and nothing by the picture's" $ withLedger \ledger -> do
            [kid, grown] <- mapM (Kushim.transact ledger . Kushim.extend "nammu") [asBase64, asBytes]
            told ledger "nammu" 1 "enki" ("Look: " <> showing "kid.png" kid <> " " <> showing "goat.png" grown)
            texts ledger "goat" >>= (@?= ["Look: ![kid.png] ![goat.png]"])
            mapM (texts ledger) ["png look", "IHDR", "bytes", goat64] >>= (@?= [["Look: ![kid.png] ![goat.png]"], [], [], []])
        , testCase "a query may have any text in it" $ withLedger \ledger -> do
            told ledger "nammu" 1 "enki" "the rye-tariff, and barley"
            told ledger "nammu" 2 "enki" "a tariff on rye"
            counts <- forM queries \(query, _) -> (query,) . length <$> texts ledger query
            counts @?= queries
        , testCase "by= finds who said it, and not who wrote about it" $ withLedger \ledger -> do
            told ledger "nammu" 1 "enki" "a tariff"
            told ledger "nammu" 2 "alice" "by=enki tariff"
            texts ledger "by=enki tariff" >>= (@?= ["a tariff"])
        , testCase "around a name are the events before and after it, and the others that have it" $ withLedger \ledger -> do
            -- so many that some share a name
            refs <- Kushim.transact ledger (forM [1 .. 1500 :: Int] \number -> Kushim.extend "nammu" (Merkavah.Event.told "enki" (day 1) (jar number)))
            [hit] <- search (meOn ledger "nammu") "\"jar 1000\""
            found <- around (meOn ledger "nammu") hit.name
            (map (.text) found.before, found.event.text, map (.text) found.after) @?= (map jar [995 .. 999], jar 1000, map jar [1001 .. 1005])
            let shared = Map.filter ((> 1) . length) (Map.fromListWith (<>) (zip (map word refs) (map (pure . jar) [1 ..])))
            assertBool "no two events share a name" (not (null shared))
            forM_ (take 3 (Map.toList shared)) \(name, newestFirst) -> do
                newest <- around (meOn ledger "nammu") name
                map (.text) (newest.event : newest.namesakes) @?= newestFirst
            try (around (meOn ledger "nammu") "nobody") >>= either (\(_ :: IOException) -> pure ()) (\_ -> assertFailure "nobody is found")
        , testCase "a fork finds what was there before it and its own, and nobody else's" $ withLedger \ledger -> do
            told ledger "nammu" 1 "enki" "rye one"
            fork ledger "nammu" Nothing "scout" "Count."
            told ledger "nammu" 2 "enki" "rye two"
            told ledger "scout" 3 "enki" "rye three"
            told ledger "other" 4 "enki" "rye four"
            map (.text) <$> latest (meOn ledger "nammu") "rye" >>= (@?= ["rye two", "rye one"])
            map (.text) <$> latest (meOn ledger "scout") "rye" >>= (@?= ["rye three", "rye one"])
        , testCase "what came over from Merkavah 2 is found, by the name it had there too" $ withLedger \ledger -> do
            Kushim.transact ledger do
                void (Kushim.extend "nammu" (newEvent "message" ([("by", "enki"), (".was", "lusab-b4")] <> timed (day 1)) "rye"))
            [hit] <- search (meOn ledger "nammu") "rye"
            (.event.name) <$> around (meOn ledger "nammu") "lusab-b4" >>= (@?= hit.name)
        , testCase "a name whole comes before a later one that only goes on from it" $ withLedger \ledger -> do
            goesOn <- Kushim.transact ledger (Kushim.extend "nammu" (Merkavah.Event.told "enki" (day 9) "the one that goes on"))
            Kushim.transact ledger (void (Kushim.extend "nammu" (newEvent "message" ([("by", "enki"), (".was", word goesOn)] <> timed (day 1)) "the name whole")))
            found <- around (meOn ledger "nammu") (word goesOn)
            (found.event.text, map (.text) found.namesakes) @?= ("the name whole", ["the one that goes on"])
        , testCase "of two near-copies the older stays, and one that merely shares a sentence stays too" $ withLedger \ledger -> do
            let account = Text.unwords ["ewe" <> Text.pack (show number) | number <- [1 .. 40 :: Int]] <> " tariff"
                cousin = Text.unwords (take 9 (Text.words account)) <> " and a tariff of barley"
            told ledger "nammu" 1 "enki" account
            told ledger "nammu" 2 "enki" cousin
            Kushim.transact ledger (void (Kushim.extend "nammu" (folded (day 4) 1 (Folds (pure (Ref (Text.replicate 64 "a")))) Nothing Nothing Nothing ("I remember that " <> account))))
            sort . map (.text) <$> search (meOn ledger "nammu") "tariff" >>= (@?= sort [account, cousin])
        , testCase "what somebody said comes before the agent's own working that fits as well" $ withLedger \ledger -> do
            let said = Text.unwords ["ewe" <> Text.pack (show number) | number <- [1 .. 20 :: Int]] <> " tariff"
                worked = Text.unwords ["ram" <> Text.pack (show number) | number <- [1 .. 20 :: Int]] <> " tariff"
            ran ledger "nammu" worked "nobody paid"
            told ledger "nammu" 2 "enki" said
            take 1 . map (.text) <$> search (meOn ledger "nammu") "tariff" >>= (@?= [said])
        , testCase "all the retellings go, and not only the first of them" $ withLedger \ledger -> do
            -- the retellings are near the account and not near one another, and the account itself comes last
            let account = Text.unwords ["ewe" <> Text.pack (show number) | number <- [1 .. 40 :: Int]] <> " tariff"
                retelling beast = account <> " " <> Text.unwords [beast <> Text.pack (show number) | number <- [1 .. 40 :: Int]]
            told ledger "nammu" 1 "enki" account
            told ledger "nammu" 2 "enki" (retelling "ram")
            told ledger "nammu" 3 "enki" (retelling "goat")
            map (.text) <$> latest (meOn ledger "nammu") "tariff" >>= (@?= [account])
        , testCase "a near-copy is one although its quotes have been escaped, as a tool's answer has them" $ withLedger \ledger -> do
            let spoken =
                    Text.unwords $
                        ["ewe" <> Text.pack (show number) | number <- [1 .. 10 :: Int]]
                            <> ["\"one\""]
                            <> ["ewe" <> Text.pack (show number) | number <- [11 .. 20 :: Int]]
                            <> ["\"two\""]
                            <> ["ewe" <> Text.pack (show number) | number <- [21 .. 30 :: Int]]
                            <> ["\"three\"", "tariff"]
                escaped = Text.replace "\"" "\\\"" spoken
            told ledger "nammu" 1 "enki" spoken
            told ledger "nammu" 2 "enki" escaped
            map (.text) <$> search (meOn ledger "nammu") "tariff" >>= (@?= [spoken])
        , testCase "a search on a branch that the ledger hasn't says so, rather than finding nothing" $ withLedger \ledger -> do
            told ledger "nammu" 1 "enki" "The tariff on rye is due."
            complaint <- try (search (meOn ledger "enlil") "tariff")
            case complaint of
                Right found -> assertFailure ("found " <> show (length (found :: [Hit])) <> " on a branch that isn't there")
                Left error' -> forM_ ["enlil", "nammu"] \name -> assertBool (show name <> " is not in " <> show error') (Text.isInfixOf name (Text.pack (show (error' :: IOException))))
        , testCase "but a ledger with nothing in it yet is quiet, as a new agent's is before its first word" $
            withSystemTempDirectory "search" \directory -> Kushim.withLedger (directory </> "ledger.db") \ledger ->
                search (meOn ledger "nammu") "tariff" >>= (@?= [])
        , testCase "and an agent is refused a ledger that has never heard of its branch, as a session puts the two together from its surroundings" $
            withSystemTempDirectory "search" \directory -> Kushim.withLedger (directory </> "ledger.db") \ledger -> do
                Kushim.transact ledger (Kushim.append Nothing (newEvent ".started-in" [] "") >>= Kushim.mark "nammu/process")
                mustKnow ledger "nammu"
                refused <- try (mustKnow ledger "enlil")
                either (\error' -> assertBool (show error') ("enlil" `Text.isInfixOf` Text.pack (show (error' :: IOException)))) (const (assertFailure "a branch that isn't there was allowed")) refused
        , testCase "and so is one where the agent's program has only started, which is what a new agent's looks like" $
            withSystemTempDirectory "search" \directory -> Kushim.withLedger (directory </> "ledger.db") \ledger -> do
                Kushim.transact ledger (Kushim.append Nothing (newEvent ".started-in" [] "") >>= Kushim.mark "nammu/process")
                search (meOn ledger "nammu") "tariff" >>= (@?= [])
        ]
  where
    queries = [("rye-tariff", 1), ("\"tariff on\"", 1), ("\"tariff on", 1), ("tar*", 2), ("barley OR on", 2), ("OR barley OR", 1), ("AND NOT (", 0), ("rye - * tariff", 2), ("it's", 0), ("", 0), ("\"", 0), ("text:rye", 0), ("by=enki 2026-12-02", 1)]
    jar number = "jar " <> Text.pack (show (number :: Int))
    withLedger :: (Ledger -> IO a) -> IO a
    withLedger action = withSystemTempDirectory "search" \directory -> Kushim.withLedger (directory </> "ledger.db") \ledger -> do
        -- the index is known by the first event, which would be the same in several tests
        _ <- Kushim.transact ledger (Kushim.extend "nammu" (newEvent ".place" [] (Text.pack directory)))
        action ledger
    told ledger branch number by text = Kushim.transact ledger (void (Kushim.extend branch (Merkavah.Event.told by (day number) text)))
    texts ledger query = map (.text) <$> search (meOn ledger "nammu") query

day :: Int -> Moment
day number = Moment (ZonedTime (LocalTime (fromGregorian 2026 12 number) (TimeOfDay 9 0 0)) utc)

-- | A call and its answer.
ran :: Ledger -> Mark -> Text -> Text -> IO ()
ran ledger branch code = called ledger branch "haskell" (object ["code" .= code])

called :: Ledger -> Mark -> Text -> Value -> Text -> IO ()
called ledger branch tool arguments said = Kushim.transact ledger do
    calls <- mapM (Kushim.extend branch) (output (Ref (Text.replicate 64 "b")) (ToolCall Call{callID = "one", tool, arguments}))
    mapM_ (\call -> Kushim.extend branch (result call "one" (day 3) False False [] said)) calls
