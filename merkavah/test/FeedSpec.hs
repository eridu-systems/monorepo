-- | The folds of channels, and what an agent hears of those that it wasn't in.
module FeedSpec (tests) where

import Control.Concurrent.Async (withAsync)
import Control.Monad (void)
import Data.Aeson (encode)
import Data.ByteString.Lazy qualified as Lazy
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (isInfixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (NominalDiffTime, UTCTime (..), ZonedTime, addUTCTime, fromGregorian, utc, utcToZonedTime)
import FakeServer
import Haskcord qualified
import Kushim (Entry (..), Ledger, Mark, Ref, ofKind, written)
import Kushim qualified
import Merkavah.Agent (Agent (..), awaitOn, onBranch)
import Merkavah.Channel.Internal qualified as Channel
import Merkavah.Discord.Internal qualified as Discord
import Merkavah.Event (known, newEvent)
import Merkavah.Feed.Reading
import Merkavah.Feed.Source (Source (..))
import Merkavah.Feed.Writing
import Merkavah.Inference (Endpoint (..), Key (..), Kind (..))
import Merkavah.Model (Model, model)
import Merkavah.Moment (Moment (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "feed"
        [ testCase "a fork of a channel has the folds of its past, which are written once, and then its own" $
            withLedger \shared -> withLedger \ledger -> withModel \chosen requests -> do
                let says :: Mark -> Mark -> NominalDiffTime -> Text -> IO Ref
                    says mark by hour text = Kushim.transact shared (Kushim.extend mark (Channel.said by Nothing (atHour hour) text))
                    foldAt hour = foldChannels chosen Nothing (Channel.channels (Channel.ledgerOf "board")){opened = \_ _ use -> use shared} ledger "nammu" (atHour hour)
                    folds mark = onBranch ledger mark (Kushim.query mempty)
                _ <- says "general" "Ada" -1 "Before its time."
                foldAt 0
                counted <- says "general" "Ada" 1 "Nine sacks."
                corrected <- says "general" "Enki" 2 "Ten."
                foldAt 3
                length <$> requests >>= (@?= 0)
                -- the piece ended before the message that comes a day after its first
                split <- says "general" "Ada" 26 "It was ten."
                foldAt 27
                map (.event.text) <$> folds "general/folds" >>= (@?= ["Fold 1."])
                Kushim.transact shared (Kushim.mark "goats" split)
                _ <- says "goats" "Enki" 28 "And the goats?"
                foldAt 60
                [first, second] <- folds "general/folds"
                [firstToo, other] <- folds "goats/folds"
                firstToo @?= first
                map (.event.text) [first, second, other] @?= ["Fold 1.", "Fold 2.", "Fold 3."]
                Text.lines <$> known ".messages" first @?= Just [written counted <> " Ada", written corrected <> " Enki"]
                shownTo <- requests
                [[text `isInfixOf` body | text <- ["Before its time.", "Nine sacks.", "Fold 1.", "It was ten.", "And the goats?"]] | body <- shownTo]
                    @?= [[False, True, False, False, False], [False, False, True, True, False], [False, False, True, True, True]]
                -- as after a restart
                foldAt 61
                length <$> requests >>= (@?= 3)
        , testCase "six folds are folded, and the next one is written after those six" $
            withLedger \shared -> withLedger \ledger -> withModel \chosen requests -> do
                let foldAt hour = foldChannels chosen Nothing (Channel.channels (Channel.ledgerOf "board")){opened = \_ _ use -> use shared} ledger "nammu" (atHour hour)
                foldAt 0
                mapM_ (\number -> Kushim.transact shared (Kushim.extend "general" (Channel.said "Ada" Nothing (atHour (25 * fromIntegral number)) "Baa."))) [1 .. 7 :: Int]
                foldAt 1000
                folds <- onBranch ledger "general/folds" (Kushim.query mempty)
                map (.event.text) folds @?= ["Fold " <> Text.show number <> "." | number <- [1 .. 8 :: Int]]
                known ".folds" (folds !! 6) @?= Just (Text.unwords (map (written . (.ref)) (take 6 folds)))
                bodies <- requests
                [("Fold " <> show number <> ".") `isInfixOf` last bodies | number <- [1 .. 7 :: Int]] @?= [True, True, True, True, True, True, False]
        , testCase "what was said in an hour is one piece, however late it is folded, up to 30,000 tokens" $
            withLedger \ledger -> withModel \chosen requests -> do
                let foldAt hour = foldChannels chosen Nothing (Discord.channels ["#general"]) ledger "nammu" (atHour hour)
                    says count text = mapM_ (\number -> Kushim.transact ledger (Kushim.extend "nammu/discord" (Haskcord.recorded (onDiscord number "#general" "Ada" 1 text)))) [1 .. count :: Int]
                says 1 "Old."
                foldAt 0
                says 250 "Baa."
                foldAt 100
                length <$> requests >>= (@?= 1)
                -- 60,000 tokens
                says 140 (Text.replicate 1_000 "a")
                foldAt 100
                length <$> requests >>= (@?= 3)
        , testCase "on Discord a direct message and a deleted one are in no fold" $
            withLedger \ledger -> withModel \chosen requests -> do
                let mirrored = mapM_ (Kushim.transact ledger . Kushim.extend "nammu/discord" . Haskcord.recorded)
                    foldAt hour = foldChannels chosen Nothing (Discord.channels ["#general", "@Ada"]) ledger "nammu" (atHour hour)
                mirrored [onDiscord 1 "#general" "Ada" 0 "Old."]
                foldAt 0
                mirrored [onDiscord 2 "#general" "Ada" 1 "Nine sacks.", onDiscord 3 "@Ada" "Ada" 1 "A secret.", onDiscord 4 "#general" "Ada" 1 "Oops.", (onDiscord 4 "#general" "Ada" 2 ""){Haskcord.what = Haskcord.Deleted, Haskcord.before = Just "Oops."}, onDiscord 5 "#wool" "Ada" 2 "Elsewhere."]
                foldAt 30
                bodies <- requests
                [[text `isInfixOf` body | text <- ["Old.", "Nine sacks.", "A secret.", "Oops.", "Elsewhere."]] | body <- bodies] @?= [[False, True, False, False, False]]
        , testCase "an agent is told once of the folds of which it saw at most half, and of one for all that it covers" $
            withLedger \ledger -> do
                let fold mark from about text = Kushim.transact ledger (Kushim.extend mark (newEvent "fold" ([("from", from), ("to", "2026-12-25 13:00")] <> about) text)) :: IO Ref
                    leaf mark hour messages = fold mark ("2026-12-25 1" <> hour <> ":00") [(".messages", Text.unlines messages)]
                    Agent start = readFeed Nothing ((/= Just "wool") . known "in") "nammu"
                    came count = within (void (awaitOn ledger "nammu/channel-folds" ((\found -> if length found < count then Nothing else Just ()) <$> Kushim.query mempty)))
                    told = do
                        Just end <- Kushim.transact ledger (Kushim.lookup "nammu")
                        isTold <- tellFeed ledger "nammu" end
                        newest <- onBranch ledger "nammu" (Kushim.query (Kushim.newest 1 (ofKind "feed")))
                        pure (isTold, map (drop 1 . Text.lines . (.event.text)) newest)
                void (Kushim.transact ledger (Kushim.extend "nammu" (Haskcord.recorded (onDiscord 4 "#general" "Ada" 0 "Seen."))))
                void (leaf "general/folds" "0" ["9 Ada"] "Before its time.")
                withAsync (start ledger) \_ -> do
                    came 1
                    void (leaf "general/folds" "1" ["4 Ada", "5 nammu", "6 Ada"] "It saw most of this.")
                    void (leaf "wool/folds" "1" ["7 Ada"] "It doesn't want this.")
                    void (leaf "general/folds" "2" ["4 Ada", "8 Ada"] "Half.")
                    came 4
                    told >>= (@?= (True, [["Half."]]))
                    fst <$> told >>= (@?= False)
                    one <- leaf "general/folds" "3" ["10 Ada"] "One."
                    two <- leaf "general/folds" "3" ["11 nammu"] "Two."
                    void (fold "general/folds" "2026-12-25 13:00" [(".folds", Text.unwords (map written [one, two]))] "Both.")
                    came 7
                    told >>= (@?= (True, [["Both."]]))
                    three <- leaf "general/folds" "3" ["12 Ada"] "Three."
                    void (fold "general/folds" "2026-12-25 13:00" [(".folds", Text.unwords (map written [two, three]))] "It was told of a part.")
                    came 9
                    told >>= (@?= (True, [["Three."]]))
        , testCase "some words of a message or its name in a fold give the conversation around it, however long ago it was" $
            withLedger \ledger -> do
                let mirrored = mapM_ (Kushim.transact ledger . Kushim.extend "nammu/discord" . Haskcord.recorded)
                void (Kushim.transact ledger (Kushim.extend "nammu" (newEvent ".discord-joined" [("mirror", "nammu/discord")] "")))
                mirrored [onDiscord number place "Ada" (minute / 60) text | (number, place, minute, text) <- [(1, "#general", 0, "Baa."), (2, "#general", 10, "Who has the ram?"), (3, "#wool", 11, "Baa."), (4, "#general", 12, "Enki has  the ram,\nas ever."), (5, "#general", 13, "I see."), (6, "#general", 30, "Baa.")]]
                mirrored [onDiscord number "#noise" "Ada" 1 "Baa." | number <- [10 .. 1100]]
                Just found <- Discord.find False ledger "nammu" "enki has the ram, as"
                Just named <- Discord.find False ledger "nammu" (Discord.shortOf found.message)
                named.message @?= found.message
                map (.event.text) <$> Discord.around ledger "nammu" found >>= (@?= ["Who has the ram?", "Enki has  the ram,\nas ever.", "I see."])
        ]

within :: IO a -> IO a
within action = timeout 20_000_000 action >>= maybe (assertFailure "it doesn't come") pure

-- | A model that answers "Fold 1.", "Fold 2." and so on, and the bodies of the requests so far.
withModel :: (Model -> IO [String] -> IO a) -> IO a
withModel action = do
    count <- newIORef (0 :: Int)
    let reply _ = do
            number <- atomicModifyIORef' count \before -> (before + 1, before + 1)
            pure . Stream $
                [ "{\"type\":\"message_start\",\"message\":{\"model\":\"claude\",\"usage\":{\"input_tokens\":1}}}"
                , "{\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"" <> encodeUtf8 ("Fold " <> Text.show number <> ".") <> "\"}}"
                , "{\"type\":\"content_block_stop\",\"index\":0}"
                , "{\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"output_tokens\":5}}"
                ]
    withReplies reply \url seen -> action (model Endpoint{url, key = NoKey, kind = Messages} "claude") (map (\one -> show (Lazy.toStrict (encode one.body))) <$> seen)

-- | A message of the agent's mirror, by its number.
onDiscord :: Int -> Text -> Text -> NominalDiffTime -> Text -> Haskcord.Event
onDiscord number place by hour text = Haskcord.Event{channel, message = Haskcord.MessageID (fromIntegral number), by = Just person, at = zoned hour, what = Haskcord.Said{text, answers = Nothing, forwarded = False, pings = Nothing, addressed = False, attachments = []}, before = Nothing}
  where
    channel = Haskcord.Channel{id = Haskcord.ChannelID 1, name = place, server = if "@" `Text.isPrefixOf` place then Nothing else Just (Haskcord.GuildID 1), within = Nothing}
    person = Haskcord.Person{id = Haskcord.UserID 1, name = by, who = if by == "nammu" then Haskcord.You else Haskcord.Human}

atHour :: NominalDiffTime -> Moment
atHour = Moment . zoned

-- | So many hours after noon.
zoned :: NominalDiffTime -> ZonedTime
zoned hour = utcToZonedTime utc (addUTCTime (3600 * hour) (UTCTime (fromGregorian 2026 12 25) (12 * 3600)))

withLedger :: (Ledger -> IO a) -> IO a
withLedger action = withSystemTempDirectory "feed" \directory -> Kushim.withLedger (directory </> "ledger.db") action
