-- | Which conversations an agent hears of that it wasn't in.
module FeedSpec (tests) where

import Control.Monad (void)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime (..), ZonedTime, addUTCTime, fromGregorian, utc, utcToZonedTime)
import Haskcord qualified
import Kushim (Entry (..), Ledger, ofKind)
import Kushim qualified
import Merkavah.Agent (onBranch)
import Merkavah.Discord.Internal qualified as Discord
import Merkavah.Event (newEvent)
import Merkavah.Feed
import Merkavah.Feed.Choice (gist)
import Merkavah.Feed.Talk hiding (heard)
import Merkavah.Moment (Moment (..), instant)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "feed"
        [ testCase "a conversation ends at a pause of five minutes, after sixty messages, and in its place" do
            sizes [said "#general" "Ada" minute "Baa." | minute <- [0, 4, 8, 13, 14]] @?= [3, 2]
            sizes [said "#general" "Ada" (fromIntegral number / 60) "Baa." | number <- [1 .. 130 :: Int]] @?= [60, 60, 10]
            sizes [said "#general" "Ada" 0 "Baa.", said "#wool" "Ada" 1 "Baa.", said "#general" "Ada" 2 "Baa."] @?= [2, 1]
        , testCase "a conversation has what became of its messages, and what came of it elsewhere" do
            let first = said "#general" "Ada" 0 "Nine sacks."
                second = said "#general" "Enki" 1 "Ten."
                happenings = map Said [first, second, (said "#general" "Ada" 2 "No."){answers = Just second.name}, (said "#wool" "Ada" 3 "Look."){answers = Just second.name}] <> [Edited second.name "Eleven.", Deleted first.name, Reacted second.name, Reacted second.name, Unreacted second.name]
            [(map (.text) (NonEmpty.toList one.messages), one.answered, one.reactions) | one <- conversationsIn happenings] @?= [(["Eleven.", "No."], 1, 1), (["Look."], 0, 0)]
        , testCase "a direct message is in no conversation" do
            sizes [(said "@Ada" "Ada" 0 "The goat is a secret."){isPrivate = True}] @?= []
        , testCase "talk that names the agent comes first, then that with its own words or those it likes, and nothing else" do
            let talk' = foldl' hear silence (map Said (ownWords <> concatMap snd topics))
                known' = Known{name = "nammu-2", own = talk'.own, everyone = talk'.everyone, past = []}
                chosen words' = map (.place) (map (\one -> NonEmpty.head one.messages) (about words' known' (filter (not . any (.isOwn) . (.messages)) (Map.elems talk'.conversations))))
            chosen [] @?= ["#named", "#canal", "#dredging"]
            chosen ["looms"] @?= ["#named", "#loom", "#canal"]
            about ["looms"] known' [] @?= []
        , testCase "a line has a sentence word for word, one with the agent's name if there is one" do
            let conversation = head' (conversationsIn (map Said [said "#general" "Ada" 0 "Hm. The goats   ate the barley! Well.", said "#general" "Enki" 1 "Which goats? All the barley?"]))
                everyone = Uses 100 (Map.fromList [(word, 90) | word <- ["the", "all", "well", "which"]])
                known' name = Known{name, own = mempty, everyone, past = []}
            gist (known' "nammu") conversation @?= "The goats ate the barley!"
            gist (known' "enki") (head' (conversationsIn [Said (said "#general" "Ada" 0 "The goats ate the barley. Ask Enki. Goats!")])) @?= "Ask Enki."
        , testCase "an agent is offered what is over, once, and nothing that it was in or was shown" $
            withLedger \ledger -> do
                let mirrored = mapM_ (Kushim.transact ledger . Kushim.extend "nammu/discord" . Haskcord.recorded)
                    everything _ = id
                    refreshed minute = refresh ledger "nammu" everything (momentIn minute)
                    offered = onBranch ledger "nammu/feed" (map (.event.text) <$> Kushim.query (Kushim.newest 1 mempty))
                    places text = [place | place <- ["#old", "#in", "#shown", "#read", "@Ada", "#good", "#going"], any (("in " <> place <> ",") `Text.isInfixOf`) text]
                void (Kushim.transact ledger (Kushim.extend "nammu" (newEvent ".discord-joined" [("mirror", "nammu/discord")] "")))
                mirrored [onDiscord 1 "#old" "Ada" -60 "Old."]
                begun <- refreshed 0 (reading [Discord.talk])
                mirrored
                    [ onDiscord 2 "#in" "Ada" 1 "Nine."
                    , onDiscord 3 "#in" "nammu" 2 "Ten."
                    , onDiscord 4 "#shown" "Ada" 3 "Seen."
                    , onDiscord 5 "#read" "Ada" 4 "Opened."
                    , onDiscord 6 "@Ada" "Ada" 5 "Secret."
                    , onDiscord 7 "#good" "Ada" 6 "The goats are out."
                    , onDiscord 8 "#good" "Enki" 7 "Again?"
                    , onDiscord 9 "#going" "Ada" 399 "Wait."
                    ]
                void (Kushim.transact ledger (Kushim.extend "nammu" (Haskcord.recorded (onDiscord 4 "#shown" "Ada" 3 "Seen."))))
                length <$> Discord.around ledger "nammu" (onDiscord 5 "#read" "Ada" 4 "Opened.") >>= (@?= 1)
                early <- refreshed 300 begun
                places <$> offered >>= (@?= [])
                later <- refreshed 400 early
                places <$> offered >>= (@?= ["#good"])
                -- a program that starts again knows as much
                _ <- refreshed 400 (reading [Discord.talk])
                length <$> onBranch ledger "nammu/feed" (Kushim.query mempty) >>= (@?= 2)
                end <- Kushim.transact ledger (Kushim.lookup "nammu")
                mapM (tellFeed ledger "nammu") end >>= (@?= Just True)
                told <- onBranch ledger "nammu" (map (.event.text) <$> Kushim.query (ofKind "feed"))
                told @?= ["Ada and Enki in #good, 2026-12-25 12:06, 2 messages: \"The goats are out.\"\n"]
                after <- Kushim.transact ledger (Kushim.lookup "nammu")
                mapM (tellFeed ledger "nammu") after >>= (@?= Just False)
                _ <- refreshed 1_000_000 later
                places <$> offered >>= (@?= ["#going"])
                void (Kushim.transact ledger (Kushim.extend "nammu" (Haskcord.recorded (onDiscord 9 "#going" "Ada" 399 "Wait."))))
                shownNow <- Kushim.transact ledger (Kushim.lookup "nammu")
                mapM (tellFeed ledger "nammu") shownNow >>= (@?= Just False)
        , testCase "some words of a message give the conversation around it, however long ago it was, and no direct one is offered" $
            withLedger \ledger -> do
                let mirrored = mapM_ (Kushim.transact ledger . Kushim.extend "nammu/discord" . Haskcord.recorded)
                void (Kushim.transact ledger (Kushim.extend "nammu" (newEvent ".discord-joined" [("mirror", "nammu/discord")] "")))
                mirrored [onDiscord number place "Ada" minute text | (number, place, minute, text) <- [(1, "#general", 0, "Baa."), (2, "#general", 10, "Who has the ram?"), (3, "#wool", 11, "Baa."), (4, "#general", 12, "Enki has  the ram,\nas ever."), (5, "#general", 13, "I see."), (6, "#general", 30, "Baa.")]]
                mirrored [onDiscord number "#noise" "Ada" 40 "Baa." | number <- [10 .. 1100]]
                Just found <- Discord.find False ledger "nammu" "enki has the ram, as"
                map (.event.text) <$> Discord.around ledger "nammu" found >>= (@?= ["Who has the ram?", "Enki has  the ram,\nas ever.", "I see."])
        ]
  where
    head' = foldr const (error "no conversation")

-- | What the agent says, and what others say in each place.
ownWords :: [Message]
ownWords = [(said "#own" "nammu" (fromIntegral number) "Dredging the canal and the sluice, silt by silt."){isOwn = True} | number <- [1 .. 30 :: Int]]

topics :: [(Text, [Message])]
topics =
    [ talkOf "#named" "Somebody should ask Nammu 2 about bread."
    , talkOf "#canal" "The canal has silt behind the sluice."
    , talkOf "#loom" "The loom broke."
    , talkOf "#dredging" "Dredging the canal begins tomorrow with oxen and ropes."
    ]
        <> [talkOf ("#" <> Text.show number) ("Sheep number " <> Text.show number <> " went to the market for bread and beer.") | number <- [1 .. 26 :: Int]]
  where
    talkOf place text = (place, [said place "Ada" 0 text, said place "Enki" 1 "Yes."])

sizes :: [Message] -> [Int]
sizes = map (NonEmpty.length . (.messages)) . conversationsIn . map Said

-- | The conversations by when they began.
conversationsIn :: [Happening] -> [Conversation]
conversationsIn happenings = map snd (Map.toList (Map.mapKeys (\name -> (Map.lookup name times, name)) (foldl' hear silence happenings).conversations))
  where
    times = Map.fromList [(message.name, instant message.at) | Said message <- happenings]

said :: Text -> Text -> NominalDiffTime -> Text -> Message
said place by minutes text = Message{name = place <> Text.show minutes, place, by, isOwn = False, isPrivate = False, at = momentIn minutes, text, answers = Nothing}

-- | A message of the agent's mirror, by its number, so many minutes after noon.
onDiscord :: Int -> Text -> Text -> NominalDiffTime -> Text -> Haskcord.Event
onDiscord number place by minutes text = Haskcord.Event{channel, message = Haskcord.MessageID (fromIntegral number), by = Just person, at = minutesIn minutes, what = Haskcord.Said{text, answers = Nothing, forwarded = False, pings = False, attachments = []}, before = Nothing}
  where
    channel = Haskcord.Channel{id = Haskcord.ChannelID 1, name = place, server = if "@" `Text.isPrefixOf` place then Nothing else Just (Haskcord.GuildID 1), within = Nothing}
    person = Haskcord.Person{id = Haskcord.UserID 1, name = by, who = if by == "nammu" then Haskcord.You else Haskcord.Human}

momentIn :: NominalDiffTime -> Moment
momentIn = Moment . minutesIn

minutesIn :: NominalDiffTime -> ZonedTime
minutesIn minutes = utcToZonedTime utc (addUTCTime (60 * minutes) (UTCTime (fromGregorian 2026 12 25) (12 * 3600)))

withLedger :: (Ledger -> IO a) -> IO a
withLedger action = withSystemTempDirectory "feed" \directory -> Kushim.withLedger (directory </> "ledger.db") action
