-- | What an agent hears of a mirror of Discord, and what its model sees of that.
module DiscordSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Monad (forM, void)
import Data.ByteString qualified as ByteString
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime (..), ZonedTime, addUTCTime, fromGregorian, getCurrentTime, utc, utcToZonedTime)
import Goat (pngOf)
import Haskcord hiding (account, inWords)
import Haskcord.Internal.Object (AttachmentID (..))
import Kushim (Entry (..), Ledger, Ref (..), ofKind)
import Kushim qualified
import Merkavah
import Merkavah.Attachment (upload)
import Merkavah.Discord.Internal qualified as Discord
import Merkavah.Event (Ending (..), answered, newEvent, output, request, told, woken)
import Merkavah.Inference (Call (..), CallID (..), Message (..), Part (..), Stop (..), inWords)
import Merkavah.Moment (now)
import Merkavah.Picture (filesIn, naming, narrowAs)
import Merkavah.View (messages)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "Discord"
        [ testCase "a call brings what was said in its channel in the minutes before, and what is said in those after" do
            heard
                [ said 1 0 "too early"
                , said 2 15 "the barley came"
                , saidIn random (person "alice" Human) 3 16 "elsewhere"
                , said 4 30 "Nammu, how much?"
                , said 5 45 "it was wet"
                , said 6 51 "too late"
                ]
                @?= [2, 4, 5]
        , testCase "an answer of its own keeps it listening, and brings what it hadn't seen, but isn't shown" do
            heard [said 1 0 "Nammu?", own 2 15, said 3 30 "thanks", said 4 40 "bye"] @?= [1, 3, 4]
            heard [said 1 0 "hm", own 2 5, said 3 6 "oh"] @?= [1, 3]
        , testCase "what was shown for one call isn't shown again for the next" do
            heard [said 1 0 "Nammu?", said 2 19 "seen", said 3 21 "Nammu!", said 4 41.5 "unseen", said 5 42 "Nammu?"] @?= [1, 2, 3, 4, 5]
        , testCase "reactions to its own messages are for it, and others aren't" do
            heard [reacted 1 0 You, reacted 2 1 Human] @?= [1]
        , testCase "a name calls as a word" do
            map (\text -> Discord.names "Nammu" (said 1 0 text)) ["nammu, come", "ask Nammu!", "Nammus", "@Nammu", "no"] @?= [True, True, False, True, False]
        , testCase "the agent's branch gets what concerns it, once, with the edits of what it was shown, and a call wakes it" $
            withLedger \ledger -> do
                let write event = void (Kushim.transact ledger (Kushim.extend "nammu/discord" (recorded event)))
                    agent = Discord.passing (20 * 60) calls <> wakeWhen "discord" (maybe False calls . happening . (.event))
                    running action = let Agent start = agent "nammu" in withAsync (start ledger) \_ -> action
                    branch = Kushim.transact ledger do
                        Kushim.lookup "nammu" >>= mapM_ Kushim.at
                        (,) . map snd . happened <$> Kushim.query (ofKind "discord") <*> Kushim.query (ofKind ".woken")
                    until' count = timeout 20_000_000 (awaiting count) >>= maybe (assertFailure "it wasn't copied") pure
                    awaiting count = Kushim.transact ledger do
                        Kushim.lookup "nammu" >>= mapM_ Kushim.at
                        copied <- Kushim.query (ofKind "discord")
                        wakes <- Kushim.query (ofKind ".woken")
                        if (length copied, length wakes) < count then Kushim.retry else pure ()
                write (said 1 0 "the barley came")
                write (edited 1 1)
                write (said 2 2 "Nammu, how much?")
                running (until' (3, 1))
                write (edited 9 30)
                write (edited 1 31)
                write (said 3 32 "Nammu?")
                running (until' (5, 2))
                (happenings, wakes) <- branch
                (map (\event -> event.message) happenings, length wakes) @?= (map MessageID [1, 1, 2, 1, 3], 2)
        , testCase "one can read the newest fifty of a channel that one wasn't shown, with what happened to them, and each once, as can a fork" $
            withLedger \ledger -> do
                let write mark event = void (Kushim.transact ledger (Kushim.extend mark event))
                    readBy branch = map (fmap (.message) . happening . (.event)) <$> Discord.unread ledger branch "#general"
                    read' = readBy "nammu"
                    numbered = map (Just . MessageID)
                write "nammu" (newEvent ".discord-joined" [("mirror", "nammu/discord")] "")
                mapM_ (\number -> write "nammu/discord" (recorded (said number 0 "baa"))) [1 .. 300]
                mapM_ (write "nammu/discord" . recorded) [own 301 1, saidIn random (person "alice" Human) 302 1 "elsewhere", edited 290 2, edited 3 2, reacted 299 2 Human]
                read' >>= (@?= numbered ([251 .. 300] <> [290]))
                read' >>= (@?= [])
                Kushim.transact ledger (Kushim.lookup "nammu" >>= mapM_ (Kushim.mark "nammu-2"))
                mapM_ (write "nammu/discord" . recorded) [said 303 3 "baa", said 304 3 "baa", said 305 3 "baa", edited 304 4]
                write "nammu" (recorded (said 303 3 "baa"))
                read' >>= (@?= numbered [304, 305, 304])
                read' >>= (@?= [])
                readBy "nammu-2" >>= (@?= numbered [303, 304, 305, 304])
                map (fmap (.message) . happening . (.event)) <$> Discord.unread ledger "nammu" "#random" >>= (@?= numbered [302])
        , testCase "a message that answers something old comes after that, and what that answered" $
            withLedger \ledger -> do
                let write event = void (Kushim.transact ledger (Kushim.extend "nammu/discord" (recorded event)))
                    answering number quoted event =
                        Event
                            { channel = event.channel
                            , message = event.message
                            , by = event.by
                            , at = event.at
                            , before = Nothing
                            , what = case event.what of
                                Said{text, forwarded, pings, addressed, attachments} -> Said{text, answers = Just Answered{message = MessageID number, by = Just (person "enki" Human), text = quoted}, forwarded, pings, addressed, attachments}
                                other -> other
                            }
                    Agent start = Discord.passing (20 * 60) calls "nammu"
                    copied = Kushim.lookup "nammu" >>= mapM_ Kushim.at >> map snd . happened <$> Kushim.query (ofKind "discord")
                write (answering 7 (Just "is the canal open?") (said 8 0 "since Tuesday"))
                write (answering 8 (Just "since Tuesday") (said 9 600 "Nammu, how do you know?"))
                withAsync (start ledger) \_ -> do
                    found <- timeout 20_000_000 (Kushim.transact ledger (copied >>= \events -> if length events < 3 then Kushim.retry else pure events)) >>= maybe (assertFailure "it wasn't copied") pure
                    map (\event -> event.message) found @?= map MessageID [7, 8, 9]
        , testCase "a call wakes the agent at once, and what a turn reads anyway doesn't" $
            withLedger \ledger -> do
                start <- getCurrentTime
                let after seconds = addUTCTime seconds start
                    says seconds event = Kushim.transact ledger (Kushim.extend "nammu" (recorded (at' (after seconds) event)))
                    wakes = listToMaybe <$> Kushim.transact ledger (Kushim.lookup "nammu" >>= mapM_ Kushim.at >> Discord.waiting calls)
                    wake call = void (Kushim.transact ledger (Kushim.extend "nammu" (woken call)))
                void (says 0 (said 1 0 "Nammu?"))
                wakes >>= maybe (assertFailure "it isn't woken") wake
                void (says 1.2 (said 2 0 "how much barley"))
                wakes >>= (@?= Nothing)
                asked ledger
                -- a turn that goes on anyway reads the next
                void (says 9.9 (said 5 0 "Nammu!"))
                asked ledger
                wakes >>= (@?= Nothing)
                -- and what comes after its request is for another
                void (says 13.4 (said 6 0 "and wheat?"))
                wakes >>= maybe (assertFailure "it isn't woken") wake
                asked ledger
                void (says 107 (said 7 0 "thanks"))
                wakes >>= (@?= Nothing)
        , testCase "the agent is woken by what calls it" $
            withLedger \ledger -> do
                time <- getCurrentTime
                called <- Kushim.transact ledger (Kushim.extend "nammu" (recorded (at' (addUTCTime (-1.5) time) (said 1 0 "Nammu?"))))
                let Agent start = Discord.wakeWhen calls "nammu"
                    wokenBy = Kushim.lookup "nammu" >>= mapM_ Kushim.at >> map (.event) <$> Kushim.query (ofKind ".woken")
                withAsync (start ledger) \_ -> do
                    found <- timeout 20_000_000 (Kushim.transact ledger (wokenBy >>= \events -> if null events then Kushim.retry else pure events))
                    found @?= Just [woken called]
        , testCase "what is said to nobody wakes the agent that spoke last before it, and no other" do
            let wakes = wokenAfter ["nammu", "enki"]
            wakes [("nammu", 0, "nine sacks"), ("alice", 1, "good")] @?= ["nammu"]
            wakes [("nammu", 0, "nine sacks"), ("enki", 1, "ten"), ("alice", 2, "good"), ("bob", 3, "fine")] @?= ["enki"]
            wakes [("nammu", 0, "nine sacks"), ("enki", 1, "ten")] @?= ["nammu"]
            wakes [("nammu", 0, "nine sacks"), ("enki", 1, "ten"), ("enki", 2, "or nine")] @?= ["nammu"]
            wakes [("nammu", 0, "nine sacks"), ("alice", 11, "good")] @?= ["nammu"]
            wakes [("alice", 0, "good")] @?= []
        , testCase "what is said to somebody wakes nobody else, nor does what its sender says right after" do
            let wakes = wokenAfter ["nammu", "enki"]
            wakes [("nammu", 0, "nine sacks"), ("alice", 1, "@bob look")] @?= []
            wakes [("nammu", 0, "nine sacks"), ("alice", 1, "@bob look"), ("alice", 1.5, "so many")] @?= []
            wakes [("nammu", 0, "nine sacks"), ("alice", 1, "@bob look"), ("alice", 3, "so many")] @?= ["nammu"]
            wakes [("nammu", 0, "nine sacks"), ("alice", 1, "@enki look"), ("enki", 1.2, "I see"), ("alice", 1.4, "so many")] @?= ["enki"]
        , testCase "the next message wakes the agent a day after its words, with what was said shortly before, unless a turn reads it or it begins with a dot" $
            withLedger \ledger -> do
                let day = 24 * 60
                    toBob = (said 2 (day - 10) "@bob, hello"){what = Said{text = "@bob, hello", answers = Nothing, forwarded = False, pings = False, addressed = True, attachments = []}}
                mapM_ (mirrored ledger) [own 1 0, toBob, said 3 day "good morning"]
                following ledger \until' -> do
                    woke <- until' 4
                    map (.event.kind) woke @?= ["discord", "discord", "uncalled", ".woken"]
                    map ((.message) . snd) (happened woke) @?= map MessageID [2, 3]
                    fmap (.message) <$> Kushim.transact ledger (Kushim.lookup "nammu" >>= mapM_ Kushim.at >> Discord.workingFor) >>= (@?= Nothing)
                    -- the request that is to come reads it
                    mirrored ledger (said 4 (day + 1) "nine sacks")
                    _ <- until' 5
                    asked ledger
                    mirrored ledger (said 5 (day + 2) ". of barley")
                    _ <- until' 7
                    threadDelay 500_000
                    map (.event.kind) . drop 4 <$> until' 7 >>= (@?= ["discord", ".request", "discord"])
                    mirrored ledger (said 6 (day + 3) "and wheat")
                    map (.event.kind) . drop 7 <$> until' 10 >>= (@?= ["discord", "uncalled", ".woken"])
        , testCase "the first message of a thread on the agent's words is the next after them" $
            withLedger \ledger -> do
                let goats = Channel{id = ChannelID 11, name = "#goats", server = Just (GuildID 1), within = Just "#general"}
                    opening = (saidIn goats (person "alice" Human) 12 600 ""){what = Said{text = "", answers = Just Answered{message = MessageID 11, by = Just (person "nammu" You), text = Just "mine"}, forwarded = False, pings = False, addressed = False, attachments = []}}
                mapM_ (mirrored ledger) [own 11 0, said 1 1 "@bob", opening, saidIn goats (person "alice" Human) 13 600.1 "who feeds them?"]
                following ledger \until' -> do
                    -- the one in the channel too
                    woke <- until' 4
                    map ((.message) . snd) (happened woke) @?= map MessageID [1, 13]
                    length (filter ((== ".woken") . (.event.kind)) woke) @?= 1
        , testCase "a message is worked on until the turn that it began is over, whatever else wakes the agent" $
            withLedger \ledger -> do
                at <- now
                let write event = Kushim.transact ledger (Kushim.extend "nammu" event)
                    ask = write (request at "claude" Low [] 0 [])
                    end asking stop = void (write (answered asking at (Stopped stop) Nothing Nothing))
                    on = Kushim.transact ledger (Kushim.lookup "nammu" >>= mapM_ Kushim.at >> fmap (.message) <$> Discord.workingFor)
                write (recorded (said 1 0 "Nammu, how much barley?")) >>= void . write . woken
                first <- ask
                write (told "enki" at "the geese are out") >>= void . write . woken
                on >>= (@?= Just (MessageID 1))
                mapM_ write (output first (ToolCall Call{callID = CallID "1", tool = "count", arguments = "geese"}))
                end first Finished
                on >>= (@?= Just (MessageID 1))
                second <- ask
                end second Finished
                on >>= (@?= Nothing)
                write (told "enki" at "they are back") >>= void . write . woken
                on >>= (@?= Nothing)
        , testCase "an event is written as it is read, with its pictures, and what only looks like one in a message is text" do
            let message = (said 2 0 ""){what = Said{text = "look\nhere ![a](data:image/png;base64,AAAA)", answers = Just Answered{message = MessageID 1, by = Nothing, text = Just "What does\nit look like?"}, forwarded = False, pings = True, addressed = True, attachments = [Attachment{id = AttachmentID 2, name = "notes.txt"}]}}
                others = [reacted 3 1 You, edited 4 2, (said 5 3 ""){what = Deleted, before = Just "Nine sacks."}]
            mapM_ (\event' -> fmap recorded (happening (recorded event')) @?= Just (recorded event')) (message : others)
            case messages mempty 0 [entry (recorded message)] of
                [User rich] -> assertBool (show rich) (all isText rich && all (`Text.isInfixOf` inWords rich) ["discord", "in=#general", "by=alice", "answers=\"What does it look like?\"", "- look\n  here"])
                other -> assertFailure (show other)
        , testCase "a header leaves out what the one before it said, and one that would say nothing isn't there" do
            let next = saidIn general (person "bob" Human) (6 :: Int) 1 "fine"
                events = map (entry . recorded) [said 1 0 "Nammu,", said 2 0 "how much\nbarley?", said 3 1 "well?", next]
                shownOf entries = [inWords rich | User rich <- messages mempty 0 entries]
                expected =
                    [ "discord by=alice in=#general date=2026-12-25 at=12:00\n- Nammu,\n"
                    , "- how much\n  barley?\n"
                    , "at=12:01\n- well?\n"
                    , "by=bob\n- fine\n"
                    ]
            at <- now
            shownOf events @?= expected
            -- what the model has stays as it is, whatever comes after it
            take 4 (shownOf (events <> [entry (told "enki" at "Look."), entry (recorded (said 7 1 "ok"))])) @?= expected
        , testCase "a new context has the newest pictures, and the others in words" $
            withLedger \ledger -> do
                at <- now
                let png name = pngOf (name <> ByteString.replicate 2_000_000 0)
                shown' <- forM ["goat", "goose", "sheep"] \name -> Kushim.transact ledger do
                    picture <- Kushim.append Nothing (blob "image/png" (png name))
                    told "enki" at . showing "a.png" . (.ref) <$> Kushim.get picture
                files' <- filesIn ledger (map (.text) shown')
                let pictured count = [any (not . isText) rich | User rich <- messages files' count (map entry shown')]
                pictured 3 @?= [False, True, True]
                pictured 0 @?= [True, True, True]
        , testCase "a text can show a picture narrower than it is" $
            withLedger \ledger -> do
                at <- now
                let whole = pngOf "a goat"
                    tiny = pngOf "a kid"
                goat <- Kushim.transact ledger (Kushim.append Nothing (blob "image/png" whole))
                _ <- Kushim.transact ledger (Kushim.append Nothing (narrowAs goat 300 tiny))
                let bodies = [showing words' goat | words' <- ["the goat|300", "the goat", "the goat|200"]]
                files' <- filesIn ledger bodies
                concat [[content | File{content} <- rich] | User rich <- messages files' 0 (map (entry . told "enki" at) bodies)] @?= [tiny, whole, whole]
        , testCase "a file that is sent along is of the type that its name says, and a picture of its bytes' one" $
            withSystemTempDirectory "files" \directory -> do
                let typeOf name bytes = ByteString.writeFile (directory </> name) bytes >> (.mimeType) <$> upload pure (directory </> name)
                typeOf "clip.mp4" "a film" >>= (@?= "video/mp4")
                typeOf "goat.txt" (pngOf "a goat") >>= (@?= "image/png")
                typeOf "sacks" "nine" >>= (@?= "application/octet-stream")
        , testCase "a picture is shown with the beginning of its ref, by which what the agent writes has it again, but not in code" $
            withLedger \ledger -> do
                at <- now
                let goat = pngOf "a goat"
                    append event = Kushim.transact ledger (Kushim.append Nothing event)
                -- Discord says of some that they are of another type
                ref <- append (blob "image/webp" goat)
                append (blob "image/webp" goat) >>= (@?= ref)
                notes <- append (blob "text/plain" "nine sacks")
                let bodies = "look: " <> showing "goat.png" ref <> " and " <> showing "notes.txt" notes
                    short (Ref hash) = "ref:" <> Text.take 8 hash
                files' <- filesIn ledger [bodies]
                case messages files' 0 [entry (told "enki" at bodies)] of
                    [User [Text before, File{content}, Text after]] -> do
                        content @?= goat
                        assertBool (Text.unpack before) (("look: ![goat.png](" <> short ref <> ")") `Text.isSuffixOf` before)
                        assertBool (Text.unpack after) (("![notes.txt](" <> short notes <> ") [file text/plain, 1 kB]") `Text.isInfixOf` after)
                    other -> assertFailure (show other)
                naming ledger ("It was ![a goat](" <> short ref <> "), and ![another](ref:00000000).") >>= (@?= ("It was " <> showing "a goat" ref <> ", and ![another](ref:00000000)."))
                naming ledger ("`![a goat](" <> short ref <> ")`") >>= (@?= ("`![a goat](" <> short ref <> ")`"))
        ]
  where
    at' time event = Event{channel = event.channel, message = event.message, by = event.by, at = utcToZonedTime utc time, what = event.what, before = Nothing}
    entry event = Entry{ref = Ref (Text.replicate 64 "a"), parent = Nothing, event}
    isText = \case
        Text _ -> True
        _ -> False

withLedger :: (Ledger -> IO a) -> IO a
withLedger action = withSystemTempDirectory "discord" \directory -> Kushim.withLedger (directory </> "ledger.db") action

mirrored :: Ledger -> Event -> IO ()
mirrored ledger = void . Kushim.transact ledger . Kushim.extend "nammu/discord" . recorded

asked :: Ledger -> IO ()
asked ledger = now >>= \at -> void (Kushim.transact ledger (Kushim.extend "nammu" (request at "claude" Low [] 0 [])))

-- | Has the agent hear its mirror and wake on what is next, with a wait until its branch has so many events.
following :: Ledger -> ((Int -> IO [Entry]) -> IO a) -> IO a
following ledger action = withAsync (start ledger) \_ -> action \count ->
    timeout 20_000_000 (Kushim.transact ledger (Kushim.lookup "nammu" >>= maybe Kushim.retry Kushim.at >> Kushim.query mempty >>= \entries -> if length entries < count then Kushim.retry else pure entries)) >>= maybe (assertFailure "it isn't there") pure
  where
    Agent start = (Discord.passing (20 * 60) calls <> Discord.wakeOnNext) "nammu"

calls :: Event -> Bool
calls = Discord.names "Nammu"

-- | The messages of what the agent is given, one event after the other.
heard :: [Event] -> [Int]
heard happenings = [fromIntegral number | (index, event) <- zip [0 ..] happenings, passed <- Discord.passedOn (20 * 60) calls (filter ((== event.channel) . (.channel)) (take index happenings)) event, let MessageID number = passed.message]

-- | Which of the agents the last message wakes, each by its own mirror. What begins with an @\@@ is to somebody.
wokenAfter :: [Text] -> [(Text, NominalDiffTime, Text)] -> [Text]
wokenAfter agents talk = [agent | agent <- agents, this : past <- [reverse (zipWith (seenBy agent) [1 ..] talk)], not (isBy agent this), Discord.isNext past this]
  where
    isBy agent event = fmap (.name) event.by == Just agent
    seenBy agent number (name, minutes, text) =
        let event = saidIn general (person name (if name == agent then You else if name `elem` agents then App else Human)) number minutes text
         in event{what = Said{text, answers = Nothing, forwarded = False, pings = False, addressed = "@" `Text.isPrefixOf` text, attachments = []}}

-- | A message by its number, sent so many minutes after noon.
said :: Int -> NominalDiffTime -> Text -> Event
said = saidIn general (person "alice" Human)

saidIn :: Channel -> Person -> Int -> NominalDiffTime -> Text -> Event
saidIn channel by number minutes text = Event{channel, message = MessageID (fromIntegral number), by = Just by, at = minutesIn minutes, what = Said{text, answers = Nothing, forwarded = False, pings = False, addressed = False, attachments = []}, before = Nothing}

own :: Int -> NominalDiffTime -> Event
own number minutes = saidIn general (person "nammu" You) number minutes "mine"

edited :: Int -> NominalDiffTime -> Event
edited number minutes = (said number minutes ""){what = Edited{text = "mended"}}

reacted :: Int -> NominalDiffTime -> Who -> Event
reacted number minutes whose = (said number minutes ""){what = Reacted{emoji = "👍", to = Just (person "somebody" whose)}}

minutesIn :: NominalDiffTime -> ZonedTime
minutesIn minutes = utcToZonedTime utc (addUTCTime (60 * minutes) (UTCTime (fromGregorian 2026 12 25) (12 * 3600)))

person :: Text -> Who -> Person
person name who = Person{id = UserID 1, name, who}

general, random :: Channel
general = Channel{id = ChannelID 1, name = "#general", server = Just (GuildID 1), within = Nothing}
random = Channel{id = ChannelID 2, name = "#random", server = Just (GuildID 1), within = Nothing}
