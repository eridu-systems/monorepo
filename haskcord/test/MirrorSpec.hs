-- | Mirrors of a fake Discord.
module MirrorSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (wait, withAsync)
import Control.Monad (forM_, forever, void)
import Data.Aeson (object, toJSON)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import FakeDiscord
import Haskcord hiding (account)
import Haskcord.Internal.Object (Emoji (..), Member (..), MessageObject, Reaction (..), RoleID (..), TypingStart (..), User (..))
import Haskcord.Internal.Object qualified as Object
import Haskcord.Mirror (mirrorPaced)
import Kushim (Body (..), Ledger, Ref (..))
import Kushim qualified
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "mirror"
        [ testCase "a message is there with the names of what it has, and says whether it pings" $
            withMirror \fake ledger _ -> do
                void (sendAs fake alice general "hello <@202>, see <#311> and <@&321>")
                void (sendAs fake alice general "<@100> hi")
                void (sendAs fake bob plans "<@&320> hi")
                dm <- dmChannelOf fake alice.id
                void (sendAs fake alice dm "psst")
                void (sendAs fake alice general "<@202> go, .<@100> knows")
                void (sendAs fake alice general "wait...<@100>")
                events <- heard ledger 6
                map line events
                    @?= [ "#general Ali: hello @Robert, see #random and @others"
                        , "#general Ali! @agent hi"
                        , "#plans in #general Robert! @helpers hi"
                        , "@alice alice! psst"
                        , "#general Ali. @Robert go, .@agent knows"
                        , "#general Ali! wait...@agent"
                        ]
                [addressed | Event{what = Said{addressed}} <- events] @?= [True, True, True, False, True, True]
        , testCase "a reply says whose message it answers, and pings unless a person turned that off" $
            withMirror \fake ledger account -> do
                void (say account "#general" "mine" [])
                [mine] <- messagesIn fake general
                void (replyAs fake alice mine True "one")
                void (replyAs fake alice mine False "two")
                void (replyAs fake bob{bot = Just True} mine False "three")
                events <- heard ledger 4
                map line events @?= ["#general agent (You): mine", "#general Ali! one", "#general Ali: two", "#general Robert (App)! three"]
                [(answered.message, (.name) <$> answered.by) | Event{what = Said{answers = Just answered}} <- events] @?= replicate 3 (mine.id, Just "agent")
        , testCase "a forward says what the other did, and a pin and what Discord writes itself say what was done" $
            withMirror \fake ledger _ -> do
                original <- sendAs fake alice general "the plan"
                void (forwardAs fake bob original random)
                void (pinAs fake bob original)
                noticeAs fake alice general 7 ""
                events <- heard ledger 4
                map line events @?= ["#general Ali: the plan", "#random Robert: the plan", "#general Robert: [pinned a message]", "#general Ali: [joined the server]"]
                [forwarded | Event{what = Said{forwarded}} <- events] @?= [False, True, False, False]
        , testCase "edits, deletions and reactions are there, and an update that shows a link isn't an edit" $
            withMirror \fake ledger account -> do
                sent <- say account "#general" "mine" []
                [mine] <- messagesIn fake general
                [event] <- heard ledger 1
                sent @?= Right [mine.id]
                void (edit account event "mine, mended")
                void (heard ledger 2)
                [mended] <- messagesIn fake general
                dispatch fake "MESSAGE_UPDATE" (toJSON mended)
                dispatch fake "MESSAGE_REACTION_ADD" (toJSON (reaction mended))
                void (delete account event)
                events <- heard ledger 4
                map line events @?= ["#general agent (You): mine", "#general agent (You) edited: mine, mended", "#general Robert reacted 👍 to agent", "#general deleted"]
        , testCase "who types is there, but for the bot" $
            withMirror \fake ledger _ -> do
                dispatch fake "TYPING_START" (toJSON TypingStart{channelID = general, userID = UserID 100, guildID = Just guild})
                dispatch fake "TYPING_START" (toJSON TypingStart{channelID = general, userID = alice.id, guildID = Just guild})
                let typings = (\entries -> mapMaybe (typing . (.event)) entries) <$> Kushim.transact ledger (Kushim.query mempty)
                waitUntil "the typing" (not . null <$> typings)
                map (\Typing{channel, by} -> (channel, by)) <$> typings >>= (@?= [(general, alice.id)])
        , testCase "nothing from before the first start is there" $
            withFakeDiscord 45000 \fake -> withPlace fake \ledger account -> do
                void (sendAs fake alice general "before")
                mirroring fake ledger account do
                    void (sendAs fake alice general "after")
                    events <- heard ledger 1
                    map line events @?= ["#general Ali: after"]
        , testCase "a mirror that was stopped fetches all that was sent meanwhile, once each, over several pages, direct messages and threads too" $
            withFakeDiscord 45000 \fake -> withPlace fake \ledger account -> do
                dm <- dmChannelOf fake alice.id
                mirroring fake ledger account do
                    void (sendAs fake alice general "before")
                    void (sendAs fake alice dm "before")
                    void (heard ledger 2)
                waitForDisconnection fake
                forM_ [1 .. 250 :: Int] \number -> sendAs fake alice general (Text.pack (show number))
                void (sendAs fake bob plans "in a thread")
                void (sendAs fake alice dm "psst")
                mirroring fake ledger account do
                    events <- drop 2 <$> heard ledger 254
                    filter (/= "@alice alice! psst") (filter (/= "#plans in #general Robert: in a thread") (map line events)) @?= ["#general Ali: " <> Text.pack (show number) | number <- [1 .. 250 :: Int]]
                waitForDisconnection fake
                mirroring fake ledger account do
                    void (sendAs fake alice general "after")
                    events <- heard ledger 255
                    threadDelay 300_000
                    again <- happeningsOn ledger
                    (length again, line (last events)) @?= (255, "#general Ali: after")
        , testCase "a mirror that was stopped before it had fetched a server's messages still does, whatever came since" $
            withFakeDiscord 45000 \fake -> withPlace fake \ledger account -> do
                dm <- dmChannelOf fake alice.id
                mirroring fake ledger account (sendAs fake alice dm "before" >> void (heard ledger 1))
                waitForDisconnection fake
                missed <- sendAs fake alice general "missed"
                withholdGuild fake
                mirroring fake ledger account do
                    void (sendAs fake alice dm "since")
                    void (heard ledger 2)
                waitForDisconnection fake
                mirroring fake ledger account do
                    announceGuild fake
                    events <- heard ledger 3
                    [event.message | event <- drop 2 events] @?= [missed.id]
        , testCase "what Discord can't answer just now is asked again" $
            withFakeDiscord 45000 \fake -> withPlace fake \ledger account -> do
                mirroring fake ledger account (sendAs fake alice general "before" >> void (heard ledger 1))
                waitForDisconnection fake
                void (sendAs fake alice general "missed")
                scriptResponses fake "GET" ["channels", "310", "messages"] [Just (500, object [])]
                mirroring fake ledger account do
                    events <- heard ledger 2
                    map line events @?= ["#general Ali: before", "#general Ali: missed"]
        , testCase "a dropped connection is resumed, one whose session is over identifies anew, and nothing is lost or there twice" $
            withMirror \fake ledger _ -> do
                void (sendAs fake alice general "0")
                void (heard ledger 1)
                forM_ [closeGateway fake 4000 "", askToReconnect fake, closeGateway fake 1001 ""] \dropping -> do
                    dropping
                    waitForDisconnection fake
                    void (sendAs fake alice general "meanwhile")
                    waitForGateway fake
                length <$> resumes fake >>= (@?= 3)
                refuseConnections fake True
                invalidateSession fake
                waitForDisconnection fake
                void (sendAs fake alice random "refused")
                refuseConnections fake False
                events <- heard ledger 5
                map line events @?= ["#general Ali: 0", "#general Ali: meanwhile", "#general Ali: meanwhile", "#general Ali: meanwhile", "#random Ali: refused"]
                length <$> identifies fake >>= (@?= 2)
        , testCase "a mirror waits before it identifies when few of the day's identifies are left" $
            withFakeDiscord 45000 \fake -> withPlace fake \ledger account -> do
                leaveStarts fake 100
                withAsync (mirror account ledger "discord") \_ -> do
                    waitUntil "the question" (any ((== ["gateway", "bot"]) . (.path)) <$> requests fake)
                    threadDelay 1_000_000
                    identifies fake >>= (@?= []) . map (const ())
        , testCase "a connection that is dropped each time is made again ever later" $
            withMirror \fake _ _ -> do
                let connections = (\resumed identified -> length resumed + length identified) <$> resumes fake <*> identifies fake
                    dropEach = forever do
                        waitForGateway fake
                        before <- connections
                        closeGateway fake 4000 "dropped"
                        waitUntil "the next connection" ((> before) <$> connections)
                void (timeout 350_000 dropEach)
                resumed <- length <$> resumes fake
                assertBool ("resumed " <> show resumed <> " times in 0.35 s") (resumed <= 3)
        , testCase "a connection on which the gateway says nothing, or acknowledges no heartbeat, is made again" $
            withFakeDiscord 100 \fake -> withPlace fake \ledger account -> mirroring fake ledger account do
                withholdHello fake
                stopAcknowledging fake
                waitForDisconnection fake
                waitUntil "the resume" (not . null <$> resumes fake)
        , testCase "a mirror ends when Discord won't have the bot" $
            withFakeDiscord 45000 \fake -> withPlace fake \ledger account ->
                withAsync (mirror account ledger "discord") \running -> do
                    waitForGateway fake
                    closeGateway fake 4014 "Disallowed intent(s)."
                    timeout 10_000_000 (wait running) >>= (@?= Just GatewayRejected{closeCode = 4014, reason = "Disallowed intent(s)."})
        , testCase "files are in the ledger, pictures that are too large as Discord makes them smaller, and the message shows them by their refs" $
            withMirror \fake ledger account -> do
                void . sendWithAttachments fake alice general "look" $
                    [ NewAttachment{filename = "cat.png", contentType = Just "image/png", bytes = Lazy.fromStrict cat, pixels = Just (20, 10), onCdn = True}
                    , NewAttachment{filename = "sky.jpg", contentType = Just "image/jpeg", bytes = "the sky", pixels = Just (3136, 1000), onCdn = True}
                    , NewAttachment{filename = "notes.txt", contentType = Just "text/plain", bytes = "notes", pixels = Nothing, onCdn = True}
                    ]
                [event] <- heard ledger 1
                case event.what of
                    Said{text, attachments} -> do
                        map (.name) attachments @?= ["cat.png", "sky.jpg", "notes.txt"]
                        blobs <- Kushim.transact ledger (Kushim.query (Kushim.ofKind ".blob"))
                        let shownAs (name, mediaType, bytes) = [showing name entry.ref | entry <- blobs, blobIn entry.event == Just (mediaType, bytes)]
                        Text.lines text @?= "look" : concatMap shownAs [("cat.png", "image/webp", "?ex=1&format=webp&quality=lossless " <> cat), ("sky.jpg", "image/webp", "?ex=1&format=webp&width=1568&height=500 the sky"), ("notes.txt", "text/plain", "notes")]
                        inWords text @?= "look\n![cat.png]\n![sky.jpg]\n![notes.txt]"
                    _ -> assertBool "it is said" False
                expireURLs fake
                files account event >>= (@?= Right [cat, "the sky", "notes"]) . fmap (map snd)
        , testCase "a file that is in Base64, as all were, keeps its ref and is read" $
            withMirror \_ ledger _ -> do
                let old = Kushim.Event{kind = ".blob", header = Map.singleton "type" "image/png", body = Text "iVBORw0KGgoAAAANSUhEUgAAAAQAAAAECAIAAAAmkwkpAAAAFUlEQVR42mM4MU0DiOSiFgARA3EcACvyFPHXUxmOAAAAAElFTkSuQmCC"}
                Kushim.transact ledger (Kushim.append Nothing old) >>= (@?= Ref "386703a86e389a0052f5f700eeb214f063b3562a398f9c5484f89cc9d8b6a71b")
                blobIn old @?= Just ("image/png", cat)
                (blob "image/png" cat).body @?= Bytes cat
        ]

-- | A PNG of 4 by 4 pixels.
cat :: ByteString
cat = "\x89PNG\r\n\x1a\n\0\0\0\rIHDR\0\0\0\x04\0\0\0\x04\x08\x02\0\0\0&\x93\t)\0\0\0\x15IDATx\xda\x63\&81M\x03\x88\xe4\xa2\x16\0\x11\x03q\x1c\0+\xf2\x14\xf1\xd7S\x19\x8e\0\0\0\0IEND\xae\x42`\x82"

reaction :: MessageObject -> Reaction
reaction message =
    Reaction
        { userID = bob.id
        , channelID = message.channelID
        , messageID = message.id
        , guildID = Just guild
        , member = Just Member{user = Just bob, nick = Nothing, roles = [] :: [RoleID]}
        , emoji = Emoji{id = Nothing, name = Just "👍", animated = Nothing}
        , messageAuthorID = Just message.author.id
        }

withPlace :: FakeDiscord -> (Ledger -> Account -> IO a) -> IO a
withPlace fake action = withSystemTempDirectory "haskcord" \directory -> do
    account <- accountOn fake directory
    Kushim.withLedger (directory </> "ledger.db") (`action` account)

mirroring :: FakeDiscord -> Ledger -> Account -> IO a -> IO a
mirroring fake ledger account action = withAsync (mirrorPaced 100_000 account ledger "discord") \_ -> waitForGateway fake >> action

withMirror :: (FakeDiscord -> Ledger -> Account -> IO a) -> IO a
withMirror action = withFakeDiscord 45000 \fake -> withPlace fake \ledger account -> mirroring fake ledger account (action fake ledger account)

happeningsOn :: Ledger -> IO [Event]
happeningsOn ledger = map snd . happened <$> Kushim.transact ledger (Kushim.query mempty)

-- | What the ledger has once it is so much.
heard :: Ledger -> Int -> IO [Event]
heard ledger count = do
    waitUntil (show count <> " events") ((>= count) . length <$> happeningsOn ledger)
    happeningsOn ledger

line :: Event -> Text
line event =
    Text.unwords ([event.channel.name] <> ["in " <> place | Just place <- [event.channel.within]] <> [person someone | Just someone <- [event.by]]) <> case event.what of
        Said{text, pings} -> maybe ": " (\ping -> if ping == Loud then "! " else ". ") pings <> text
        Edited{text} -> " edited: " <> text
        Deleted -> " deleted"
        Reacted{emoji, to} -> " reacted " <> emoji <> foldMap ((" to " <>) . (.name)) to
        Unreacted{emoji, to} -> " took back " <> emoji <> foldMap ((" from " <>) . (.name)) to
  where
    person someone = someone.name <> if someone.who == Human then "" else " (" <> Text.pack (show someone.who) <> ")"
