-- | What a bot says on a fake Discord.
module SendSpec (tests) where

import Control.Monad (void)
import Data.Aeson (object, (.=))
import Data.List (isInfixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (getZonedTime)
import FakeDiscord
import Haskcord hiding (account)
import Haskcord.Internal.Destination (Unresolved (..))
import Haskcord.Internal.Object (MessageObject)
import Haskcord.Internal.Object qualified as Object
import Haskcord.Webhook qualified as Webhook
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "send"
        [ testCase "names become Discord's markup, and pings are of people alone" $
            withAccount \fake account -> do
                void (say account "#general" "@bob see #random :blob: @others" [])
                contents fake general >>= (@?= ["<@202> see <#311> <:blob:330> <@&321>"])
                [Just body] <- map (.body) . filter ((== "POST") . (.method)) <$> requests fake
                assertBool (show body) ("\"parse\",Array [String \"users\"]" `isInfixOf` show body)
        , testCase "a direct message goes to a person by name" $
            withAccount \fake account -> do
                void (say account "@bob" "psst" [])
                dm <- dmChannelOf fake bob.id
                contents fake dm >>= (@?= ["psst"])
        , testCase "a long text takes several messages, and the files go with the first" $
            withAccount \fake account -> do
                Right sent <- say account "#general" (Text.replicate 600 "barley ") [Upload{filename = "a.txt", mimeType = "text/plain", bytes = "a"}]
                messages <- messagesIn fake general
                (map (.id) messages, map (length . (.attachments)) messages) @?= (sent, [1, 0, 0])
        , testCase "a destination that isn't there suggests others" $
            withAccount \_ account -> do
                say account "#genral" "hi" [] >>= (@?= Left UnresolvedDestination{written = "#genral", unresolved = NoSuchChannel ["#general"]})
        , testCase "a rate limit is waited out, and a refusal is given" $
            withAccount \fake account -> do
                scriptResponses fake "POST" ["channels", "310", "messages"] [Just (429, object ["retry_after" .= (0.1 :: Double)]), Nothing, Just (403, object ["code" .= (50013 :: Int), "message" .= ("Missing Permissions" :: Text)])]
                say account "#general" "one" [] >>= either (fail . show) (const (pure ()))
                say account "#general" "two" [] >>= (@?= Left DiscordRefused{status = 403, code = Just 50013, message = Just "Missing Permissions"})
        , testCase "a reply, a reaction with one's own emoji or another, and a thread are on the message" $
            withAccount \fake account -> do
                message <- sendAs fake alice general "hello"
                event <- eventIn general message.id
                void (reply account event "hi" [])
                react account event "👍" >>= (@?= Right ())
                react account event ":blob:" >>= (@?= Right ())
                paths <- map (.path) . filter ((== "PUT") . (.method)) <$> requests fake
                map (take 1 . drop 5) paths @?= [["👍"], ["blob:330"]]
                Right thread <- startThread account event "plans"
                archiveThread account thread >>= (@?= Right ())
                isArchived fake thread >>= (@?= True)
        , testCase "a webhook posts under a name, in a forum as a thread, whole" $
            withFakeDiscord 45000 \fake -> do
                Right (channel, sent) <- Webhook.post (Webhook.URL (forumWebhookURL fake)) "Kushim of Discord" (Webhook.NewThread "accounts") (Text.replicate 600 "barley ") []
                messages <- messagesIn fake channel
                (map (.id) messages, take 1 (map (.author.username) messages)) @?= (sent, ["Kushim of"])
        ]

withAccount :: (FakeDiscord -> Account -> IO a) -> IO a
withAccount action = withFakeDiscord 45000 \fake -> withSystemTempDirectory "haskcord" \directory -> accountOn fake directory >>= action fake

contents :: FakeDiscord -> ChannelID -> IO [Text]
contents fake channel = map (\message -> (message :: MessageObject).content) <$> messagesIn fake channel

eventIn :: ChannelID -> MessageID -> IO Event
eventIn channel message = do
    at <- getZonedTime
    pure Event{channel = Channel{id = channel, name = "", server = Nothing, within = Nothing}, message, by = Nothing, at, what = Deleted, before = Nothing}
