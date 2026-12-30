-- | Tests of destinations as they are written.
module DestinationSpec (tests) where

import Data.Text qualified as Text
import Haskcord.Internal.Destination
import Haskcord.Internal.Object
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

channel :: Word -> Text.Text -> Word -> Text.Text -> ChannelEntry
channel number name guild guildName = ChannelEntry{id = ChannelID (fromIntegral number), name, guild = GuildID (fromIntegral guild), guildName, kind = TextChannel, topic = Nothing}

channels :: [ChannelEntry]
channels =
    [ channel 11 "general" 1 "Home"
    , channel 12 "random" 1 "Home"
    , channel 21 "general" 2 "Work"
    , channel 22 "standup" 2 "Work"
    , channel 31 "general" 3 "Work"
    ]

users :: [UserEntry]
users =
    [ UserEntry{id = UserID 100, username = "alice", otherNames = ["Alice A."]}
    , UserEntry{id = UserID 101, username = "bob", otherNames = ["Bobby", "alice"]}
    , UserEntry{id = UserID 102, username = "carol", otherNames = ["CJ"]}
    , UserEntry{id = UserID 103, username = "dave", otherNames = ["CJ"]}
    ]

resolve :: Text.Text -> Either Unresolved Text.Text
resolve written = case writtenDestination written of
    Nothing -> Left NotADestination
    Just WrittenChannel{guild, channel = name} -> snowflakeText . (.id) <$> findChannel channels guild name
    Just (WrittenUser name) -> snowflakeText . (.id) <$> resolveUser users name

-- | The tests of the discord destination.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Discord's destinations"
        [ HUnit.testCase "channels, guild channels and users are destinations" do
            writtenDestination "#general" @?= Just WrittenChannel{guild = Nothing, channel = "general"}
            writtenDestination "My Server#general" @?= Just WrittenChannel{guild = Just "My Server", channel = "general"}
            writtenDestination "123#456" @?= Just WrittenChannel{guild = Just "123", channel = "456"}
            writtenDestination "#a thread name" @?= Just WrittenChannel{guild = Nothing, channel = "a thread name"}
            writtenDestination "@alice" @?= Just (WrittenUser "alice")
        , HUnit.testCase "anything else is not a destination" do
            writtenDestination "general" @?= Nothing
            writtenDestination "@" @?= Nothing
            writtenDestination "Server#" @?= Nothing
        , HUnit.testCase "channels resolve by name, guild name or id" do
            resolve "#random" @?= Right "12"
            resolve "#RANDOM" @?= Right "12"
            resolve "Home#general" @?= Right "11"
            resolve "2#general" @?= Right "21"
            resolve "#31" @?= Right "31"
        , HUnit.testCase "a thread resolves as messages show it, with the channel that it is in" do
            resolve "#standup in #general" @?= Right "22"
            resolve "#standup in" @?= Left (NoSuchChannel ["#standup"])
        , HUnit.testCase "ambiguous channels suggest the shortest forms that are unique" do
            resolve "#general" @?= Left (Ambiguous ["Home#general", "2#general", "3#general"])
            resolve "Work#general" @?= Left (Ambiguous ["2#general", "3#general"])
        , HUnit.testCase "unknown channels and guilds suggest close matches" do
            resolve "#standpu" @?= Left (NoSuchChannel ["#standup"])
            resolve "Hoem#random" @?= Left (NoSuchGuild "Hoem" ["Home#random"])
            resolve "Home#standup" @?= Left (NoSuchChannel ["#standup"])
        , HUnit.testCase "users resolve by id, then username, then other names" do
            resolve "@101" @?= Right "101"
            resolve "@alice" @?= Right "100"
            resolve "@Bobby" @?= Right "101"
            resolve "@CJ" @?= Left (Ambiguous ["@carol", "@dave"])
            resolve "@alcie" @?= Left (NoSuchUser ["@alice", "@bob"])
        , HUnit.testCase "names match whatever their case or letterforms" do
            resolve "@ＡＬＩＣＥ" @?= Right "100"
            resolve "@𝓑𝓸𝓫𝓫𝔂" @?= Right "101"
            resolve "#Ｒａｎｄｏｍ" @?= Right "12"
        , HUnit.testCase "a malformed destination is none" do
            resolve "general" @?= Left NotADestination
        , HUnit.testCase "channel destinations are the shortest forms that resolve to them" do
            let every = [channel 41 "general" 4 "C# Devs", channel 51 "general" 5 "@team", channel 61 "general" 6 "Six"]
            channelDestination every <$> every @?= ["4#general", "5#general", "Six#general"]
        , HUnit.testCase "close matches rank by distance and cap the count" do
            closeMatches 2 pure "genral" ["general", "generic", "genera", "gentle", "zebra"] @?= ["general", "genera"]
        , HUnit.testCase "a close match is within a third of the name's length in edits, but at least 2" do
            closeMatches 3 pure "abXdeXghXjkX" ["abcdefghijkl"] @?= ["abcdefghijkl"]
            closeMatches 3 pure "XbXdeXghXjkX" ["abcdefghijkl"] @?= []
            closeMatches 3 pure "ax" ["by"] @?= ["by"]
        , HUnit.testCase "close matches compare names as they match, ignoring compatibility forms" do
            closeMatches 3 pure "ｇｅｎｒａｌ" ["general"] @?= ["general"]
            closeMatches 3 pure "ｇｅｎ" ["general"] @?= ["general"]
        ]
