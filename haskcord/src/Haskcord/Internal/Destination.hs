-- | Finds the destination that is written as @#channel@, @Server#channel@ or @\@username@ among known channels and users, with suggestions when it names none or several.
module Haskcord.Internal.Destination (
    ChannelKind (..),
    ChannelEntry (..),
    UserEntry (..),
    sameName,
    WrittenDestination (..),
    writtenDestination,
    Unresolved (..),
    explained,
    findChannel,
    resolveUser,
    usersByName,
    channelDestination,
    closeMatches,
) where

import Control.Applicative ((<|>))
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import Data.Text.Normalize qualified as Text.Normalize
import Haskcord.Internal.Object

data ChannelKind = TextChannel | VoiceChannel | ForumChannel | Thread
    deriving (Eq, Show)

-- | A channel that the bot can send to, in one of its servers.
data ChannelEntry = ChannelEntry
    { id :: ChannelID
    , name :: Text.Text
    , guild :: GuildID
    , guildName :: Text.Text
    , kind :: ChannelKind
    , topic :: Maybe Text.Text
    }
    deriving (Eq, Show)

-- | A user that can be named: by username, unique on Discord, or by display names and nicknames, which needn't be.
data UserEntry = UserEntry {id :: UserID, username :: Text.Text, otherNames :: [Text.Text]}
    deriving (Eq, Show)

nameKey :: Text.Text -> Text.Text
nameKey = Text.toLower . Text.Normalize.normalize Text.Normalize.NFKC

-- | True if the names match.
sameName :: Text.Text -> Text.Text -> Bool
sameName a b = nameKey a == nameKey b

-- | A destination as written, its guild and channel by name or id.
data WrittenDestination = WrittenChannel {guild :: Maybe Text.Text, channel :: Text.Text} | WrittenUser Text.Text
    deriving (Eq, Show)

-- | @#channel@, @Server#channel@ or @\@username@.
writtenDestination :: Text.Text -> Maybe WrittenDestination
writtenDestination written = case Text.uncons (Text.strip written) of
    Just ('@', user) | not (Text.null (Text.strip user)) -> Just (WrittenUser (Text.strip user))
    Just ('@', _) -> Nothing
    _ -> case Text.breakOn "#" (Text.strip written) of
        (_, "") -> Nothing
        (guild, hashed) -> case Text.strip (Text.drop 1 hashed) of
            "" -> Nothing
            channel -> Just WrittenChannel{guild = if Text.null (Text.strip guild) then Nothing else Just (Text.strip guild), channel}

-- | Carries the destinations that may have been meant.
data Unresolved
    = -- | It's none of @#channel@, @Server#channel@ and @\@username@.
      NotADestination
    | -- | It names several, each of which these name alone.
      Ambiguous [Text.Text]
    | NoSuchGuild Text.Text [Text.Text]
    | NoSuchChannel [Text.Text]
    | NoSuchUser [Text.Text]
    deriving (Eq, Show)

-- | What is wrong with the destination, to be read after it.
explained :: Unresolved -> Text.Text
explained = \case
    NotADestination -> "is no destination, which is #channel, Server#channel or @username"
    Ambiguous several -> "names several: " <> Text.intercalate ", " several
    NoSuchGuild guild close -> "names no channel: there is no server " <> guild <> suggesting close
    NoSuchChannel close -> "names no channel that the bot can send to" <> suggesting close
    NoSuchUser close -> "names no user" <> suggesting close
  where
    suggesting close = if null close then "" else ". Is it " <> Text.intercalate " or " close <> "?"

-- | The channel among those given that the destination names. A thread may be written as messages say where they are, @#thread in #channel@.
findChannel :: [ChannelEntry] -> Maybe Text.Text -> Text.Text -> Either Unresolved ChannelEntry
findChannel channels guild channel = case matchChannels channels guild channel of
    [one] -> Right one
    matches@(_ : _ : _) -> Left (Ambiguous (channelDestination channels <$> matches))
    []
        | not (null (matchChannels channels guild thread)) -> findChannel channels guild thread
        | Just named <- guild
        , not (any (inGuild named) channels) ->
            Left (NoSuchGuild named [entry.guildName <> "#" <> channel | entry <- closeMatches 3 (\entry -> [entry.guildName]) named (List.nubBy (\a b -> a.guild == b.guild) channels)])
        | otherwise ->
            let named = maybe channels (\guildName -> filter (inGuild guildName) channels) guild
                close = case (closeMatches 3 channelNames channel named, guild) of
                    ([], Just _) -> closeMatches 3 channelNames channel channels
                    (found, _) -> found
             in Left (NoSuchChannel (channelDestination channels <$> close))
  where
    thread = Maybe.fromMaybe "" (Text.stripSuffix " in #" (fst (Text.breakOnEnd " in #" channel)))
    channelNames entry = [entry.name]

matchChannels :: [ChannelEntry] -> Maybe Text.Text -> Text.Text -> [ChannelEntry]
matchChannels channels guild channel =
    filter (\entry -> maybe True (`inGuild` entry) guild && (snowflakeText entry.id == channel || sameName entry.name channel)) channels

inGuild :: Text.Text -> ChannelEntry -> Bool
inGuild guild entry = snowflakeText entry.guild == guild || sameName entry.guildName guild

-- | The user among those given that the name names.
resolveUser :: [UserEntry] -> Text.Text -> Either Unresolved UserEntry
resolveUser users name = case usersByName users name of
    [one] -> Right one
    [] -> Left (NoSuchUser (("@" <>) . (.username) <$> closeMatches 3 (\user -> user.username : user.otherNames) name users))
    matches -> Left (Ambiguous (("@" <>) . (.username) <$> matches))

-- | The users a name could mean: by id or username, failing that by display name or nickname. Applied to the users alone, it indexes them once, for every name it's then applied to.
usersByName :: [UserEntry] -> Text.Text -> [UserEntry]
usersByName users = \name -> Maybe.fromMaybe [] (Map.lookup (nameKey name) exact <|> Map.lookup (nameKey name) other)
  where
    exact = index [key | user <- users, key <- [(snowflakeText user.id, user), (nameKey user.username, user)]]
    other = index [(nameKey otherName, user) | user <- users, otherName <- user.otherNames]
    index = List.foldl' (\built (key, user) -> Map.insertWith (\_ known -> if user `elem` known then known else known <> [user]) key [user] built) Map.empty

-- | The shortest way to write a destination that names the channel alone, among those given.
channelDestination :: [ChannelEntry] -> ChannelEntry -> Text.Text
channelDestination channels entry = Maybe.fromMaybe (last forms) (List.find namesItAlone forms)
  where
    forms =
        [ "#" <> entry.name
        , entry.guildName <> "#" <> entry.name
        , snowflakeText entry.guild <> "#" <> entry.name
        , snowflakeText entry.guild <> "#" <> snowflakeText entry.id
        ]
    namesItAlone form = case writtenDestination form of
        Just WrittenChannel{guild, channel} -> fmap (.id) (matchChannels channels guild channel) == [entry.id]
        _ -> False

-- | Up to the limit of the candidates whose names look like a misspelling of the query, closest first: a name that holds the query or that it holds is closest, then by edit distance, up to a third of the name's length but at least 2.
closeMatches :: Int -> (candidate -> [Text.Text]) -> Text.Text -> [candidate] -> [candidate]
closeMatches limit names query candidates =
    take limit (fst <$> List.sortOn snd [(candidate, best) | candidate <- candidates, Just best <- [closest candidate]])
  where
    queryKey = nameKey query
    closest candidate = case Maybe.mapMaybe score (names candidate) of
        [] -> Nothing
        scores -> Just (minimum scores)
    score name
        | key `Text.isInfixOf` queryKey || queryKey `Text.isInfixOf` key = Just 0
        | distance <= max 2 (Text.length key `div` 3) = Just distance
        | otherwise = Nothing
      where
        key = nameKey name
        distance = editDistance queryKey key

editDistance :: Text.Text -> Text.Text -> Int
editDistance a b = last (Text.foldl' nextRow [0 .. Text.length b] a)
  where
    nextRow previous character = case previous of
        [] -> []
        first : _ -> row (first + 1) previous (Text.unpack b)
      where
        row left (diagonal : above : rest) (other : others) =
            left : row (minimum [above + 1, left + 1, diagonal + if character == other then 0 else 1]) (above : rest) others
        row left _ _ = [left]
