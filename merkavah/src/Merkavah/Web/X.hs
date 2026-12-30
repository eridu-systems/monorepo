-- | Posts of X, from FxTwitter's public API: X itself shows a stranger few replies, and only by scripts.
module Merkavah.Web.X (
    Source (..),
    isAddress,
    sourceOf,
    read,
    pageIn,
) where

import Control.Applicative ((<|>))
import Control.Concurrent qualified as Concurrent
import Data.Aeson ((.!=), (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.Char qualified as Char
import Data.Foldable (toList)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Time.Clock.POSIX (POSIXTime, posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Merkavah.Web.HTTP (Answer (..), send)
import Merkavah.Web.Markdown (embed, link, quoted)
import Merkavah.Web.Response (Page (..))
import Merkavah.Web.URL (URL, hostOf, segmentsOf)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types qualified as HTTP.Types
import System.Timeout qualified as Timeout
import Prelude hiding (read)

-- | What an address on X shows.
data Source
    = -- | The post of the id, with what it answers, the rest of its thread and the replies.
      Conversation Text
    | -- | The newest posts of the account.
      Timeline Text
    deriving (Eq, Show)

isAddress :: URL -> Bool
isAddress url = hostOf url `elem` [prefix <> host | prefix <- ["", "www.", "mobile."], host <- ["x.com", "twitter.com"]]

-- | What the URL shows, if it may be a post or an account. X's own pages, like @/home@, look like accounts, and FxTwitter knows none of those names.
sourceOf :: URL -> Maybe Source
sourceOf url
    | not (isAddress url) = Nothing
    | otherwise = case segmentsOf url of
        [account] | isName account -> Just (Timeline account)
        "i" : "web" : "status" : number : _ | isNumber number -> Just (Conversation number)
        _ : kind : number : _ | kind `elem` ["status", "statuses", "article"], isNumber number -> Just (Conversation number)
        _ -> Nothing
  where
    isNumber text = not (Text.null text) && Text.all Char.isDigit text
    isName text = not (Text.null text) && Text.all (\character -> Char.isAscii character && Char.isAlphaNum character || character == '_') text

-- | The page of the source at the URL, or why FxTwitter gives none within so many seconds. Of a post's replies, some thirty in an answer, it takes the first five answers.
read :: Int -> HTTP.Manager -> URL -> Source -> IO (Either Text Page)
read seconds manager url source =
    asked "" >>= \case
        Left reason -> pure (Left reason)
        Right first -> pageIn url source first <$> fmap concat (Timeout.timeout (seconds * 1_000_000) (following (4 :: Int) first))
  where
    asked parameters = fmap (.body) <$> send seconds manager (address <> parameters) \request -> request{HTTP.requestHeaders = [("User-Agent", "merkavah")]}
    following left answer = case source of
        Conversation _
            | left > 0
            , Right Answered{replies = _ : _, next = Just cursor} <- Aeson.eitherDecodeStrict answer -> do
                Concurrent.threadDelay 500_000
                asked ("?cursor=" <> Text.Encoding.decodeUtf8Lenient (HTTP.Types.urlEncode True (Text.Encoding.encodeUtf8 cursor))) >>= either (const (pure [])) (\more -> (more :) <$> following (left - 1) more)
        _ -> pure []
    address =
        "https://api.fxtwitter.com/2/" <> case source of
            Conversation number -> "conversation/" <> number
            Timeline account -> "profile/" <> account <> "/statuses"

-- | The page in FxTwitter's answer about the source at the URL, and in those with more of a post's replies.
pageIn :: URL -> Source -> ByteString -> [ByteString] -> Either Text Page
pageIn url source body others = case source of
    Conversation number -> do
        Answered{thread = unordered, replies} <- decoded body
        more <- traverse decoded others :: Either Text [Answered]
        let thread = List.sortOn since unordered
            posts = [post | Post post <- thread]
            shown = zipWith item (Nothing : map identifier thread) thread
            answers = map (item (Just number)) (replies <> concatMap (.replies) more)
            count = Text.pack (show (length answers))
        case filter ((== number) . (.number)) posts of
            [] -> Left "no such post"
            post : _ -> Right (page (nameOf post.author <> " on X") (Text.intercalate rule shown <> if null answers then "" else "\n\n## Replies, " <> count <> " of " <> Text.pack (show post.replies) <> "\n\nThe replies to a reply are at its own address.\n\n" <> Text.intercalate rule answers))
    Timeline account ->
        decoded body >>= \case
            Results [] -> Left "no posts"
            Results posts -> Right (page ("@" <> account <> " on X") (Text.intercalate rule (map (item Nothing) posts)))
  where
    decoded :: (Aeson.FromJSON answer) => ByteString -> Either Text answer
    decoded = either (Left . Text.pack) Right . Aeson.eitherDecodeStrict
    page title text = Page{title = Just title, url, status = 200, text}
    rule = "\n\n---\n\n"
    since = \case
        Post post -> Just post.created
        Missing _ -> Nothing
    identifier = \case
        Post post -> Just post.number
        Missing _ -> Nothing

-- | The post as Markdown. It names the post it answers, unless that is the one given, which the reader has just seen.
item :: Maybe Text -> Item -> Text
item _ (Missing message) = message
item above (Post post) = Text.intercalate "\n\n" (filter (not . Text.null) (heading : post.text : concat [foldMap (pure . articleText) post.article, [embed (foldMap id medium.description) medium.url | medium <- post.media], toList (choices <$> post.poll), [link title url | Link{title, url} <- toList post.card <> toList post.broadcast], toList (("Community note: " <>) <$> post.note), toList (quoted . item Nothing <$> post.quote)]))
  where
    heading = Text.intercalate " · " (catMaybes [Just ("**" <> nameOf post.author <> "**"), ("reposted by @" <>) <$> post.repostedBy, answering =<< post.answers, Just (link date post.url), Just counts])
    date = Text.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M UTC" (posixSecondsToUTCTime post.created))
    answering Answers{account, number}
        | Just number == above = Nothing
        | otherwise = Just ("answers [@" <> account <> "](https://x.com/" <> account <> "/status/" <> number <> ")")
    counts = Text.intercalate ", " [Text.pack (show count) <> " " <> what | (count, what) <- [(post.replies, "replies"), (post.reposts, "reposts"), (post.likes, "likes")]]
    choices poll = Text.intercalate "\n" ["- " <> choice.label <> ": " <> Text.pack (show choice.count) <> " votes" | choice <- poll]

nameOf :: Author -> Text
nameOf author = author.name <> " (@" <> author.account <> ")"

-- | The article as Markdown. What is bold or italic in it isn't marked.
articleText :: Article -> Text
articleText article = Text.intercalate "\n\n" (("# " <> article.title) : filter (not . Text.null) (map block article.blocks))
  where
    block Block{kind, text, entities} =
        let inside = Text.unwords (filter (not . Text.null) (Text.strip text : mapMaybe (\key -> Map.lookup key article.entities >>= entity) entities))
         in if Text.null inside then "" else prefix kind <> inside
    prefix = \case
        "header-one" -> "# "
        "header-two" -> "## "
        "header-three" -> "### "
        "unordered-list-item" -> "- "
        "ordered-list-item" -> "1. "
        "blockquote" -> "> "
        _ -> ""
    entity = \case
        Images numbers -> Just (Text.unwords ["![](" <> image <> ")" | Just image <- map (`Map.lookup` article.images) numbers])
        Markdown markdown -> Just markdown
        Address address -> Just ("<" <> address <> ">")
        Unknown -> Nothing

data Answered = Answered {thread :: [Item], replies :: [Item], next :: Maybe Text}

newtype Results = Results [Item]

data Item
    = Post Post
    | -- | What X says in place of a post that it doesn't show.
      Missing Text

data Post = PostOf
    { number :: Text
    , url :: Text
    , text :: Text
    , created :: POSIXTime
    , author :: Author
    , replies, reposts, likes :: Int
    , answers :: Maybe Answers
    , repostedBy :: Maybe Text
    , quote :: Maybe Item
    , media :: [Media]
    , poll :: Maybe [Choice]
    , card :: Maybe Link
    , broadcast :: Maybe Link
    , note :: Maybe Text
    , article :: Maybe Article
    }

data Author = Author {name :: Text, account :: Text}

data Answers = Answers {account :: Text, number :: Text}

data Media = Media {url :: Text, description :: Maybe Text}

data Choice = Choice {label :: Text, count :: Int}

data Link = Link {title :: Text, url :: Text}

data Article = Article {title :: Text, blocks :: [Block], entities :: Map Text Entity, images :: Map Text Text}

data Block = Block {kind :: Text, text :: Text, entities :: [Text]}

data Entity = Images [Text] | Markdown Text | Address Text | Unknown

instance Aeson.FromJSON Answered where
    parseJSON = Aeson.withObject "conversation" \object -> do
        cursor <- object .:? "cursor"
        Answered <$> object .:? "thread" .!= [] <*> object .:? "replies" .!= [] <*> maybe (pure Nothing) (.:? "bottom") cursor

instance Aeson.FromJSON Results where
    parseJSON = Aeson.withObject "posts" \object -> Results <$> object .: "results"

instance Aeson.FromJSON Item where
    parseJSON value =
        flip (Aeson.withObject "post") value \object ->
            object .: "type" >>= \case
                "tombstone" -> Missing <$> object .: "message"
                (_ :: Text) -> Post <$> Aeson.parseJSON value

instance Aeson.FromJSON Post where
    parseJSON = Aeson.withObject "post" \object -> do
        media <- object .:? "media" .!= mempty
        poll <- object .:? "poll"
        note <- object .:? "community_note"
        reposter <- object .:? "reposted_by"
        PostOf
            <$> object .: "id"
            <*> object .: "url"
            <*> object .: "text"
            <*> (fromInteger <$> object .: "created_timestamp")
            <*> object .: "author"
            <*> object .: "replies"
            <*> object .: "reposts"
            <*> object .: "likes"
            <*> object .:? "replying_to"
            <*> traverse (.: "screen_name") reposter
            <*> object .:? "quote"
            <*> media .:? "all" .!= []
            <*> traverse (.: "choices") poll
            <*> object .:? "card"
            <*> media .:? "broadcast"
            <*> traverse (.: "text") note
            <*> object .:? "article"

instance Aeson.FromJSON Author where
    parseJSON = Aeson.withObject "author" \object -> Author <$> object .: "name" <*> object .: "screen_name"

instance Aeson.FromJSON Answers where
    parseJSON = Aeson.withObject "answered post" \object -> Answers <$> object .: "screen_name" <*> object .: "status"

instance Aeson.FromJSON Media where
    parseJSON = Aeson.withObject "media" \object -> Media <$> object .: "url" <*> object .:? "altText"

instance Aeson.FromJSON Choice where
    parseJSON = Aeson.withObject "choice" \object -> Choice <$> object .: "label" <*> object .: "count"

instance Aeson.FromJSON Link where
    parseJSON = Aeson.withObject "link" \object -> do
        url <- object .: "url"
        title <- object .:? "title" .!= url
        pure Link{title, url}

instance Aeson.FromJSON Article where
    parseJSON = Aeson.withObject "article" \object -> do
        content <- object .: "content"
        entities <- content .:? "entityMap" .!= []
        images <- object .:? "media_entities" .!= []
        Article <$> object .: "title" <*> content .:? "blocks" .!= [] <*> (Map.fromList <$> traverse keyed entities) <*> (Map.fromList . catMaybes <$> traverse image images)
      where
        keyed entry = (,) <$> entry .: "key" <*> entry .: "value"
        image entry = do
            number <- entry .: "media_id"
            info <- entry .: "media_info"
            picture <- info .:? "original_img_url"
            still <- info .:? "media_url_https"
            pure ((number,) <$> (picture <|> still))

instance Aeson.FromJSON Block where
    parseJSON = Aeson.withObject "block" \object -> do
        ranges <- object .:? "entityRanges" .!= []
        Block <$> object .: "type" <*> object .: "text" <*> traverse (fmap (Text.pack . show @Int) . (.: "key")) ranges

instance Aeson.FromJSON Entity where
    parseJSON = Aeson.withObject "entity" \object -> do
        about <- object .: "data"
        object .: "type" >>= \case
            "MEDIA" -> Images <$> (about .: "mediaItems" >>= traverse (.: "mediaId"))
            "MARKDOWN" -> Markdown <$> about .: "markdown"
            "LINK" -> Address <$> about .: "url"
            "TWEET" -> Address . ("https://x.com/i/status/" <>) <$> about .: "tweetId"
            (_ :: Text) -> pure Unknown
