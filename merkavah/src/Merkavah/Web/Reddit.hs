{-# LANGUAGE MultilineStrings #-}

-- | Reddit's pages, as its site draws them for a visitor: it answers a program that asks for them otherwise with a refusal.
module Merkavah.Web.Reddit (
    addressOf,
    unfolding,
    isWhole,
    pageIn,
) where

import Data.List qualified as List
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Merkavah.Web.HTML (markdown)
import Merkavah.Web.Markdown (embed, link, quoted)
import Merkavah.Web.Response (Page (..), Response (..), pageOf)
import Merkavah.Web.URL (URL, hostOf, parseURL, segmentsOf, urlText)
import Nisaba.HTML qualified as HTML
import Nisaba.Node (Node (..), attribute, children, descendants, named, outermost, textOf)

-- | The address on www.reddit.com of a page of Reddit's: its other hosts need an account or lead there.
addressOf :: URL -> Maybe URL
addressOf url
    | hostOf url == "redd.it", [post] <- segmentsOf url = parseURL (site <> "/comments/" <> post <> "/")
    | hostOf url `elem` [prefix <> "reddit.com" | prefix <- ["", "www.", "old.", "new.", "np.", "m."]] = parseURL (site <> Text.concat (map ("/" <>) (segmentsOf url)) <> "/" <> queryOf url)
    | otherwise = Nothing

site :: Text
site = "https://www.reddit.com"

queryOf :: URL -> Text
queryOf = snd . Text.breakOn "?" . fst . Text.breakOn "#" . urlText

-- | JavaScript that does what a reader does next to see more of a page, and says whether there was anything to do: it opens the largest fold of a post's comments until some five hundred are there, or scrolls down a list until there are some twenty items. The comments may come only after the page.
unfolding :: Text
unfolding =
    """
    (() => {
      window.scrollTo(0, document.documentElement.scrollHeight);
      const looks = Number(document.body.dataset.looks || 0);
      document.body.dataset.looks = looks + 1;
      if (!document.querySelector('shreddit-comment-tree'))
        return looks < 4 && document.querySelectorAll('shreddit-post, shreddit-profile-comment').length < 20;
      if (document.querySelectorAll('shreddit-comment').length >= 500) return false;
      const size = fold => Number(fold.querySelector('faceplate-number')?.getAttribute('number') || 20);
      const folds = [...document.querySelectorAll('faceplate-partial[src*="/more-comments/"]:not([data-opened])')];
      const fold = folds.sort((a, b) => size(b) - size(a))[0];
      if (!fold)
        return looks < 15 && !document.querySelector('shreddit-comment') && document.querySelector('shreddit-post')?.getAttribute('comment-count') > 0;
      fold.dataset.opened = '';
      fold.scrollIntoView();
      fold.querySelector('button')?.click();
      return true;
    })()
    """

-- | Whether the drawn page has comments if it is a post's that says it has some. Now and then they don't come.
isWhole :: Text -> Bool
isWhole html = not ("<shreddit-comment-tree" `Text.isInfixOf` html) || any (`Text.isInfixOf` html) ["<shreddit-comment ", " comment-count=\"0\""]

-- | The page that Reddit's site drew for the address: a post with its comments, a list of posts and comments, or any other as it is.
pageIn :: URL -> Response -> Either Text Page
pageIn address response
    | response.status `elem` [403, 429] = Left ("Reddit refuses to show it (" <> Text.pack (show response.status) <> ")")
    | otherwise = case (named "shreddit-comment-tree" everything, named "shreddit-post" everything, outermost isItem nodes) of
        (tree : _, post : _, _) -> Right (page (Text.intercalate "\n\n" (["# " <> value "post-title" post, credits post] <> media post <> foldMap (pure . written) (bodyOf post) <> commentsText url post tree)))
        (_, _, items@(_ : _)) -> Right (page (Text.intercalate "\n\n---\n\n" ([Text.intercalate "\n" ("Highlights:" : highlights) | not (null highlights)] <> map itemText items <> ["More, if there are any: <" <> after (last items) <> ">"])))
        _ | block : _ <- filter (("-roadblock" `Text.isSuffixOf`) . value "id") everything -> Left ("Reddit says: " <> foldMap (Text.strip . textOf) (listToMaybe (outermost ((== "title") . value "slot") [block])))
        _ -> (\Page{title, status, text} -> Page{title, url, status, text}) <$> pageOf response
  where
    nodes = HTML.parse (Text.Encoding.decodeUtf8Lenient response.body)
    everything = descendants nodes
    url = fromMaybe address (parseURL (path <> queryOf address))
    highlights =
        [ "- " <> link (foldMap textOf (named "h2" (descendants [card]))) (site <> value "href" anchor)
        | anchor <- named "a" everything
        , card <- outermost (isNamed ["community-highlight-card"]) (children anchor)
        ]
    path = Text.takeWhile (/= '?') (urlText response.url)
    page text = Page{title = Text.strip . textOf <$> listToMaybe (named "title" everything), url, status = response.status, text}
    after item = path <> "?" <> Text.intercalate "&" (filter (\part -> not (Text.null part || "after=" `Text.isPrefixOf` part)) (Text.splitOn "&" (Text.drop 1 (queryOf address))) <> ["after=" <> value "id" item <> value "comment-id" item])

isItem :: Node -> Bool
isItem = isNamed ["shreddit-post", "shreddit-profile-comment"]

isNamed :: [Text] -> Node -> Bool
isNamed names = \case
    Element name _ _ -> name `elem` names
    Content _ -> False

value :: Text -> Node -> Text
value key = fromMaybe "" . attribute key

-- | A post in a list, with the start of its text, or a comment in the list of an account's.
itemText :: Node -> Text
itemText item
    | isNamed ["shreddit-post"] item = Text.intercalate "\n\n" (["**" <> link (value "post-title" item) (site <> value "permalink" item) <> "**", credits item] <> media item <> foldMap (pure . excerpt . textOf) (bodyOf item))
    | otherwise =
        let address = site <> Text.takeWhile (/= '?') (value "href" item)
            titles = concatMap (named "a" . descendants . children) (named "h2" (descendants [item]))
            score = foldMap (value "score") (listToMaybe (named "shreddit-comment-action-row" (descendants [item])))
            time = foldMap (value "ts") (listToMaybe (named "faceplate-timeago" (descendants [item])))
         in Text.intercalate "\n\n" (["Comment on **" <> link (foldMap textOf titles) address <> "**", dotted [Just ("r/" <> Text.takeWhile (/= '/') (Text.drop 3 (value "href" item))), Just (date time), counted "point" score]] <> foldMap (pure . written) (bodyOf item))
  where
    excerpt text = case Text.splitAt 300 (Text.unwords (Text.words text)) of
        (start, "") -> start
        (start, _) -> start <> "…"

-- | Where and when it was posted and by whom, and what came of it.
credits :: Node -> Text
credits post =
    dotted
        [ Just (value "subreddit-prefixed-name" post)
        , Just ("by " <> value "author" post)
        , Just (date (value "created-timestamp" post))
        , counted "point" (value "score" post)
        , counted "comment" (value "comment-count" post)
        , List.find (not . Text.null) (map (Text.strip . textOf) (named "shreddit-post-flair" (descendants [post])))
        ]

-- | What the author of a post or a comment wrote, without the replies to it.
bodyOf :: Node -> Maybe Node
bodyOf = List.find (not . isComment) . outermost (\node -> isComment node || "-post-rtjson-content" `Text.isSuffixOf` value "id" node) . children

written :: Node -> Text
written = markdown site . pure

-- | What a post shows besides its text.
media :: Node -> [Text]
media post = case value "post-type" post of
    "image" -> [embed "" target]
    "gallery" -> [Text.intercalate "\n" (map picture (named "figure" inside))]
    "video" -> [link "video" target]
    "link" -> ["<" <> target <> ">"]
    "crosspost" -> [quoted container]
    "poll"
        | choices@(_ : _) <- named "faceplate-radio-input" inside -> [Text.intercalate "\n" ("Poll, whose results only voters see:" : map (("- " <>) . Text.unwords . Text.words . textOf) choices)]
        | otherwise -> [container]
    _ -> []
  where
    target = value "content-href" post
    containers = outermost ((== "post-media-container") . value "slot") (children post)
    inside = descendants containers
    container = markdown site containers
    -- A figure has the picture in full after its preview.
    picture figure =
        let within = descendants [figure]
         in embed (foldMap (value "image-caption") (listToMaybe (named "gallery-caption" within))) (fromMaybe "" (listToMaybe (reverse (mapMaybe (attribute "src") (named "img" within)))))

-- | The comments of the post at the URL in their tree, and what is left folded.
commentsText :: URL -> Node -> Node -> [Text]
commentsText url post tree = ("## " <> count <> if shown == "0" && total /= "0" then " (Reddit didn't show them: deleted, or ask again)" else "") : map entry (entries tree)
  where
    total = value "comment-count" post
    shown = Text.pack (show (length (named "shreddit-comment" (descendants [tree]))))
    count = (if shown == total then "" else shown <> " of ") <> fromMaybe "comments" (counted "comment" total)
    entry node
        | isComment node = commentText (value "author" post) node
        | otherwise = "- More comments, which come first in another order: <" <> Text.takeWhile (/= '?') (urlText url) <> "?sort=new>, or `top`, `controversial`, `old`"

-- | The comments and folds right under a comment or the tree. Under each comment the site repeats its fold as a hidden link.
entries :: Node -> [Node]
entries = outermost (\node -> isComment node || "/more-comments/" `Text.isInfixOf` value "src" node || "more-comments-link" `Text.isInfixOf` value "class" node && value "slot" node == "children") . children

isComment :: Node -> Bool
isComment = isNamed ["shreddit-comment"]

-- | A comment on a post of the author's, as an item of a list with the replies to it as a list in it.
commentText :: Text -> Node -> Text
commentText poster comment = "- " <> indented (Text.intercalate "\n\n" (heading : body : map entry (entries comment)))
  where
    author = value "author" comment
    time = date (value "created" comment)
    address = site <> value "permalink" comment
    heading = dotted [Just ("**" <> author <> "**" <> if author == poster && author /= "[deleted]" then " (OP)" else ""), counted "point" (value "score" comment), Just (if Text.null (value "permalink" comment) then time else link time address)]
    body = maybe "[deleted]" written (bodyOf comment)
    entry node
        | isComment node = commentText poster node
        | otherwise = "- " <> fromMaybe "more replies" (counted "more reply" (foldMap (value "number") (listToMaybe (named "faceplate-number" (descendants [node]))))) <> ": <" <> address <> ">"

indented :: Text -> Text
indented = Text.intercalate "\n" . onRest . Text.splitOn "\n"
  where
    onRest = \case
        [] -> []
        start : others -> start : map (\line -> if Text.null line then line else "  " <> line) others

dotted :: [Maybe Text] -> Text
dotted = Text.intercalate " · " . catMaybes

-- | How many of the thing there are, unless Reddit doesn't say.
counted :: Text -> Text -> Maybe Text
counted thing number
    | Text.null number = Nothing
    | number == "1" = Just ("1 " <> thing)
    | otherwise = Just (number <> " " <> maybe (thing <> "s") (<> "ies") (Text.stripSuffix "y" thing))

-- | The minute of a time that Reddit gives, which is in UTC.
date :: Text -> Text
date time = Text.replace "T" " " (Text.take 16 time) <> " UTC"
