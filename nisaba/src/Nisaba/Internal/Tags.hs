-- | HTML as its tags and text, in slices of the page.
module Nisaba.Internal.Tags (
    Tag (..),
    tags,
) where

import Data.Bifunctor (first)
import Data.Char qualified as Char
import Data.Text (Text)
import Data.Text qualified as Text
import Text.HTML.TagSoup.Entity qualified as Entity

data Tag = Open Text [(Text, Text)] | Close Text | Content Text
    deriving (Eq, Show)

-- | The tags and the text between them, names in small letters and entities read, without comments, scripts and styles. A tag that closes itself is an 'Open' and a 'Close'.
tags :: Text -> [Tag]
tags html = case Text.breakOn "<" html of
    ("", "") -> []
    ("", markup) -> tag (Text.drop 1 markup)
    (text, markup) -> Content (entities text) : tags markup

-- | The tags from after a @<@.
tag :: Text -> [Tag]
tag markup = case Text.uncons markup of
    Just ('!', rest)
        | Just comment <- Text.stripPrefix "--" rest -> tags (after "-->" comment)
        | otherwise -> tags (after ">" rest)
    Just ('?', rest) -> tags (after ">" rest)
    Just ('/', rest)
        | startsName rest -> let (name, end) = nameOf rest in Close name : tags (after ">" end)
    Just _
        | startsName markup -> element (nameOf markup)
    _ -> Content "<" : tags markup
  where
    startsName = maybe False (Char.isAsciiUpper . Char.toUpper . fst) . Text.uncons
    nameOf = first lower . Text.break (\character -> Char.isSpace character || character == '>' || character == '/')

element :: (Text, Text) -> [Tag]
element (name, rest)
    | name `elem` ["script", "style"] = tags (afterClose name inside)
    | closesItself = Open name found : Close name : tags inside
    | otherwise = Open name found : tags inside
  where
    (found, closesItself, inside) = attributes rest

-- | The attributes up to the tag's end, whether it closes itself, and what follows it.
attributes :: Text -> ([(Text, Text)], Bool, Text)
attributes text = case Text.uncons start of
    Nothing -> ([], False, "")
    Just ('>', rest) -> ([], "/" `Text.isSuffixOf` skipped, rest)
    _ ->
        let (name, afterName) = Text.break (\character -> Char.isSpace character || character `elem` ("=>/" :: String)) start
            (value, afterValue) = maybe ("", afterName) valueOf (Text.stripPrefix "=" (Text.stripStart afterName))
            (others, closesItself, rest) = attributes afterValue
         in ((lower name, entities value) : others, closesItself, rest)
  where
    (skipped, start) = Text.span (\character -> Char.isSpace character || character == '/') text
    valueOf assigned = case Text.uncons (Text.stripStart assigned) of
        Just (quote, rest) | quote == '"' || quote == '\'' -> Text.drop 1 <$> Text.break (== quote) rest
        _ -> Text.break (\character -> Char.isSpace character || character == '>') (Text.stripStart assigned)

after :: Text -> Text -> Text
after end text = Text.drop (Text.length end) (snd (Text.breakOn end text))

-- | What follows the element's closing tag, in letters of either size.
afterClose :: Text -> Text -> Text
afterClose name text
    | Text.null rest = ""
    | lower (Text.take (Text.length name) close) == name = after ">" close
    | otherwise = afterClose name close
  where
    rest = snd (Text.breakOn "</" text)
    close = Text.drop 2 rest

lower :: Text -> Text
lower text
    | Text.any Char.isAsciiUpper text = Text.map Char.toLower text
    | otherwise = text

entities :: Text -> Text
entities text = case Text.splitOn "&" text of
    start : others@(_ : _) -> Text.concat (start : map entity others)
    _ -> text
  where
    entity piece = case Text.break (== ';') (Text.take 40 piece) of
        (name, end)
            | not (Text.null end)
            , Just character <- Entity.lookupEntity (Text.unpack (if "#" `Text.isPrefixOf` name then name else name <> ";")) ->
                Text.pack character <> Text.drop (Text.length name + 1) piece
        _ -> "&" <> piece
