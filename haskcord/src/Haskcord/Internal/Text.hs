-- | Discord's text: what one writes as Discord's markup, split into messages within Discord's limit, and what others send as a person sees it.
module Haskcord.Internal.Text (
    messageLimit,
    discordLength,
    splitMessage,
    CodeBlock (..),
    codeBlocks,
    MentionNames (..),
    readable,
    Markup (..),
    CustomEmoji (..),
    markup,
) where

import Control.Applicative ((<|>))
import Control.Monad qualified as Monad
import Data.Char qualified as Char
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import Data.Text.Read qualified as Text.Read
import Data.Word qualified as Word
import Haskcord.Internal.Object

-- | Discord's limit on a message's length, as 'discordLength' measures it.
messageLimit :: Int
messageLimit = 2000

-- | A text's length in UTF-16 code units: never less than its count of characters, whichever of the two Discord counts.
discordLength :: Text.Text -> Int
discordLength = Text.foldl' (\units character -> units + if Char.ord character > 0xFFFF then 2 else 1) 0

takeUnits :: Int -> Text.Text -> Text.Text
takeUnits limit text = Text.take (go 0 0 (Text.unpack text)) text
  where
    go taken _ [] = taken
    go taken units (character : rest)
        | units + width > limit = taken
        | otherwise = go (taken + 1) (units + width) rest
      where
        width = if Char.ord character > 0xFFFF then 2 else 1

-- | A code block's place in a text, in characters, and its language, as in @```js@, or empty.
data CodeBlock = CodeBlock {start :: Int, end :: Int, language :: Text.Text}
    deriving (Eq, Show)

data Segment = Prose Text.Text | Code Text.Text

segments :: Text.Text -> [Segment]
segments = go ""
  where
    go prose text = case Text.breakOn "`" text of
        (before, "") -> proseSegment (prose <> before)
        (before, ticked) -> case codeLength ticked of
            Just codeEnd -> proseSegment (prose <> before) <> (Code (Text.take codeEnd ticked) : go "" (Text.drop codeEnd ticked))
            Nothing -> go (prose <> before <> "`") (Text.drop 1 ticked)
    proseSegment prose = [Prose prose | not (Text.null prose)]
    codeLength ticked
        | "```" `Text.isPrefixOf` ticked =
            let (inside, after) = Text.breakOn "```" (Text.drop 3 ticked)
             in Just (3 + Text.length inside + if Text.null after then 0 else 3)
        | (inside, after) <- Text.break (\character -> character == '`' || character == '\n') (Text.drop 1 ticked)
        , "`" `Text.isPrefixOf` after =
            Just (2 + Text.length inside)
        | otherwise = Nothing

-- | The fenced code blocks of the text.
codeBlocks :: Text.Text -> [CodeBlock]
codeBlocks = go 0 . segments
  where
    go position = \case
        [] -> []
        Prose prose : rest -> go (position + Text.length prose) rest
        Code code : rest
            | "```" `Text.isPrefixOf` code -> CodeBlock{start = position, end = position + Text.length code, language = languageOf (Text.drop 3 code)} : go (position + Text.length code) rest
            | otherwise -> go (position + Text.length code) rest
    languageOf opening =
        let (name, rest) = Text.span (\character -> Char.isAlphaNum character || character `elem` ("_+#.-" :: String)) opening
         in if not (Text.null name) && "\n" `Text.isPrefixOf` rest then name else ""

-- | Splits the text into messages within the limit, preferring paragraph, then line, then word boundaries. A code block cut by a split is closed and reopened, so that each part renders on its own, and no part has an empty piece of it. An empty text is no messages.
splitMessage :: Int -> Text.Text -> [Text.Text]
splitMessage limit = go ""
  where
    go reopen remaining
        | Text.null remaining = []
        | discordLength whole <= limit = [whole]
        | otherwise =
            let window = takeUnits (limit - 4) whole
                cut = boundary window
                part = Text.take cut whole
                rest = dropBreak (Text.drop cut whole)
             in case List.find (\block -> block.start < cut && cut < block.end) (codeBlocks whole) of
                    Just open
                        | blank (Text.drop (open.start + 3 + Text.length open.language) part)
                        , before <- Text.take open.start whole
                        , not (blank before) ->
                            Text.stripEnd before : go "" (Text.drop open.start whole)
                        | contentEnd <- if "```" `Text.isSuffixOf` Text.take (open.end - open.start - 3) (Text.drop (open.start + 3) whole) then open.end - 3 else open.end
                        , blank (Text.take (contentEnd - cut) (Text.drop cut whole)) ->
                            Text.stripEnd (Text.take contentEnd part) <> "\n```" : go "" (dropBreak (Text.drop open.end whole))
                    Just open ->
                        let fence = "```" <> open.language
                            nextReopen = (if 4 * discordLength fence <= limit then fence else "```") <> "\n"
                         in Text.stripEnd (part <> "\n```") : go nextReopen rest
                    Nothing -> Text.stripEnd part : go "" rest
      where
        whole = reopen <> remaining
        blank = Text.all Char.isSpace
        boundary window =
            let atLeastHalf = Monad.mfilter (\cut -> 2 * cut >= limit)
                chosen = atLeastHalf (lastIndexOf "\n\n" window) <|> atLeastHalf (lastIndexOf "\n" window) <|> lastIndexOf " " window
             in case chosen of
                    Just cut | cut > Text.length reopen -> cut
                    _ -> Text.length window

dropBreak :: Text.Text -> Text.Text
dropBreak text =
    let (space, after) = Text.span Char.isSpace text
     in case Text.breakOnEnd "\n" space of
            ("", _) -> after
            (_, indentation) -> indentation <> after

lastIndexOf :: Text.Text -> Text.Text -> Maybe Int
lastIndexOf needle haystack = case Text.breakOnAll needle haystack of
    [] -> Nothing
    found -> Just (Text.length (fst (last found)))

-- | The names of what a message mentions, by id, as Discord's markup gives them.
data MentionNames = MentionNames {users :: Map.Map Word.Word64 Text.Text, channels :: Map.Map Word.Word64 Text.Text, roles :: Map.Map Word.Word64 Text.Text}

-- | Discord's markup as a person sees it: mentions by name, and custom emoji as @:name:@. A mention whose name isn't known stays as it is.
readable :: MentionNames -> Text.Text -> Text.Text
readable names text = case Text.breakOn "<" text of
    (before, "") -> before
    (before, marked) -> case mention marked of
        Just (shown, rest) -> before <> shown <> readable names rest
        Nothing -> before <> "<" <> readable names (Text.drop 1 marked)
  where
    mention marked =
        Maybe.listToMaybe
            ( Maybe.catMaybes
                [ named "<@!" "@" names.users marked
                , named "<@&" "@" names.roles marked
                , named "<@" "@" names.users marked
                , named "<#" "#" names.channels marked
                , customEmojiName "<:" marked
                , customEmojiName "<a:" marked
                ]
            )
    named opening sigil known marked = do
        afterOpening <- Text.stripPrefix opening marked
        (number, afterNumber) <- either (const Nothing) Just (Text.Read.decimal afterOpening)
        rest <- Text.stripPrefix ">" afterNumber
        name <- Map.lookup number known
        Just (sigil <> name, rest)
    customEmojiName opening marked = do
        afterOpening <- Text.stripPrefix opening marked
        let (name, afterName) = Text.span (\character -> Char.isAlphaNum character || character == '_') afterOpening
        afterColon <- if Text.null name then Nothing else Text.stripPrefix ":" afterName
        (_ :: Word.Word64, afterNumber) <- either (const Nothing) Just (Text.Read.decimal afterColon)
        rest <- Text.stripPrefix ">" afterNumber
        Just (":" <> name <> ":", rest)

-- | Looks up each name that is written in @m@: a user by username or, where unambiguous, display name or nickname; a role, a channel and a custom emoji by name.
data Markup m = Markup
    { user :: Text.Text -> m (Maybe UserID)
    , role :: Text.Text -> m (Maybe RoleID)
    , channel :: Text.Text -> m (Maybe ChannelID)
    , emoji :: Text.Text -> m (Maybe CustomEmoji)
    }

-- | A guild's own emoji, which Discord's markup names by id.
data CustomEmoji = CustomEmoji {id :: EmojiID, name :: Text.Text, animated :: Bool}
    deriving (Eq, Show)

-- | A text as Discord's markup: @\@user@ and @\@role@ mentions, @#channel@ links and @:name:@ custom emoji become real ones, and what names nothing known stays as written. Code is left alone.
--
-- Each kind is replaced left to right, each match judged by the characters before it in the text as written, and the next sought after it. A word's characters are ASCII letters, digits and @_@.
markup :: (Monad m) => Markup m -> Text.Text -> m Text.Text
markup lookups text = Text.concat <$> traverse marked (segments text)
  where
    marked = \case
        Code code -> pure code
        Prose prose -> mentionMarkup lookups prose >>= channelMarkup lookups >>= emojiMarkup lookups

mentionMarkup :: (Monad m) => Markup m -> Text.Text -> m Text.Text
mentionMarkup lookups = replaceMatches '@' (\before -> asciiWord before || before `elem` ("<@" :: String)) written mention
  where
    written after = case Text.uncons after of
        Just (first, _)
            | not (anySpace first || first `elem` ("@<>" :: String))
            , name <- Text.take 32 (Text.takeWhile (`notElem` ("\n@<>" :: String)) after)
            , Text.length name >= 2 ->
                Just (Text.splitAt (Text.length name) after)
        _ -> Nothing
    mention name = longest (Text.length name)
      where
        longest end
            | end < 2 = pure Nothing
            | betweenWords (Text.splitAt end name) =
                named (Text.take end name) >>= \case
                    Just found -> pure (Just (found <> Text.drop end name))
                    Nothing -> longest (end - 1)
            | otherwise = longest (end - 1)
    betweenWords (candidate, rest) =
        not (maybe False (anySpace . snd) (Text.unsnoc candidate)) && case Text.unpack (Text.take 2 rest) of
            first : _ | asciiWord first -> False
            ['.', second] -> not (asciiWord second)
            _ -> True
    named candidate =
        lookups.user candidate >>= \case
            Just user -> pure (Just ("<@" <> snowflakeText user <> ">"))
            Nothing -> fmap (\role -> "<@&" <> snowflakeText role <> ">") <$> lookups.role candidate

channelMarkup :: (Monad m) => Markup m -> Text.Text -> m Text.Text
channelMarkup lookups = replaceMatches '#' (\before -> asciiWord before || before `elem` ("<&#/" :: String)) written link
  where
    written after = case Text.take 100 (Text.takeWhile (\character -> asciiWord character || character == '-') after) of
        "" -> Nothing
        name -> Just (Text.splitAt (Text.length name) after)
    link name = fmap (\channel -> "<#" <> snowflakeText channel <> ">") <$> lookups.channel name

emojiMarkup :: (Monad m) => Markup m -> Text.Text -> m Text.Text
emojiMarkup lookups = replaceMatches ':' (\before -> asciiWord before || before == '<') written render
  where
    written after =
        let name = Text.takeWhile asciiWord after
         in if Text.length name >= 2 && Text.length name <= 32 && ":" `Text.isPrefixOf` Text.drop (Text.length name) after
                then Just (Text.splitAt (Text.length name + 1) after)
                else Nothing
    render closed =
        fmap (\found -> "<" <> (if found.animated then "a" else "") <> ":" <> found.name <> ":" <> snowflakeText found.id <> ">")
            <$> lookups.emoji (Text.dropEnd 1 closed)

replaceMatches ::
    (Monad m) => Char -> (Char -> Bool) -> (Text.Text -> Maybe (Text.Text, Text.Text)) -> (Text.Text -> m (Maybe Text.Text)) -> Text.Text -> m Text.Text
replaceMatches sigil ruledOut match replace = fmap Text.concat . go Nothing
  where
    go previous text = case Text.break (== sigil) text of
        (before, "") -> pure [before]
        (before, sigilled) ->
            let after = Text.drop 1 sigilled
                preceding = maybe previous (Just . snd) (Text.unsnoc before)
             in case match after of
                    Just (matched, rest) | not (maybe False ruledOut preceding) -> do
                        replaced <- replace matched
                        ([before, Maybe.fromMaybe (Text.cons sigil matched) replaced] <>) <$> go (Just (Text.last (Text.cons sigil matched))) rest
                    _ -> ([before, Text.singleton sigil] <>) <$> go (Just sigil) after

asciiWord :: Char -> Bool
asciiWord character = Char.isAscii character && (Char.isAlphaNum character || character == '_')

anySpace :: Char -> Bool
anySpace character = Char.isSpace character || character `elem` ("\x2028\x2029\xFEFF" :: String)
