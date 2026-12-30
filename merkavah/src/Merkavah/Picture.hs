-- | The files that events show, each a blob in the ledger, which they have as Markdown has a picture: @![a goat](ref:3f9a…)@.
--
-- The model sees only the beginning of the ref, and what it writes can have the file again by that. @![a goat|300](ref:3f9a…)@ is a picture no more than 300 pixels wide. @![a horn](ref:3f9a…#xywh=…)@ is a part of the file ("Merkavah.Fragment"), and any other event can be shown so too: what the model sees of these is in the ledger as well.
module Merkavah.Picture (Files (..), Blob (..), Target (..), targetText, targetsIn, completed, link, filesIn, seenOf, withoutSounds, seenAs, narrowAs, widthsIn, pictureType, soundType, richOf, stored, naming, blobOf, linking, weight, newestAsPictures) where

import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (isDigit, isHexDigit)
import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.List (find, intersperse, mapAccumR, nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Haskcord qualified
import Kushim (Entry (..), Event (..), Ledger, Ref (..), SQLData (..), Sql, Transaction, Where (..), ofKind)
import Kushim qualified
import Merkavah.FFmpeg (packed)
import Merkavah.Inference (Message (..), Part (..), Result (..), Rich, fileInWords, isSound)
import Merkavah.Inference.Picture (fits, longest)
import Text.Read (readMaybe)

-- | The files, and what the model sees of what isn't one, or is a part of one.
data Files = Files {blobs :: Map Ref Blob, seen :: Map Target Text}

instance Semigroup Files where
    one <> other = Files{blobs = one.blobs <> other.blobs, seen = one.seen <> other.seen}

instance Monoid Files where
    mempty = Files{blobs = Map.empty, seen = Map.empty}

-- | An event, or the part of it that is after its ref: @#t=10,20@. It is empty for all of it.
data Target = Target {ref :: Ref, part :: Text}
    deriving (Eq, Ord, Show)

targetText :: Target -> Text
targetText target = Kushim.written target.ref <> target.part

targetIn :: Text -> Maybe Target
targetIn text = do
    (hash, part) <- Text.splitAt 64 <$> Text.stripPrefix "ref:" text
    if Text.length hash == 64 && Text.all isHexDigit hash && (Text.null part || "#" `Text.isPrefixOf` part) then Just Target{ref = Ref hash, part} else Nothing

-- | A file, what the model sees of it if that isn't the file itself, as an event's text, and the copies of a picture that a request may have, by the most pixels that they were to be wide.
data Blob = Blob {mediaType :: Text, content :: ByteString, seen :: Maybe Text, narrow :: Map Int ByteString}

-- | The files that the texts show, and those that are shown of these.
filesIn :: Ledger -> [Text] -> IO Files
filesIn ledger texts = case concatMap targetsIn texts of
    [] -> pure mempty
    targets -> do
        let refs = nub [target.ref | target <- targets, Text.null target.part]
        (blobs, seen, copies) <- Kushim.transact ledger do
            blobs <- Kushim.query (ofKind ".blob" <> among "ref" [ref | Ref ref <- refs])
            seen <- seenOf targets
            copies <- Kushim.query (ofKind ".narrow" <> among "header ->> '$.of'" (map Kushim.written refs))
            pure (blobs, seen, copies)
        let narrowOf = Map.fromListWith (flip (<>)) [(of', Map.singleton width content) | entry <- copies, Just of' <- [Map.lookup "of" entry.event.header], Just width <- [readMaybe . Text.unpack =<< Map.lookup "width" entry.event.header], Just (_, content) <- [Haskcord.blobIn entry.event{kind = ".blob"}], fits content]
            found = Map.fromList [(entry.ref, Blob{mediaType, content, seen = Map.lookup Target{ref = entry.ref, part = ""} seen, narrow = Map.findWithDefault Map.empty (Kushim.written entry.ref) narrowOf}) | entry <- blobs, Just (mediaType, content) <- [Haskcord.blobIn entry.event]]
        (Files{blobs = found, seen} <>) <$> filesIn ledger (Map.elems seen)

among :: Sql -> [Text] -> Where
among field values = Where (foldr (<>) ")" (field <> " IN (" : intersperse ", " ["?" | _ <- values])) (map SQLText values)

-- | What the model sees of each, as far as it was looked at: the first, if two looked at once.
seenOf :: [Target] -> Transaction mode (Map Target Text)
seenOf [] = pure Map.empty
seenOf targets = (\entries -> Map.fromListWith (\_ first -> first) [(target, entry.event.text) | entry <- entries, Just target <- [targetIn =<< Map.lookup "of" entry.event.header]]) <$> Kushim.query (ofKind ".seen" <> among "header ->> '$.of'" (map targetText (nub targets)))

-- | For a model that doesn't hear, to which a sound is only its name in the text.
withoutSounds :: Files -> Files
withoutSounds files = files{blobs = Map.filter (not . isHeard) files.blobs}

-- | The type of a sound that was made for models to hear. What people send is of other types, and is looked at first.
soundType :: Text
soundType = "audio/ogg; codecs=opus"

isHeard :: Blob -> Bool
isHeard blob = blob.mediaType == soundType && null blob.seen

-- | What the model is shown of it, in a text as events have it.
seenAs :: Target -> Text -> Event
seenAs target = Event ".seen" (Map.singleton "of" (targetText target)) . Kushim.Text

-- | A copy of the picture that is no wider than this.
narrowAs :: Ref -> Int -> ByteString -> Event
narrowAs ref width content = blob{kind = ".narrow", header = Map.fromList [("of", Kushim.written ref), ("width", Text.show width)] <> blob.header}
  where
    blob = Haskcord.blob (fromMaybe "" (pictureType content)) content

-- | The files that the text shows in a width of its own.
widthsIn :: Text -> [(Ref, Int)]
widthsIn text = [(ref, width) | Link words' target <- pieces text, Just Target{ref, part = ""} <- [targetIn target], Just width <- [widthOf words']]

-- | 300, of @a goat|300@.
widthOf :: Text -> Maybe Int
widthOf words' = case Text.breakOnEnd "|" words' of
    (before, digits) | not (Text.null before), not (Text.null digits), Text.length digits <= 4, Text.all isDigit digits -> readMaybe (Text.unpack digits)
    _ -> Nothing

-- | The picture as the text shows it, or its largest copy, if a request may have either.
asShown :: Text -> Blob -> Maybe ByteString
asShown words' blob = find fits (toList (widthOf words' >>= (`Map.lookup` blob.narrow)) <> [blob.content] <> toList (Map.lookup longest blob.narrow))

targetsIn :: Text -> [Target]
targetsIn text = [target | Link _ written <- pieces text, Just target <- [targetIn written]]

data Piece = Words Text | Link Text Text

pieces :: Text -> [Piece]
pieces text = case Text.breakOn "![" text of
    (_, "") -> [Words text]
    (before, found)
        | (words', rest) <- Text.breakOn "](" (Text.drop 2 found)
        , (target, after) <- Text.breakOn ")" (Text.drop 2 rest)
        , not (Text.null after) && not (Text.any (== '\n') (words' <> target)) ->
            Words before : Link words' target : pieces (Text.drop 1 after)
        | otherwise -> Words (before <> "![") : pieces (Text.drop 2 found)

link :: Text -> Text -> Text
link words' target = "![" <> words' <> "](" <> target <> ")"

blobAt :: Files -> Target -> Maybe Blob
blobAt files target = if Text.null target.part then Map.lookup target.ref files.blobs else Nothing

-- | The text of an event with its pictures as what they are, and other files by what they are. A picture that is broken, or too large and without a copy, stays text, as an API would refuse the whole request for it.
richOf :: Files -> Text -> Rich
richOf files text = case filter (not . isBlank) (joined (concatMap rich (pieces (Haskcord.withoutBytes text)))) of
    [] -> [Text text]
    found -> found
  where
    isBlank = \case
        Text words' -> Text.null (Text.strip words')
        _ -> False
    rich = \case
        Words words' -> [Text words']
        Link words' written
            | Just target <- targetIn written
            , Just blob <- blobAt files target ->
                let line = short words' target
                    described = line <> " " <> fileInWords "file" blob.mediaType (ByteString.length blob.content)
                 in case blob.seen of
                        Just text' -> setIn described text'
                        Nothing | Just content <- asShown words' blob, Just mediaType <- pictureType content -> [Text line, File{mediaType, content}]
                        Nothing | isHeard blob -> [Text line, File{mediaType = "audio/ogg", content = blob.content}]
                        Nothing -> [Text described]
            | Just target <- targetIn written, Just text' <- Map.lookup target files.seen -> setIn (short words' target) text'
            | otherwise -> [Text (link words' written)]
    short words' Target{ref = Ref hash, part} = link words' ("ref:" <> Text.take 8 hash <> part)
    -- so that nothing in it can pass for a header
    setIn line text' = Text (line <> "\n  ") : concatMap rich (pieces (Text.replace "\n" "\n  " text')) <> [Text "\n"]
    joined = \case
        Text one : Text other : later -> joined (Text (one <> other) : later)
        part : later -> part : joined later
        [] -> []

-- | The text with each file in it, @![a goat](target)@, as the function has it, given the words and the target. What is in code stays as it is.
linking :: (Monad m) => (Text -> Text -> m Text) -> Text -> m Text
linking change = fmap (Text.intercalate "```") . outside (fmap (Text.intercalate "`") . outside changed . Text.splitOn "`") . Text.splitOn "```"
  where
    outside each parts' = sequence (zipWith (\isCode part -> if isCode then pure part else each part) (cycle [False, True]) parts')
    changed = fmap Text.concat . traverse (\case Words words' -> pure words'; Link words' target -> change words' target) . pieces

-- | The blob whose ref begins like this, @ref:3f9a2c17@, with or without what is before the colon.
blobOf :: Ledger -> Text -> IO (Maybe Entry)
blobOf ledger target
    | Text.length beginning < 6 || not (Text.all isHexDigit beginning) = pure Nothing
    | otherwise = listToMaybe <$> Kushim.transact ledger (Kushim.query (Kushim.newest 1 (ofKind ".blob" <> Where "substr(ref, 1, ?) = ?" [SQLInteger (fromIntegral (Text.length beginning)), SQLText beginning])))
  where
    beginning = maybe target id (Text.stripPrefix "ref:" target)

-- | What @ref:3f9a2c17#t=10,20@ means, whose ref is the beginning of one: a file before another event, and either before one of which the ledger only has what is seen of this part.
completed :: Text -> Transaction mode (Maybe Target)
completed text
    | Text.length beginning < 6 || not (Text.all isHexDigit beginning) = pure Nothing
    | otherwise = do
        entries <- Kushim.query (begins "ref" beginning)
        seen <- if null entries then Kushim.query (ofKind ".seen" <> begins "header ->> '$.of'" ("ref:" <> beginning)) else pure []
        let refs = [entry.ref | wanted <- [True, False], entry <- entries, (entry.event.kind == ".blob") == wanted] <> [target.ref | entry <- seen, Just target <- [targetIn =<< Map.lookup "of" entry.event.header], target.part == part]
        pure (listToMaybe [Target{ref, part} | ref <- refs])
  where
    (beginning, part) = Text.break (== '#') (fromMaybe text (Text.stripPrefix "ref:" text))
    -- g comes after every digit
    begins field start = Where (field <> " >= ? AND " <> field <> " < ?") [SQLText start, SQLText (start <> "g")]

-- | The text that a model wrote, with whole refs for what it names in it. What isn't there stays as it was written.
naming :: Ledger -> Text -> IO Text
naming ledger = linking \words' target ->
    link words' . maybe target targetText <$> if "ref:" `Text.isPrefixOf` target then Kushim.transact ledger (completed target) else pure Nothing

-- | The type of a picture that models take, by its bytes, which know better than whoever sent it, if it is whole.
pictureType :: ByteString -> Maybe Text
pictureType bytes = find (`isWhole` bytes) ["image/png", "image/jpeg", "image/gif", "image/webp"]

isWhole :: Text -> ByteString -> Bool
isWhole mediaType bytes = case mediaType of
    "image/png" -> "\x89PNG\r\n\x1a\n" `ByteString.isPrefixOf` bytes && "IEND\xae\x42\x60\x82" `ByteString.isSuffixOf` bytes
    "image/jpeg" -> "\xff\xd8\xff" `ByteString.isPrefixOf` bytes && "\xff\xd9" `ByteString.isInfixOf` ByteString.takeEnd 4096 bytes
    "image/gif" -> "GIF8" `ByteString.isPrefixOf` bytes && "\x3b" `ByteString.isInfixOf` ByteString.takeEnd 16 bytes
    "image/webp" -> "RIFF" `ByteString.isPrefixOf` bytes && "WEBP" `ByteString.isPrefixOf` ByteString.drop 8 bytes && size (ByteString.take 4 (ByteString.drop 4 bytes)) + 8 <= ByteString.length bytes
    _ -> False
  where
    size = ByteString.foldr (\byte rest -> rest `shiftL` 8 .|. fromIntegral byte) 0

-- | The text that an event has for it, with its files put into the ledger.
stored :: Ledger -> Rich -> IO Text
stored ledger =
    fmap (Text.intercalate "\n") . traverse \case
        Text text -> pure text
        File{mediaType, content} -> packed mediaType content >>= fmap (Haskcord.showing "") . Kushim.transact ledger . Kushim.append Nothing . uncurry Haskcord.blob

-- | About how many bytes the pictures and sounds that the texts show are. A small picture weighs something too, since an API takes only so many.
weight :: Files -> [Text] -> Int
weight files texts = sum [weighedAt words' target | text <- texts, Link words' written <- pieces text, Just target <- [targetIn written]]
  where
    weighedAt words' target = maybe (maybe 0 (weight files . pure) (Map.lookup target files.seen)) (weighed words') (blobAt files target)
    weighed words' blob
        | isHeard blob = ByteString.length blob.content
        | otherwise = maybe (max lightest (maybe 0 ByteString.length (asShown words' blob))) (weight files . pure) blob.seen

-- | With 15 MB of pictures a context is made anew, and some models take no more than a hundred of them.
lightest :: Int
lightest = 160_000

-- | Has the newest pictures and sounds as they are, up to so many bytes, and those before them in words.
newestAsPictures :: Int -> [Maybe Message] -> [Maybe Message]
newestAsPictures most = snd . mapAccumR (\after message -> maybe (after, Nothing) (fmap Just . older after) message) 0
  where
    older after message =
        let total = after + sum (fst (parts (\part -> ([weighed part], part)) message))
         in (total, if total > most then runIdentity (parts (Identity . worded) message) else message)
    weighed = \case
        part@File{content} | isSound part -> ByteString.length content
        File{content} -> max lightest (ByteString.length content)
        _ -> 0
    worded = \case
        part@File{content} | isSound part -> Text (fileInWords "sound" "" (ByteString.length content))
        File{content} -> Text (fileInWords "image" "" (ByteString.length content))
        part -> part

parts :: (Applicative f) => (Part -> f Part) -> Message -> f Message
parts change = \case
    System rich -> System <$> traverse change rich
    User rich -> User <$> traverse change rich
    ToolResult result -> ToolResult <$> resulting result
    LateResult result -> LateResult <$> resulting result
    message -> pure message
  where
    resulting result = (\output -> result{output}) <$> traverse change result.output
