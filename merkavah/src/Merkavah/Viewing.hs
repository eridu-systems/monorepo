-- | How a file looks to a model, which sees text and stills, whether somebody sent it or the model asked for it.
module Merkavah.Viewing (Kind (..), kindOf, view, pages, frames, watch, zoom, spectrogram, transcribe, Stretch (..), conversation, thumbnail, Seconds, viewed, looked, narrowed, fitted) where

import Control.Exception (IOException, displayException, try)
import Control.Monad (forM_)
import Data.Bifunctor (bimap)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.List (find, intercalate, maximumBy, nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', decodeUtf8Lenient)
import Haskcord qualified
import Kushim (Entry (..), Ledger, Ref)
import Kushim qualified
import Merkavah.FFmpeg (ffmpeg, running)
import Merkavah.Fragment (Fragment (..), Measure (..), fragmentIn, quoted)
import Merkavah.Inference (Part (..), Rich)
import Merkavah.Inference.Picture (fits, longest)
import Merkavah.Movement (whereItMoves)
import Merkavah.Picture (Blob (..), Files (..), Target (..), filesIn, narrowAs, pictureType, seenAs, soundType, stored, targetsIn, widthsIn)
import Merkavah.Pointing (inShort, unseen, upTo)
import Merkavah.Viewing.PDF qualified as PDF
import Numeric (showFFloat)
import System.Environment (getEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Text.Read (readMaybe)

type Seconds = Double

-- | What can be done with a file, by how its bytes begin.
data Kind = Still Text | Moving | Sound | Vector | Document | Words Text | Other
    deriving (Eq, Show)

kindOf :: ByteString -> Kind
kindOf bytes
    | Just mediaType <- pictureType bytes = if mediaType == "image/gif" || mediaType == "image/webp" && "ANIM" `ByteString.isInfixOf` beginning then Moving else Still mediaType
    | "GIF8" `ByteString.isPrefixOf` bytes || "ftyp" `ByteString.isPrefixOf` ByteString.drop 4 bytes || "\x1a\x45\xdf\xa3" `ByteString.isPrefixOf` bytes || "AVI " `ByteString.isPrefixOf` ByteString.drop 8 bytes = Moving
    | any (`ByteString.isPrefixOf` bytes) ["OggS", "ID3", "fLaC", "\xff\xfb", "\xff\xf3", "\xff\xf1"] || "WAVE" `ByteString.isPrefixOf` ByteString.drop 8 bytes = Sound
    | "%PDF-" `ByteString.isPrefixOf` bytes = Document
    | ByteString.elem 0 bytes = Other
    | Right text <- decodeUtf8' bytes = if "<svg" `Text.isInfixOf` Text.take 2_000 text then Vector else Words text
    | otherwise = Other
  where
    beginning = ByteString.take 200 bytes

-- | The file as a whole, if more than its name can be shown: a picture as itself, a video as the frames between which it moves, a PDF as Markdown, as many pages of it as begin within so many characters, and text, which an SVG is too, up to so many. A sound is a line about it and itself, for a model that hears.
view :: Int -> FilePath -> IO (Maybe Rich)
view most path = do
    bytes <- ByteString.readFile path
    case kindOf bytes of
        Still mediaType -> pure (Just [File{mediaType, content = bytes}])
        Moving -> do
            streams <- streamsOf path
            if "Video:" `Text.isInfixOf` streams
                then do
                    shown <- frames 8 Nothing path
                    pure (Just (soundLine streams <> shown))
                else Just <$> aSound streams
        Document -> do
            every <- readPDF path
            let begins = scanl (+) 0 (map (Text.length . (.markdown)) every)
                (shown, rest) = bimap (map fst) (map fst) (span ((< most) . snd) (zip every begins))
            pure (Just [Text (PDF.together shown <> foldMap (\left -> "\n\n… " <> Text.show (length rest) <> " more pages: `pages (" <> Text.show left.number <> ", " <> Text.show (length every) <> ")` shows them …") (listToMaybe rest))])
        Vector -> pure (Just [Text (upTo most (decodeUtf8Lenient bytes))])
        Words text -> pure (Just [Text (upTo most text)])
        Sound -> Just <$> (streamsOf path >>= aSound)
        Other -> pure Nothing
  where
    aSound streams = soundAs ("A sound of " <> lasting streams) (secondsIn (lasting streams)) [] path

-- | Of a video, if it has sound.
soundLine :: Text -> Rich
soundLine streams = [Text "It has sound, which you can't hear: watch shows it with what is said, transcribe writes that down, and spectrogram draws a part." | "Audio:" `Text.isInfixOf` streams]

-- | How long a file lasts, as ffmpeg says it.
lasting :: Text -> Text
lasting streams = Text.takeWhile (/= ',') (Text.drop 10 (snd (Text.breakOn "Duration: " streams)))

-- | A line about a sound, or the stretch of it that ffmpeg's options say, and itself.
soundAs :: Text -> Maybe Seconds -> [String] -> FilePath -> IO Rich
soundAs what lasts cut path = maybe [line ", which you can't hear: "] (\content -> [line ". If you aren't given it to hear: ", File{mediaType = soundType, content}]) <$> inOgg lasts cut path
  where
    line which = Text (what <> which <> "transcribe writes down who says what in it, and spectrogram draws a part.")

-- | The part of the file that is after the @#@ of a ref, or why there is none.
partOf :: Text -> FilePath -> IO Rich
partOf part path = do
    kind <- kindOf <$> ByteString.readFile path
    case fragmentIn (Text.drop 1 part) of
        Just (During from to) | kind `elem` [Moving, Sound] -> do
            streams <- streamsOf path
            let lasts = secondsIn (lasting streams)
                end = fromMaybe (1 / 0) (minimum' (toList to <> toList lasts))
            if
                | any (from >=) lasts -> pure [Text ("[it is only " <> foldMap clock lasts <> " long]")]
                | kind == Moving && "Video:" `Text.isInfixOf` streams -> (soundLine streams <>) <$> frames 8 (Just (from, end)) path
                | otherwise -> soundAs ("From " <> clock from <> foldMap ((" to " <>) . clock) to <> " of a sound of " <> lasting streams) (subtract from <$> minimum' (toList to <> toList lasts)) (["-ss", showFFloat (Just 3) from ""] <> foldMap (\until' -> ["-to", showFFloat (Just 3) until' ""]) to) path
        Just (Area measure area) | isPicture kind -> do
            (wide, high) <- if measure == Percent then pure (100, 100) else sizeOf kind
            let (x, y, width, height) = area
                (left, top) = (x / wide, y / high)
            if left >= 1 || top >= 1 then pure [Text "[this part is outside of the picture]"] else zoom (left, top, min (1 - left) (width / wide), min (1 - top) (height / high)) path
        Just (Quoted quote) | isText kind -> do
            text <- maybe "" (\rich -> Text.unlines [text | Text text <- rich]) <$> view maxBound path
            pure [Text (maybe "[these words aren't in it]" (upTo 1_000) (quoted quote text))]
        _ -> pure [Text "[it has no such part]"]
  where
    minimum' = \case
        [] -> Nothing
        some -> Just (minimum some)
    isPicture = \case
        Still _ -> True
        kind -> kind == Vector
    isText = \case
        Words _ -> True
        kind -> kind `elem` [Document, Vector]
    sizeOf kind = withSystemTempDirectory "size" \scratch -> do
        let drawn = scratch </> "drawn.png"
        source <- if kind == Vector then drawn <$ running scratch "resvg" [path, drawn] else pure path
        -- as it is shown, which a photo's own size isn't if it is turned
        said <- ffmpeg scratch ["-i", source, "-frames:v", "1", "-vf", "showinfo", "-f", "null", "-"]
        case [(wide, high) | word <- Text.words said, Just size <- [Text.stripPrefix "s:" word], [Just wide, Just high] <- [map (readMaybe . Text.unpack) (Text.splitOn "x" size)]] of
            size : _ -> pure size
            [] -> ioError (userError "its size isn't known")

-- | The sound in Opus, in 4 MB at most: at 24 kbit/s, or fewer if it is longer than 22 minutes. Nothing if it is longer than an hour and a half, or ffmpeg can't read it.
inOgg :: Maybe Seconds -> [String] -> FilePath -> IO (Maybe ByteString)
inOgg lasts cut path = withSystemTempDirectory "sound" \scratch -> do
    let copy = scratch </> "sound.ogg"
        rate = maybe 24_000 (min 24_000 . (32_000_000 /)) lasts
    if rate < 6_000
        then pure Nothing
        else either (\failure -> const Nothing (failure :: IOException)) Just <$> try (ffmpeg scratch (soundOf path <> cut <> ["-ac", "1", "-c:a", "libopus", "-b:a", show (round rate :: Int), copy]) >> ByteString.readFile copy)

-- | Of @00:03:12.50@.
secondsIn :: Text -> Maybe Seconds
secondsIn text = case traverse (readMaybe . Text.unpack) (Text.splitOn ":" text) of
    Just [hours, minutes, seconds] -> Just (hours * 3600 + minutes * 60 + seconds)
    _ -> Nothing

-- | The pages of a PDF from one number to another, as Markdown with LaTeX formulas.
pages :: (Int, Int) -> FilePath -> IO Text
pages (from, to) path = PDF.together . filter (\page -> page.number >= from && page.number <= to) <$> readPDF path

readPDF :: FilePath -> IO [PDF.Page]
readPDF path = PDF.pages path >>= either (\why -> ioError (userError (path <> " can't be read: " <> Text.unpack why))) pure

-- | At most so many frames of a video or an animated picture, of the whole or from one second to another, each a picture under its time: the first, the last, and between them more where more moves. Fewer are larger.
frames :: Int -> Maybe (Seconds, Seconds) -> FilePath -> IO Rich
frames most stretch path = concatMap still <$> framesIn most stretch path

still :: (Seconds, Part) -> Rich
still (time, picture) = [Text (clock time), picture]

-- | The frames of a video from one second to another, at most so many, and what is said meanwhile, in the order in which one sees and hears them.
watch :: Int -> (Seconds, Seconds) -> FilePath -> IO Rich
watch most stretch path = do
    seen <- framesIn most (Just stretch) path
    streams <- streamsOf path
    said <- if "Audio:" `Text.isInfixOf` streams then saidIn 0 (Just stretch) path else pure []
    pure (concatMap snd (sortOn fst ([(time, still (time, picture)) | (time, picture) <- seen] <> [(piece.from, [Text (spoken piece)]) | piece <- said])))

-- | Frames under their times.
framesIn :: Int -> Maybe (Seconds, Seconds) -> FilePath -> IO [(Seconds, Part)]
framesIn most stretch path = withSystemTempDirectory "frames" \scratch -> do
    shown <- ffmpeg scratch (input <> ["-map", "0:v:0", "-vf", "scale=" <> show across <> ":" <> show down <> ":flags=area,format=gray,showinfo", "-fps_mode", "passthrough", "-f", "rawvideo", scratch </> "small"])
    small <- ByteString.readFile (scratch </> "small")
    let every = maybe id during stretch (zip3 [0 :: Int ..] (timesIn shown) (chunks small))
        chosen = map (every !!) (whereItMoves most [frame | (_, _, frame) <- every])
    if null chosen
        then ioError (userError (path <> " has no frame there"))
        else do
            let isChosen = intercalate "+" ["eq(n," <> show number <> ")" | (number, _, _) <- chosen]
            _ <- ffmpeg scratch (input <> ["-map", "0:v:0", "-vf", "select='" <> isChosen <> "',scale='min(min(iw*sar,1500),min(1500*dar,sqrt(" <> show (3_000_000 `div` length chosen) <> "*dar)))':'ow/dar'", "-fps_mode", "passthrough", "-q:v", "3", scratch </> "%d.jpg"])
            traverse (read' scratch) (zip [1 :: Int ..] chosen)
  where
    input = ["-protocol_whitelist", "file", "-format_whitelist", "mov,mp4,m4a,3gp,3g2,mj2,matroska,webm,avi,gif,webp,apng", "-i", path]
    read' scratch (index, (_, time, _)) = do
        content <- ByteString.readFile (scratch </> show index <> ".jpg")
        pure (time, File{mediaType = "image/jpeg", content})
    -- the first is the one that is still seen as the stretch begins
    during (from, to) all' = takeWhile (\(_, time, _) -> time <= to) (drop (length (takeWhile (\(_, time, _) -> time <= from) (drop 1 all'))) all')

-- | The part of a picture, or of an SVG drawn, that begins so far across and down and is so wide and high, each as a share of the whole, as large as it is useful.
zoom :: (Double, Double, Double, Double) -> FilePath -> IO Rich
zoom (x, y, width, height) path = withSystemTempDirectory "zoom" \scratch -> do
    bytes <- ByteString.readFile path
    source <- case kindOf bytes of
        Vector -> do
            let drawn = scratch </> "drawn.png"
            _ <- running scratch "resvg" ["--background", "white", "--width", show (min 12_000 (ceiling (1500 / max 0.01 width) :: Int)), path, drawn]
            pure drawn
        Still _ -> pure path
        _ -> ioError (userError (path <> " isn't a picture: a video has frames"))
    let part = scratch </> "part.png"
        share value = showFFloat (Just 5) value ""
    _ <- ffmpeg scratch ["-i", source, "-frames:v", "1", "-vf", "crop='max(1,iw*" <> share width <> ")':'max(1,ih*" <> share height <> ")':'iw*" <> share x <> "':'ih*" <> share y <> "',scale='if(gte(iw,ih),clip(iw,700,1500),-1)':'if(gte(iw,ih),-1,clip(ih,700,1500))'", part]
    content <- ByteString.readFile part
    pure [File{mediaType = "image/png", content}]

-- | The sound of a file, or of a video, from one second to another, drawn: time goes to the right and pitch up, and what is louder is brighter.
spectrogram :: (Seconds, Seconds) -> FilePath -> IO Rich
spectrogram (from, to) path = withSystemTempDirectory "spectrogram" \scratch -> do
    let drawn = scratch </> "drawn.png"
        second time = showFFloat (Just 3) time ""
    _ <- ffmpeg scratch (soundOf path <> ["-lavfi", "atrim=" <> second from <> ":" <> second to <> ",asetpts=PTS-STARTPTS,showspectrumpic=s=1200x600:mode=combined:scale=log", drawn])
    content <- ByteString.readFile drawn
    pure [Text ("from " <> Text.pack (second from) <> " s, which is 0 in the picture"), File{mediaType = "image/png", content}]

-- | What is said in a sound or a video, by whom and when.
transcribe :: FilePath -> IO Text
transcribe path = do
    said <- saidIn 30 Nothing path
    pure (if null said then "Nobody speaks in it." else Text.intercalate "\n" (map spoken said))

spoken :: Stretch -> Text
spoken piece = clock piece.from <> " to " <> clock piece.to <> ", " <> piece.what

clock :: Seconds -> Text
clock time = Text.pack (showFFloat (Just 2) time " s")

-- | Who says what, in all of it or from one second to another, in pieces that end with a sentence once they are so long. @MERKAVAH_HEARING@ names the directory of transcribe.cpp and its models.
saidIn :: Seconds -> Maybe (Seconds, Seconds) -> FilePath -> IO [Stretch]
saidIn long stretch path = do
    hearing <- getEnv "MERKAVAH_HEARING"
    withSystemTempDirectory "transcribe" \scratch -> do
        let sound = scratch </> "sound.wav"
            opening = scratch </> "opening.wav"
            second time = showFFloat (Just 3) time ""
            start = maybe 0 fst stretch
            hear model options heard = fst <$> running scratch (hearing </> "transcribe-cli") (["-q", "-m", hearing </> model <> ".gguf", "--backend", "cpu", "--threads", "6"] <> options <> [heard])
        _ <- ffmpeg scratch (soundOf path <> foldMap (\(from, to) -> ["-ss", second from, "-to", second to]) stretch <> ["-ar", "16000", "-ac", "1", sound])
        -- in pieces, or an hour of sound takes a gigabyte
        turns <- stretches "speaker segments:" <$> hear "voices" ["--stream-chunk-ms", "30000"] sound
        -- the models for words find some in noise too
        if null turns
            then pure []
            else do
                let begins = minimum (map (.from) turns)
                _ <- ffmpeg scratch ["-ss", second begins, "-i", sound, "-t", "30", opening]
                (model, doubt) <- wordsFor . languages <$> hear "languages" [] opening
                said <- conversation long turns . stretches "words:" <$> hear model ["--timestamps", "word"] sound
                let doubts = [Stretch begins (maximum (map (.to) said)) what | not (null said), Just what <- [doubt]]
                pure [Stretch (start + piece.from) (start + piece.to) piece.what | piece <- doubts <> said]

-- | How likely a sound is in each language.
languages :: Text -> [(Text, Double)]
languages printed = [(code, likely) | line <- Text.lines printed, ["candidate:", _, code, _, p, _] <- [Text.words line], Just likely <- [readMaybe (Text.unpack (Text.drop 2 p))]]

-- | The model for the likeliest language that one of them knows, and a warning if it is surely another. Parakeet never says a thing over and over, as Cohere sometimes does.
wordsFor :: [(Text, Double)] -> (FilePath, Maybe Text)
wordsFor likely = (if best `elem` cohere then "cohere" else "parakeet", doubt =<< listToMaybe likely)
  where
    best = maybe "en" fst (find ((`elem` parakeet <> cohere) . fst) likely)
    parakeet = Text.words "bg cs da de el en es et fi fr hr hu it lt lv mt nl pl pt ro ru sk sl sv uk"
    cohere = Text.words "ar ja ko vi zh"
    doubt (language, p)
        | p > 0.9 && language `notElem` parakeet <> cohere = Just ("It sounds like the language " <> language <> ", which isn't known here: the words are likely wrong.")
        | otherwise = Nothing

-- | From when to when a voice speaks, or something is said.
data Stretch = Stretch {from, to :: Seconds, what :: Text}
    deriving (Eq, Show)

-- | The lines @[   0.32 ->    0.58] And@ that transcribe-cli prints under a heading.
stretches :: Text -> Text -> [Stretch]
stretches heading = mapMaybe stretch . takeWhile ("  [" `Text.isPrefixOf`) . drop 1 . dropWhile (not . (heading `Text.isPrefixOf`)) . Text.lines
  where
    stretch line = case Text.words (Text.drop 3 times) of
        [from, "->", to] -> Stretch <$> seconds from <*> seconds to <*> pure (Text.drop 2 what)
        _ -> Nothing
      where
        (times, what) = Text.breakOn "]" line
    seconds = readMaybe . Text.unpack

-- | Who says what, by the turns of the voices and the words. A voice has a new piece after another's, after a pause, and after a sentence when it has gone on for so long.
conversation :: Seconds -> [Stretch] -> [Stretch] -> [Stretch]
conversation long turns said = [line{what = "voice " <> Text.drop 1 speaker <> ": " <> line.what} | (speaker, line) <- reverse (foldl' add [] (zip (speakers turns said) said))]
  where
    add ((speaker, line) : earlier) (voice, word)
        | speaker == voice && word.from - line.to <= 2 && (line.to - line.from < long || not (endsSentence line)) = (speaker, line{to = word.to, what = line.what <> " " <> word.what}) : earlier
    add earlier next = next : earlier

-- | The voice of each word: the words are as much within the turns of their voices as can be, with few changes of voice. One in a sentence weighs as much as half a second out of turn, since the two models don't agree on when a word ends.
speakers :: [Stretch] -> [Stretch] -> [Text]
speakers turns said = reverse (snd (best (Map.elems (foldl' word (Map.fromList [(turn.what, (0, [])) | turn <- turns]) (zip (Nothing : map Just said) said)))))
  where
    best = maximumBy (comparing fst)
    word paths (before, next) = Map.mapWithKey (\voice _ -> bimap (+ within voice) (voice :) (best [(score - (if other == voice then 0 else change), path) | (other, (score, path)) <- Map.toList paths])) paths
      where
        change = if maybe True endsSentence before then 0.1 else 0.5
        within voice = maximum [min next.to turn.to - max next.from turn.from | turn <- turns, turn.what == voice]

endsSentence :: Stretch -> Bool
endsSentence said = Text.takeEnd 1 said.what `elem` [".", "?", "!"]

soundOf :: FilePath -> [String]
soundOf path = ["-protocol_whitelist", "file", "-format_whitelist", "mov,mp4,m4a,3gp,3g2,mj2,matroska,webm,avi,ogg,mp3,wav,flac,aac", "-i", path, "-vn"]

-- | What ffmpeg says of the streams in a file.
streamsOf :: FilePath -> IO Text
streamsOf path = withSystemTempDirectory "streams" \scratch -> ffmpeg scratch ["-i", path, "-t", "0", "-f", "null", "-"]

-- | One of so many files that are shown together: a picture is smaller the more there are, and of the others there is only the beginning.
thumbnail :: Int -> FilePath -> IO Rich
thumbnail count path = withSystemTempDirectory "thumbnail" \scratch -> do
    kind <- kindOf <$> ByteString.readFile path
    case kind of
        Still _ -> do
            let small = scratch </> "small.jpg"
            _ <- ffmpeg scratch ["-i", path, "-frames:v", "1", "-vf", "scale='min(iw,sqrt(" <> show (3_000_000 `div` max 1 count) <> "*dar))':-1", "-q:v", "3", small]
            content <- ByteString.readFile small
            pure [File{mediaType = "image/jpeg", content}]
        Moving -> take 2 <$> frames 1 Nothing path
        _ -> fromMaybe [Text "It is no text and no picture."] <$> view 2_000 path

-- | Looks once at each file that the texts show and that is more than a picture, and keeps what it saw in the ledger, so that whoever reads them is shown the same ever after. One that can't be looked at says why.
viewed :: Ledger -> [Text] -> IO ()
viewed ledger texts = do
    files <- filesIn ledger texts
    forM_ (Map.toList files.blobs) \(ref, blob) -> case (blob.seen, kindOf blob.content) of
        (Nothing, kind) | kind `elem` [Moving, Sound, Vector, Document] || isWords kind -> do
            found <- lookingAt blob.content (view 8_000)
            forM_ found \rich -> do
                text <- stored ledger rich
                Kushim.transact ledger (Kushim.append Nothing (seenAs Target{ref, part = ""} text))
        _ -> pure ()
  where
    isWords = \case
        Words _ -> True
        _ -> False

-- | Looks once at each part of a file that the texts show, and at each event that is no file, and keeps what it saw in the ledger as 'viewed' does.
looked :: Ledger -> [Text] -> IO ()
looked ledger texts = do
    new <- Kushim.transact ledger (unseen (concatMap targetsIn texts))
    forM_ new \(target, entry) -> do
        text <- case Haskcord.blobIn entry.event of
            Just (_, content) -> lookingAt content (fmap Just . partOf target.part) >>= foldMap (stored ledger)
            Nothing -> pure (inShort target.part entry)
        Kushim.transact ledger (Kushim.append Nothing (seenAs target text))

lookingAt :: ByteString -> (FilePath -> IO (Maybe Rich)) -> IO (Maybe Rich)
lookingAt content look = withSystemTempDirectory "viewed" \scratch -> do
    let path = scratch </> "file"
    ByteString.writeFile path content
    either (\failure -> Just [Text ("It can't be shown: " <> Text.pack (displayException (failure :: IOException)))]) id <$> try (look path)

-- | Makes, once, each picture that the text shows in a width of its own.
narrowed :: Ledger -> Text -> IO ()
narrowed ledger text = do
    files <- filesIn ledger [text]
    forM_ (nub (widthsIn text)) \(ref, width) -> forM_ (Map.lookup ref files.blobs) \blob -> case kindOf blob.content of
        Still _ | width > 0 && Map.notMember width blob.narrow -> copied ledger ref width blob.content
        _ -> pure ()

-- | The files that the texts show, with a copy of each picture that is too large for a request. It is made once, so that every request has the same.
fitted :: Ledger -> [Text] -> IO Files
fitted ledger texts = do
    files <- filesIn ledger texts
    case [(ref, blob.content) | (ref, blob) <- Map.toList files.blobs, isNothing blob.seen, isJust (pictureType blob.content), not (fits blob.content), Map.notMember longest blob.narrow] of
        [] -> pure files
        large -> forM_ large (\(ref, content) -> copied ledger ref longest content) >> filesIn ledger texts

-- | Puts a copy of the picture into the ledger that a request may have, and that is no wider than this. If none can be made, there is none.
copied :: Ledger -> Ref -> Int -> ByteString -> IO ()
copied ledger ref width content = withSystemTempDirectory "copied" \scratch -> do
    let (path, copy) = (scratch </> "file", scratch </> "copy.webp")
    ByteString.writeFile path content
    made <- try (ffmpeg scratch ["-i", path, "-frames:v", "1", "-vf", "scale='min(iw," <> show width <> ")':'min(ih," <> show longest <> ")':force_original_aspect_ratio=decrease:flags=area", "-c:v", "libwebp", "-quality", "85", copy] >> ByteString.readFile copy)
    forM_ (either (\failure -> const Nothing (failure :: IOException)) Just made) (Kushim.transact ledger . Kushim.append Nothing . narrowAs ref width)

-- | The size of the frames in which movement is looked for.
across, down :: Int
across = 96
down = 54

chunks :: ByteString -> [ByteString]
chunks bytes
    | ByteString.length bytes < across * down = []
    | (one, rest) <- ByteString.splitAt (across * down) bytes = one : chunks rest

-- | The time of each frame, from what ffmpeg's @showinfo@ said.
timesIn :: Text -> [Seconds]
timesIn = mapMaybe (\line -> readMaybe . Text.unpack . decimal . Text.takeWhile (/= ' ') . Text.stripStart . Text.drop 9 . snd . Text.breakOn "pts_time:" $ line) . filter ("pts_time:" `Text.isInfixOf`) . Text.lines
  where
    decimal text = fromMaybe text (if "." `Text.isInfixOf` text then Nothing else Just (text <> ".0"))
