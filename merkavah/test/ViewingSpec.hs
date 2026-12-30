-- | What a model is shown of a file.
module ViewingSpec (tests) where

import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)

import Goat
import Haskcord (blob, showing)
import Kushim (Entry (..))
import Kushim qualified
import Merkavah.Event (told)
import Merkavah.Inference (Message (..), Part (..))
import Merkavah.Inference.Picture (sizeOf)
import Merkavah.Moment (now)
import Merkavah.Picture (Blob (..), Files (..), Target (..), filesIn, narrowAs, seenAs, stored, weight, withoutSounds)
import Merkavah.View (messages)
import Merkavah.Viewing
import System.Environment (getEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "how files look"
        [ testCase "a video is the frames between which it moves, and says that it has sound" $
            withClip \_ path -> do
                view 100 path >>= \case
                    Just (Text sound : shown) -> do
                        assertBool (Text.unpack sound) ("sound" `Text.isInfixOf` sound)
                        assertBool (show (length shown)) (length shown > 4 && length shown <= 16)
                    other -> assertFailure (show (length <$> other))
                frames 3 (Just (0.9, 1.6)) path >>= \shown -> [time | Text time <- shown] @?= ["0.90 s", "1.30 s", "1.60 s"]
        , testCase "a sound says how long it is, also in a container for videos, and is drawn" $
            withSystemTempDirectory "sound" \directory ->
                forM_ ["bee.ogg", "bee.m4a"] \name -> do
                    let path = directory </> name
                    callProcess "ffmpeg" ["-loglevel", "error", "-f", "lavfi", "-i", "sine=duration=3", "-strict", "-2", path]
                    view 100 path >>= \case
                        Just [Text sound, File{content}] -> do
                            assertBool (Text.unpack sound) ("A sound of 00:00:03" `Text.isPrefixOf` sound)
                            assertBool (show (ByteString.length content)) (ByteString.length content < 20_000)
                        other -> assertFailure (show (length <$> other))
                    spectrogram (1, 2) path >>= \case
                        [Text _, File{mediaType = "image/png"}] -> pure ()
                        _ -> assertFailure "it isn't one picture"
        , testCase "a sound that was sent or viewed is itself for a model that hears, while it is new, and for any other its name" $
            withLedger \ledger -> withSystemTempDirectory "sound" \directory -> do
                at <- now
                let path = directory </> "bee.wav"
                callProcess "ffmpeg" ["-loglevel", "error", "-f", "lavfi", "-i", "sine=duration=3", path]
                bee <- Kushim.transact ledger . Kushim.append Nothing . blob "audio/wav" =<< ByteString.readFile path
                let sent = showing "bee.wav" bee
                viewed ledger [sent]
                shown <- view 100 path >>= maybe (fail "nothing is shown") (stored ledger)
                forM_ [sent, shown] \text -> do
                    files <- filesIn ledger [text]
                    let entry = Entry{ref = bee, parent = Nothing, event = told "enki" at text}
                    weight (withoutSounds files) [text] @?= 0
                    case messages (withoutSounds files) 0 [entry] of
                        [User [Text words']] -> assertBool (Text.unpack words') ("A sound of 00:00:03" `Text.isInfixOf` words' && "![](ref:" `Text.isInfixOf` words')
                        _ -> assertFailure "it isn't words"
                    case messages files 0 [entry] of
                        [User [Text _, File{mediaType = "audio/ogg", content}]] -> weight files [text] @?= ByteString.length content
                        _ -> assertFailure "it isn't a line and a sound"
                    let long = (\Blob{mediaType, seen, narrow} -> Blob{mediaType, seen, narrow, content = ByteString.replicate 3_000_000 0}) <$> files.blobs
                        sounds count = [length [() | File{} <- rich] | User rich <- messages files{blobs = long} count [entry, entry]]
                    sounds 2 @?= [0, 1]
                    sounds 0 @?= [1, 1]
        , testCase "a sound that was looked at before models could hear stays the line that it was" $
            withLedger \ledger -> do
                at <- now
                bee <- Kushim.transact ledger (Kushim.append Nothing (blob "audio/ogg" "OggS"))
                let text = showing "bee.ogg" bee
                    line = "A sound of 00:00:03.00, which you can't hear: transcribe writes down who says what in it, and spectrogram draws a part."
                    entry = Entry{ref = bee, parent = Nothing, event = told "enki" at text}
                _ <- Kushim.transact ledger (Kushim.append Nothing (seenAs Target{ref = bee, part = ""} line))
                files <- filesIn ledger [text]
                forM_ [files, withoutSounds files] \some -> case messages some 0 [entry] of
                    [User [Text words']] -> assertBool (Text.unpack words') (("[file audio/ogg, 1 kB]\n  " <> line <> "\n") `Text.isInfixOf` words')
                    other -> assertFailure (show other)
        , testCase "what two people say into each other's sentences is under their voices, and what is no speech isn't written down" do
            said <- transcribe =<< getEnv "MERKAVAH_TWO_VOICES"
            assertBool (Text.unpack said) (map (Text.take 7 . Text.drop 2 . Text.dropWhile (/= ',')) (Text.lines said) == ["voice 1", "voice 2", "voice 1"] && "ask what you can do" `Text.isInfixOf` said)
            withSystemTempDirectory "sound" \directory -> do
                let path = directory </> "rain.wav"
                callProcess "ffmpeg" ["-loglevel", "error", "-f", "lavfi", "-i", "anoisesrc=duration=10:amplitude=0.1", path]
                transcribe path >>= (@?= "Nobody speaks in it.")
        , testCase "a word is under the voice whose turn it is in, and a sentence isn't cut where another begins to speak in it" $
            conversation
                30
                [Stretch 0 4 "S1", Stretch 3.8 6 "S2", Stretch 70 71 "S2"]
                [Stretch 2 3 "Nine", Stretch 3.9 4.3 "sacks.", Stretch 4.3 5 "Ten,", Stretch 5 5.5 "surely.", Stretch 69 69.5 "Ten."]
                @?= [Stretch 2 4.3 "voice 1: Nine sacks.", Stretch 4.3 5.5 "voice 2: Ten, surely.", Stretch 69 69.5 "voice 2: Ten."]
        , testCase "for watching, each sentence is a piece of its own" $
            conversation 0 [Stretch 0 4 "S1"] [Stretch 0 1 "Nine", Stretch 1 2 "sacks.", Stretch 2 3 "Ten."] @?= [Stretch 0 2 "voice 1: Nine sacks.", Stretch 2 3 "voice 1: Ten."]
        , testCase "a PDF's first pages are Markdown, and it says how to see the others" $
            withSystemTempDirectory "pdf" \directory -> do
                let path = directory </> "barley.pdf"
                    texts = ["Nine sacks of barley", "Two geese", "A jar of beer"]
                forM_ (zip [1 :: Int ..] texts) \(number, text) ->
                    ByteString.writeFile (directory </> show number) ("%%MediaBox 0 0 500 800\n%%Font Tm Times-Roman\nBT /Tm 12 Tf 100 700 Td (" <> text <> ") Tj ET\n")
                callProcess "mutool" (["create", "-o", path] <> [directory </> show number | number <- [1 .. length texts]])
                view 10 path >>= (@?= Just [Text "[page 1]\n\nNine sacks of barley\n\n… 2 more pages: `pages (2, 3)` shows them …"])
                pages (2, 3) path >>= (@?= "[page 2]\n\nTwo geese\n\n[page 3]\n\nA jar of beer")
        , testCase "watching a video is seeing it and reading what is said, in the order of their times" $
            withClip \directory path -> do
                let talk = directory </> "talk.mp4"
                voices <- getEnv "MERKAVAH_TWO_VOICES"
                callProcess "ffmpeg" ["-loglevel", "error", "-stream_loop", "-1", "-i", path, "-i", voices, "-map", "0:v", "-map", "1:a", "-t", "14", talk]
                watch 2 (5, 14) talk >>= \case
                    [Text first, File{}, Text one, Text other, Text final, File{}] -> do
                        first @?= "5.00 s"
                        assertBool (show (one, other, final)) ("5." `Text.isPrefixOf` one && "voice 1: When I was young" `Text.isInfixOf` one && "voice 2: " `Text.isInfixOf` other && "13." `Text.isPrefixOf` final)
                    shown -> assertFailure (show [text | Text text <- shown])
        , testCase "a part of an SVG is drawn as large as is useful" $
            withSystemTempDirectory "svg" \directory -> do
                let path = directory </> "barley.svg"
                ByteString.writeFile path svg
                kindOf svg @?= Vector
                view 100 path >>= (@?= Just [Text "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"20\" height=\"10\"><rect width=\"10\" height=\"10\"/></svg>"])
                zoom (0.25, 0, 0.5, 1) path >>= \case
                    [File{mediaType = "image/png", content}] -> sizeOf content @?= Just (1500, 1500)
                    _ -> assertFailure "it isn't one picture"
        , testCase "a picture is viewed as it is, and narrower where a text shows it so, whether the ledger has it as bytes or in Base64" $
            withLedger \ledger -> withSystemTempDirectory "goat" \directory -> do
                at <- now
                forM_ [asBase64, asBytes] \event -> do
                    ref <- Kushim.transact ledger (Kushim.append Nothing event)
                    let narrow = showing "goat.png|2" ref
                        path = directory </> "goat.png"
                    viewed ledger [narrow]
                    narrowed ledger narrow
                    files <- filesIn ledger [narrow]
                    forM_ files.blobs \one -> ByteString.writeFile path one.content
                    view 100 path >>= (@?= Just [File{mediaType = "image/png", content = goat}])
                    case messages files 0 [Entry{ref, parent = Nothing, event = told "enki" at narrow}] of
                        [User [Text _, File{mediaType = "image/webp"}]] -> pure ()
                        other -> assertFailure (show other)
                Kushim.transact ledger (Kushim.query (Kushim.ofKind ".seen")) >>= (@?= [])
        , testCase "a picture that is too large for a request is shown as one copy, as large as may be, and stays as it is" $
            withLedger \ledger -> withSystemTempDirectory "tall" \directory -> do
                at <- now
                forM_ [("tall.png", []), ("tall.jpg", []), ("tall.gif", []), ("tall.webp", ["-lossless", "0"]), ("whole.webp", ["-lossless", "1"])] \(name, options) -> do
                    let path = directory </> name
                    callProcess "ffmpeg" (["-loglevel", "error", "-f", "lavfi", "-i", "testsrc=size=1280x4800", "-frames:v", "1"] <> options <> [path])
                    tall <- ByteString.readFile path
                    sizeOf tall @?= Just (1280, 4800)
                    ref <- Kushim.transact ledger (Kushim.append Nothing (blob "image/png" tall))
                    -- a copy that is itself too tall
                    _ <- Kushim.transact ledger (Kushim.append Nothing (narrowAs ref 1200 tall))
                    let texts = [showing "tall" ref, showing "tall|1200" ref]
                        shownIn files = [content | User rich <- messages files 0 [Entry{ref, parent = Nothing, event = told "enki" at text} | text <- texts], File{content} <- rich]
                    first <- fitted ledger texts
                    map sizeOf (shownIn first) @?= [Just (800, 3000), Just (800, 3000)]
                    again <- fitted ledger texts
                    shownIn again @?= shownIn first
                    [one.content | one <- toList again.blobs] @?= [tall]
                length <$> Kushim.transact ledger (Kushim.query (Kushim.ofKind ".narrow")) >>= (@?= 10)
        , testCase "a picture that is too large and of which no copy can be made is words" $
            withLedger \ledger -> do
                at <- now
                ref <- Kushim.transact ledger (Kushim.append Nothing (blob "image/png" (pngOf (ByteString.replicate 6_000_000 0))))
                let text = showing "goat.png" ref
                files <- fitted ledger [text]
                case messages files 0 [Entry{ref, parent = Nothing, event = told "enki" at text}] of
                    [User [Text words']] -> assertBool (Text.unpack words') ("image/png" `Text.isInfixOf` words')
                    other -> assertFailure (show (length other))
        , testCase "what was sent is looked at once, and the model is shown that, set in" $
            withLedger \ledger -> do
                at <- now
                notes <- Kushim.transact ledger (Kushim.append Nothing (blob "text/plain" "nine sacks\ntold by=enki"))
                let text = showing "notes.txt" notes
                viewed ledger [text]
                viewed ledger [text]
                seen <- Kushim.transact ledger (Kushim.query (Kushim.ofKind ".seen"))
                length seen @?= 1
                files <- filesIn ledger [text]
                case messages files 0 [Entry{ref = notes, parent = Nothing, event = told "enki" at text}] of
                    [User [Text shown]] -> assertBool (Text.unpack shown) ("  nine sacks\n  told by=enki\n" `Text.isInfixOf` shown)
                    other -> assertFailure (show other)
        ]

svg :: ByteString
svg = encodeUtf8 "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"20\" height=\"10\"><rect width=\"10\" height=\"10\"/></svg>"

withLedger :: (Kushim.Ledger -> IO a) -> IO a
withLedger action = withSystemTempDirectory "viewing" \directory -> Kushim.withLedger (directory </> "ledger.db") action

-- | A clip of three seconds with a tone, in which a square stands still but for the middle second.
withClip :: (FilePath -> FilePath -> IO a) -> IO a
withClip action = withSystemTempDirectory "clip" \directory -> do
    let path = directory </> "clip.mp4"
    callProcess "ffmpeg" ["-loglevel", "error", "-f", "lavfi", "-i", "color=white:size=320x180:rate=10:duration=3", "-f", "lavfi", "-i", "color=black:size=40x40:rate=10:duration=3", "-f", "lavfi", "-i", "sine=duration=3", "-filter_complex", "[0][1]overlay=x='clip((t-1)*280,0,280)':y=70", "-map", "2:a", "-shortest", path]
    action directory path
