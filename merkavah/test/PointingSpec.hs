-- | What the refs and marks in a message show to who hears it.
module PointingSpec (tests) where

import Control.Concurrent.Async (withAsync)
import Control.Exception (IOException, displayException, try)
import Control.Monad (guard, void)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Haskcord (blob, inWords)
import Kushim (Entry (..), Ledger, Ref (..), ofKind)
import Kushim qualified
import Merkavah
import Merkavah.Agent (awaitOn, onBranch)
import Merkavah.Channel.Internal qualified as Channel
import Merkavah.Event (told)
import Merkavah.Fragment
import Merkavah.Inference (Message (..), Part (..), Rich)
import Merkavah.Moment (now)
import Merkavah.Picture (filesIn, naming)
import Merkavah.Pointing (pointed)
import Merkavah.Run (tell)
import Merkavah.View (messages)
import Merkavah.Viewing (looked)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "what a message points at"
        [ testCase "a part is written as in Media Fragments and text fragments" do
            map fragmentIn ["t=10,20", "t=npt:1:23.5", "t=,2", "t=20,10", "xywh=percent:50,0,50,50", "xywh=160,120,320,240", "xywh=1,1,0,0", "page=2"]
                @?= [Just (During 10 (Just 20)), Just (During 83.5 Nothing), Just (During 0 (Just 2)), Nothing, Just (Area Percent (50, 0, 50, 50)), Just (Area Pixels (160, 120, 320, 240)), Nothing, Nothing]
            let found part text = case fragmentIn (":~:text=" <> part) of
                    Just (Quoted quote) -> quoted quote text
                    _ -> Nothing
                barley = "Nine sacks of barley,\nthen nine sacks of wool."
            map (`found` barley) ["nine sacks", "nine%20sacks", "then-,nine sacks", "sacks,wool", "nine sacks,-of wool", "ten sacks"]
                @?= [Just "Nine sacks", Just "Nine sacks", Just "nine sacks", Just "sacks of barley, then nine sacks of wool", Just "nine sacks", Nothing]
        , testCase "a part of a picture is cut out, by shares or pixels, and one outside of it says so" $ withLedger \ledger -> do
            field <- file ledger "field.png" ["-f", "lavfi", "-i", "color=white:size=200x100", "-frames:v", "1"] "image/png"
            let at part = told' ledger ("![a goat](" <> Kushim.written field <> part <> ")")
            at "#xywh=percent:50,0,50,50" >>= \case
                [Text line, File{mediaType, content}] -> do
                    assertBool (Text.unpack line) (("![a goat](" <> short field <> "#xywh=percent:50,0,50,50)") `Text.isInfixOf` line)
                    -- packed, and less than the whole of it enlarged
                    assertBool (show mediaType) (mediaType `elem` ["image/webp", "image/png"] && not (ByteString.null content))
                other -> assertFailure (show other)
            length . filter isFile <$> at "#xywh=100,50,400,400" >>= (@?= 1)
            at "#xywh=percent:100,0,10,10" >>= says "outside of the picture"
            at "#t=1,2" >>= says "no such part"
            at "" >>= \rich -> length (filter isFile rich) @?= 1
        , testCase "a stretch of a sound is heard, and of a video seen" $ withLedger \ledger -> do
            bee <- file ledger "bee.ogg" ["-f", "lavfi", "-i", "sine=duration=6"] "audio/ogg"
            clip <- file ledger "clip.mp4" ["-f", "lavfi", "-i", "testsrc=duration=4:size=160x90:rate=5"] "video/mp4"
            let at ref part = told' ledger ("![](" <> Kushim.written ref <> part <> ")")
            at bee "#t=1,2.5" >>= \case
                [Text line, File{mediaType = "audio/ogg"}] -> assertBool (Text.unpack line) ("From 1.00 s to 2.50 s of a sound of 00:00:06" `Text.isInfixOf` line)
                other -> assertFailure (show other)
            at bee "#t=7,8" >>= says "only 6.0"
            seen <- at clip "#t=1,2"
            let line = Text.concat [text | Text text <- seen]
            assertBool (Text.unpack line) ("1.00 s" `Text.isInfixOf` line && not ("0.00 s\n" `Text.isPrefixOf` line) && not ("3.00 s" `Text.isInfixOf` line) && any isFile seen)
        , testCase "words of an event are shown by whom, words of a file too, and what isn't there says so" $ withLedger \ledger -> do
            at <- now
            count <- Kushim.transact ledger (Kushim.append Nothing (told "Ada" at "We have nine sacks, and a goat."))
            notes <- Kushim.transact ledger (Kushim.append Nothing (blob "text/plain" "barley: nine sacks\nwool: two"))
            let hears = told' ledger
            hears ("![](" <> short count <> "#:~:text=nine sacks)") >>= \case
                [Text text] -> assertBool (Text.unpack text) ("#:~:text=nine sacks)\n  told by=Ada" `Text.isInfixOf` text && "\n  nine sacks\n" `Text.isInfixOf` text && not ("goat" `Text.isInfixOf` text))
                other -> assertFailure (show other)
            hears ("![](" <> short count <> ")") >>= says "\n  We have nine sacks, and a goat."
            hears ("![](" <> short notes <> "#:~:text=wool,two)") >>= says "\n  wool: two"
            hears ("![](" <> short count <> "#:~:text=ten sacks)") >>= says "these words aren't in it"
            hears "![](ref:00000000#t=1,2) and on" >>= says "[no such event] and on"
            hears "![](mark:tasks)" >>= says "[no such mark]"
            hears "`![](mark:tasks)`" >>= says "- `![](mark:tasks)`\n"
            hears ("the plain " <> Kushim.written count) >>= says ("the plain " <> Kushim.written count)
            inWords ("![it](" <> Kushim.written count <> "#:~:text=nine sacks)") @?= "![it]"
        , testCase "who writes a ref or a mark that is nowhere is told which, and nothing is said" $
            withLedger \ledger -> withLedger \board -> do
                at <- now
                own <- Kushim.transact ledger (Kushim.append Nothing (told "Ada" at "Nine sacks."))
                theirs <- Kushim.transact board (Kushim.append Nothing (told "Enki" at "Ten sacks."))
                Kushim.transact ledger (Kushim.append Nothing (told "Ada" at "The goats.") >>= Kushim.mark "goats")
                let failing action = try action >>= either (\failure -> pure (displayException (failure :: IOException))) (\_ -> assertFailure "it doesn't fail")
                    post text = void (naming ledger text >>= \whole -> Channel.post board ledger (Channel.said "nammu" Nothing at whole) (Kushim.extend "general"))
                    saidIn one mark = length <$> onBranch one mark (Kushim.query mempty)
                failing (post "![](ref:00000000#t=1,2) and ![](mark:goats)") >>= (@?= "user error (there is no ref:00000000#t=1,2 and no mark:goats)")
                saidIn board "general" >>= (@?= 0)
                post ("![](" <> short own <> ") ![](" <> short theirs <> ") `![](ref:00000000)`")
                saidIn board "general" >>= (@?= 1)
                failing (tell ledger "enki" "nammu" ("![](mark:goats) ![](" <> short theirs <> ")")) >>= (@?= "user error (there is no " <> Text.unpack (short theirs) <> ")")
                saidIn ledger "enki" >>= (@?= 0)
        , testCase "on a board a mark is the board's, as it is when it is heard, and what one points at from one's own ledger comes along" $
            withLedger \ledger -> withLedger \board -> withLedger \adas -> do
                at <- now
                let agent = Channel.copying board (Channel.ledgerOf "board") (20 * 60) (Channel.mentions "Nammu") "nammu"
                    task text = Kushim.transact board (Kushim.append Nothing (told "Ada" at text) >>= Kushim.mark "tasks")
                field <- file adas "field.png" ["-f", "lavfi", "-i", "color=white:size=200x100", "-frames:v", "1"] "image/png"
                own <- Kushim.transact adas (Kushim.append Nothing (told "Enki" at "The goat ate two sacks."))
                task "Nammu counts barley."
                let Agent start = agent
                    hearing count = timeout 20_000_000 (awaitOn ledger "nammu" (guard . (>= count) . length <$> Kushim.query (ofKind "heard"))) >>= maybe (assertFailure "it isn't heard") (void . pure)
                    say text = naming adas text >>= \whole -> void (Channel.post board adas (Channel.said "Ada" Nothing at whole) (Kushim.extend "general"))
                say "The barley came in."
                withAsync (start ledger) \_ -> do
                    _ <- timeout 20_000_000 (Kushim.transact ledger (Kushim.lookup "nammu/hears/board" >>= maybe Kushim.retry pure))
                    say ("@Nammu, ![who's on what](mark:tasks), ![this](" <> short field <> "#xywh=percent:0,0,50,50) and ![that](" <> short own <> "#:~:text=two sacks)")
                    hearing 2
                    task "Nammu feeds the goats."
                heard <- onBranch ledger "nammu" (Kushim.query (ofKind "heard"))
                shown <- shownOf ledger (drop 1 heard)
                mapM_ (`says` shown) ["Nammu counts barley.", "told by=Enki", "\n  two sacks\n"]
                length (filter isFile shown) @?= 1
                -- the picture is there whole, once
                files <- Kushim.transact ledger (Kushim.query (Kushim.field "type" "image/png" <> ofKind ".blob"))
                map (.ref) files @?= [field]
        ]

-- | What an agent is shown of the text, told on this ledger.
told' :: Ledger -> Text -> IO Rich
told' ledger text = do
    at <- now
    ref <- Kushim.transact ledger (pointed text >>= Kushim.append Nothing . told "enki" at)
    entry <- Kushim.transact ledger (Kushim.get ref)
    shownOf ledger [entry]

shownOf :: Ledger -> [Entry] -> IO Rich
shownOf ledger entries = do
    let texts = map (.event.text) entries
    looked ledger texts
    files <- filesIn ledger texts
    pure (concat [rich | User rich <- messages files 0 entries])

says :: Text -> Rich -> IO ()
says words' rich = assertBool (Text.unpack text) (words' `Text.isInfixOf` text)
  where
    text = Text.concat [part | Text part <- rich]

isFile :: Part -> Bool
isFile = \case
    File{} -> True
    Text _ -> False

short :: Ref -> Text
short (Ref hash) = "ref:" <> Text.take 8 hash

-- | A file that ffmpeg makes, in the ledger.
file :: Ledger -> FilePath -> [String] -> Text -> IO Ref
file ledger name arguments mediaType = withSystemTempDirectory "made" \directory -> do
    let path = directory </> name
    callProcess "ffmpeg" (["-loglevel", "error"] <> arguments <> [path])
    ByteString.readFile path >>= Kushim.transact ledger . Kushim.append Nothing . blob mediaType

withLedger :: (Ledger -> IO a) -> IO a
withLedger action = withSystemTempDirectory "pointing" \directory -> Kushim.withLedger (directory </> "ledger.db") action
