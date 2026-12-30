-- | An agent's Haskell session over a hundred steps, and then, by another run of this, as it was after the first ten: @rewind-test make LEDGER@, and @rewind-test look LEDGER@. @rewind-test travel LEDGER@ goes to the machine @barn@ and back, by the @ssh@ on the path.
module Main (main) where

import Control.Concurrent.Async (withAsync)
import Control.Monad (forM_, unless)
import Data.Aeson (object, (.=))
import Data.Aeson.Text (encodeToLazyText)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Data.Text.Lazy qualified as Lazy
import Facetious (Address (TCP), identity, identityToText, loadKeyPair, userDirectory)
import Kushim (Entry (..), Ledger, Mark)
import Kushim qualified
import Merkavah.Agent (Agent (..), onBranch)
import Merkavah.Discord qualified as Discord
import Merkavah.Event (known, newEvent, result, told)
import Merkavah.Event qualified as Event
import Merkavah.Inference (Call (..), CallID (..), Message (ToolCall))
import Merkavah.Replumb qualified as Replumb
import Merkavah.Moment (now)
import Merkavah.Run (fork, openTo, withOwnLedger)
import Merkavah.Tool (Answer (..), Calls (..), Tool (..))
import System.Directory (getHomeDirectory)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>))
import System.Posix.Unistd (SystemID (nodeName), getSystemID)

main :: IO ()
main =
    getArgs >>= \case
        ["make", path] -> withOwnLedger path \ledger -> do
            running ledger "main" \run -> forM_ steps \step -> run step >>= holds False []
            changing ledger
        ["look", path] -> withOwnLedger path look
        ["travel", path] -> withOwnLedger path travel
        _ -> die "usage: rewind-test make|look|travel LEDGER"

steps :: [Text]
steps =
    [ "import Barley\nimport Codec.Serialise (Serialise)\nimport Data.ByteString (ByteString)\nimport Data.IORef\nimport Data.Time (UTCTime (..), fromGregorian)\nimport GHC.Generics (Generic)"
    , "data Jar = Jar {size :: Int, label :: Text} deriving (Show, Generic)\ninstance Serialise Jar"
    , "jar <- pure (Jar 3 \"beer\")\ndata Lid = Lid {turns :: Int} deriving Show\nlids <- pure [Lid 4]"
    , "let f x = x + 1 :: Int\nlet hail = tell me \"main\""
    , "let g y = f (f y)"
    , "field <- pure (Field {width = 2, depth = 5})"
    , "sack <- pure (harvest field)\ntime <- pure (UTCTime (fromGregorian 2026 12 24) 60)\nbytes <- pure (\"barley\" :: ByteString)\nperhaps <- pure (Just 5 :: Maybe Int)"
    , "let yield = weigh . harvest"
    , "let heavy = weigh sack"
    , "count <- newIORef (0 :: Int)\nmyself <- pure me"
    ]
        <> [Text.replace "N" (Text.pack (show step)) "data Jar = Jar {label :: Text, size :: Int} deriving (Show, Generic)\ninstance Serialise Jar\njar <- pure (Jar \"N\" N)\nlet f x = x * N :: Int" | step <- [11 .. 120 :: Int]]

-- | A session whose header was from before the functions took the agent, and is another now.
changing :: Ledger -> IO ()
changing ledger = do
    runningWith "import Merkavah.Here\nimport Merkavah.Memory qualified as Memory" ledger "elder" \run -> do
        run "wrote \"the reed\"\nlet noted = wrote \"the clay\"" >>= holds False []
        run "elem \"the reed\" . map (.text) <$> Memory.search \"reed\"" >>= holds False ["True"]
    running ledger "elder" \run -> do
        run "import Merkavah.Memory.Search qualified as Memory\nMemory.wrote me \"the reed again\"\nnoted" >>= holds False []
        run "filter (`elem` [\"the reed\", \"the clay\", \"the reed again\"]) . map (.text) <$> Memory.latest me \"the\"" >>= holds False ["the clay\nthe reed again\nthe reed"]
        run "codeOf me \"noted\"" >>= holds False ["wrote me"]
        run "wrote \"the reed\"" >>= holds True ["wrote"]

look :: Ledger -> IO ()
look ledger = do
    said <- onBranch ledger "main" (Kushim.query (Kushim.ofKind "told"))
    -- what was said for the eleventh step is the last event before it
    fork ledger "main" (Just (said !! 10).ref) "past" "What did you have?"
    running ledger "past" \run -> do
        run "codeOf me \"weigh sack\"" >>= holds False ["let heavy = weigh sack"]
        -- the earlier call is only in the ledger, and what it uses, which this doesn't mention, is still to be brought back
        run "againIn me \"let\" \"vy = weigh\" \"ps = weigh\"\nheaps" >>= holds False ["10000"]
        run "(g 1, f 1)" >>= holds False ["3\n2"]
        run "jar" >>= holds False ["size = 3", "beer"]
        run "lids" >>= holds False ["turns = 4"]
        run "(sack, time, bytes, perhaps)" >>= holds False ["Sack 10", "2026-12-24 00:01:00", "barley", "Just 5"]
        -- compiled anew, it gives what the library gives by now
        run "heavy" >>= holds False ["10000"]
        run "field" >>= holds True ["field's type has changed since it was saved"]
        run "yield" >>= holds True ["it no longer compiles:", "let yield = weigh . harvest", "harvest is not in scope"]
        -- what the original defined with its `me` has the fork's
        run "hail \"I count the goats.\"\ntell me \"main\" \"And the sheep.\"" >>= holds False []
        run "tell myself \"main\" \"Not I.\"" >>= holds True ["stayed in the session that bound it"]
        run "putStrLn \"rye\"\ntoast <- pure (\"barley bread\" :: Text)\ntoast" >>= holds False ["rye\nbarley bread"]
        run "again me \"oats\" \"goose\"" >>= holds True ["\"oats\" is in it 0 times, so nothing ran:\nputStrLn"]
        run "again me \"t\" \"goose\"" >>= holds True ["times, so nothing ran"]
        run "again me \"barley\" \"goose\"" >>= holds False ["rye\ngoose bread"]
        run "toast" >>= holds False ["goose bread"]
        run "againIn me \"goose bread\" \"goose\" \"duck\"" >>= holds False ["rye\nduck bread"]
        run "again me \"duck\" \"swan\"" >>= holds False ["rye\nswan bread"]
        run "codeOf me \"goose bread\"" >>= holds False ["toast <- pure (\"goose bread\" :: Text)"]
        run "outputOf me \"goose bread\"" >>= holds False ["rye\ngoose bread"]
        run "codeOf me \"goose bread\" >>= runInput . Text.replace \"rye\" \"oats\"" >>= holds False ["oats\ngoose bread"]
        run "codeOf me \"no such words\"" >>= holds True ["no earlier call has \"no such words\""]
        run "readIORef count" >>= holds True ["stayed in the session that bound it: count <- newIORef (0 :: Int)"]
        run "data Press = Press (Int -> Int)\ninstance Show Press where show _ = \"a press\"\npress <- pure (Press id)" >>= holds False ["press can't be saved, and lasts as long as this session's process."]
        run "import Merkavah.Memory.Search qualified as Memory" >>= holds False []
        -- what the agent writes for itself is found again, where a note of the program's would not be
        run "Memory.wrote me \"the reed of Marduk\"\n()" >>= holds False []
        run "fmap (any ((\"the reed of Marduk\" ==) . (.text))) (Memory.search me \"Marduk\")" >>= holds False ["True"]
    running ledger "main" \run -> do
        run "(jar, f 1, g 1)" >>= holds False ["size = 120", "120", "3"]
        run "hail \"Thank you.\"" >>= holds False []
    heard <- onBranch ledger "main" (Kushim.query (Kushim.ofKind "told"))
    let from = [(known "by" entry, entry.event.text) | entry <- heard, entry.event.text `elem` ["I count the goats.", "And the sheep.", "Not I.", "Thank you."]]
    unless (from == [(Just "past", "I count the goats."), (Just "past", "And the sheep."), (Just "main", "Thank you.")]) (die ("said as somebody else: " <> show from))

travel :: Ledger -> IO ()
travel ledger = do
    here <- Text.pack . nodeName <$> getSystemID
    directory <- userDirectory
    keys <- loadKeyPair (directory </> "identity")
    Text.IO.writeFile (directory </> "known") (Text.unwords ["farm", identityToText (identity keys), "127.0.0.1:7399"] <> "\n")
    -- its bot's token goes along
    home <- getHomeDirectory
    Text.IO.writeFile (home </> "token") "nine sacks"
    _ <- Kushim.transact ledger (Kushim.extend "main" (newEvent ".discord-joined" [] (Lazy.toStrict (encodeToLazyText (Discord.account (home </> "token"))))))
    let Agent serving = openTo (TCP "127.0.0.1" "7399") [] "main"
    withAsync (serving ledger) \_ -> runningWith "import Merkavah.Talk\nimport Merkavah.Teleport\nimport System.Environment (getEnv)" ledger "main" \run -> do
        run ("goats <- pure (9 :: Int)\nlet more = (+ goats)\n" <> goTo "barn" <> "\nsheep <- pure (3 :: Int)\ngetEnv \"HOME\"") >>= holds False ["here"]
        run "(more 1, sheep)\nhome <- getEnv \"HOME\"\nhome\nreadFile (home <> \"/token\")" >>= holds False ["10\n3", "there", "nine sacks"]
        run "geese <- pure (2 :: Int)\ntell me \"main\" \"The barn is full.\"" >>= holds False []
        run (goTo here) >>= holds False []
        run "more sheep + geese\ngetEnv \"HOME\"" >>= holds False ["14", "here"]
        run (goTo "barn") >>= holds False []
        run "more geese\ngetEnv \"HOME\"" >>= holds False ["11", "there"]
        run (goTo "nowhere") >>= holds False []
        run "goats" >>= holds True ["nowhere can't be reached, so nothing ran", "No such machine"]
        run "goats\ngetEnv \"HOME\"" >>= holds False ["9", "here"]
    heard <- onBranch ledger "main" (Kushim.query (Kushim.ofKind "told"))
    unless ([known "by" entry | entry <- heard, entry.event.text == "The barn is full."] == [Just "main"]) (die "what was said from the barn didn't arrive")

goTo :: Text -> Text
goTo machine = "teleport me " <> Text.show machine

holds :: Bool -> [Text] -> Answer -> IO ()
holds failing parts Answer{failed, output} =
    unless (failed == failing && all (`Text.isInfixOf` output) parts) (die ("expected " <> show parts <> ", failed: " <> show failing <> "\nbut got: " <> Text.unpack output))

-- | Runs code on the branch, as the calls of an agent's model do.
running :: Ledger -> Mark -> ((Text -> IO Answer) -> IO a) -> IO a
running = runningWith "import Merkavah.Calls\nimport Merkavah.Talk"

runningWith :: Text -> Ledger -> Mark -> ((Text -> IO Answer) -> IO a) -> IO a
runningWith header ledger branch action = do
    Tool{opened} <- Replumb.tool header []
    opened ledger branch \calls -> action \code -> do
        at <- now
        said <- Kushim.transact ledger (Kushim.extend branch (told "the check" at code))
        let arguments = object ["code" .= code]
        ref <- maybe (die "a call is an event") (Kushim.transact ledger . Kushim.extend branch) (Event.output said (ToolCall Call{callID = CallID "", tool = "haskell", arguments}))
        answer <- calls.run ref arguments
        -- what the call changed in the session is in its result
        _ <- Kushim.transact ledger (Kushim.extend branch (result ref "" at False answer.failed answer.fields answer.output))
        answer <$ calls.forget ref ref
