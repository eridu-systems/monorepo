-- | Tests of bringing an agent of Merkavah 2 over, from a ledger as it kept them.
module ImportSpec (tests) where

import Codec.CBOR.Term (Term (..), encodeTerm)
import Codec.CBOR.Write (toStrictByteString)
import Control.Exception (try)
import Control.Monad (forM_)
import Data.Aeson (Value, object, toJSON, withObject, (.:), (.=))
import Data.Aeson.Text (encodeToLazyText)
import Data.Aeson.Types (parseMaybe)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple qualified as SQLite
import Kushim (Entry (..), Event (..), Ledger, ofKind)
import Kushim qualified
import Merkavah.Event (Covered (..), Folded (..), foldedIn, known)
import Merkavah.Import (UnknownLedger (..), importAgent)
import Merkavah.Inference (Call (..), Endpoint (..), Key (NoKey), Kind (Messages), Message (..), Result (..), inWords)
import Merkavah.Memory.Folding qualified as Folding
import Merkavah.Model (model)
import Merkavah.View (messages)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "import"
        [ testCase "an agent's events come over whole and in order, and its folds with what they cover" $ withAgent \directory ledger -> do
            said directory [1 .. 6]
            folded directory
            importAgent directory ledger "main" >>= (@?= (6, 3))
            entries <- onMain ledger (Kushim.query (ofKind "message"))
            mapMaybe (known ".number") entries @?= map Text.show [1 .. 6 :: Int]
            map (.parent) entries @?= Nothing : map (Just . (.ref)) (init entries)
            let second = entries !! 1
            (second.event.kind, known ".was" second, second.event.text) @?= ("message", Just "ref", "note 2[image]")
            folds <- mapMaybe foldedIn <$> onMain ledger (Kushim.query (ofKind "folded"))
            map (.text) folds @?= ["one to three", "four and five", "all"]
            let refs = map (.ref) entries
            [(first, end) | Folded{covers = Events{first, last = end}} <- folds] @?= [(head' refs, refs !! 2), (refs !! 3, refs !! 4)]
            [children | Folded{covers = Folds children} <- folds] @?= [(head' folds).ref :| [(folds !! 1).ref]]
        , testCase "it goes on where it was, and adds nothing twice" $ withAgent \directory ledger -> do
            said directory [1 .. 600]
            folded directory
            importAgent directory ledger "main" >>= (@?= (600, 3))
            importAgent directory ledger "main" >>= (@?= (0, 0))
            said directory [601, 602]
            importAgent directory ledger "main" >>= (@?= (2, 0))
            numbers <- mapMaybe (known ".number") <$> onMain ledger (Kushim.query (ofKind "message"))
            numbers @?= map Text.show [1 .. 602 :: Int]
        , testCase "it remembers what it read and said, and its calls as calls" $ withAgent \directory ledger -> do
            let discord speaker lead = object ["source" .= ("#general" :: Text), "speaker" .= (speaker :: Text), "lead" .= (lead :: Text)]
                called name code = object ["call" .= object ["callID" .= (name :: Text), "tool" .= ("haskell" :: Text), "arguments" .= object ["code" .= (code :: Text)]]]
                answered name output = object ["result" .= object ["tag" .= ("Succeeded" :: Text), "callID" .= (name :: Text), "output" .= (output :: Text)]]
            wrote
                directory
                [ ("Merkavah.Discord.Heard<Merkavah.Discord.CreatedMessage>", "Drop", "#general inanna: the gate is open", discord "inanna" "#general inanna")
                , ("Merkavah.Discord.Heard<Merkavah.Discord.CreatedMessage>", "Drop", "#general enki: nobody read this", discord "enki" "#general enki")
                , ("Merkavah.Model.Event.ToolCall", "Drop", "", called "call-1" "count")
                , ("Merkavah.Message.Event.Received", "Wake", "enlil: hurry", object ["sender" .= ("enlil" :: Text)])
                , ("Merkavah.Model.Event.ToolResult", "Drop", "", answered "call-1" (Text.replicate 2001 "x"))
                , ("Merkavah.Model.Event.ToolCall", "Drop", "", called "call-2" "look")
                , ("Merkavah.Model.Event.ToolResult", "Drop", "", answered "call-2" "nine sacks")
                , ("Merkavah.Model.Event.Said", "Drop", "Done.", object [])
                , ("Merkavah.Model.Event.ToolCall", "Drop", "", called "call-1" "count again")
                ]
            SQLite.withConnection (directory </> "ledger.db") (`SQLite.execute_` "INSERT INTO ledger_deliveries VALUES (1, 4)")
            _ <- importAgent directory ledger "main"
            shown <- onMain ledger (messages mempty 0 <$> Folding.past (model Endpoint{url = "", key = NoKey, kind = Messages} "any") [])
            [Text.unwords (dropWhile (\field -> any (`Text.isPrefixOf` field) ["date=", "at="]) (Text.words (says message))) | message <- shown]
                @?= [ "discord by=inanna in=#general the gate is open"
                    , "count"
                    , "message by=enlil hurry"
                    , Text.replicate 2001 "x"
                    , "look"
                    , "nine sacks"
                    , "Done."
                    , "count again"
                    , "Merkavah 2 has no answer to this. It may have done some or all of its work."
                    ]
            let calls = [callID | ToolCall Call{callID} <- shown]
            [callID | ToolResult Result{callID} <- shown] @?= calls
            Set.size (Set.fromList calls) @?= 3
        , testCase "a ledger of another version is refused" $ withAgent \directory ledger -> do
            SQLite.withConnection (directory </> "ledger.db") (`SQLite.execute_` "PRAGMA user_version = 12")
            try (importAgent directory ledger "main") >>= (@?= Left (UnknownLedger 12))
        ]
  where
    onMain :: Ledger -> Kushim.Transaction Kushim.RO a -> IO a
    onMain ledger asked = Kushim.transact ledger (Kushim.lookup "main" >>= mapM_ Kushim.at >> asked)
    head' = \case
        first : _ -> first
        [] -> error "nothing came over"
    -- without the time of an event, which differs from run to run
    says = \case
        User rich -> case Text.lines (inWords rich) of
            header : rest -> Text.unlines (Text.unwords [part | part <- Text.words header, not (any (`Text.isPrefixOf` part) ["date=", "at="])] : map (Text.drop 2) rest)
            [] -> ""
        Assistant rich -> inWords rich
        ToolCall Call{arguments} -> foldMap id (parseMaybe (withObject "arguments" (.: "code")) arguments)
        ToolResult Result{output} -> inWords output
        _ -> "something else"

-- | An agent's directory as Merkavah 2 left it, with nothing in it yet, and a new ledger.
withAgent :: (FilePath -> Ledger -> IO a) -> IO a
withAgent use = withSystemTempDirectory "merkavah" \directory -> do
    SQLite.withConnection (directory </> "ledger.db") \connection -> do
        SQLite.execute_ connection "CREATE TABLE ledger_events (id INTEGER PRIMARY KEY AUTOINCREMENT, time INTEGER NOT NULL, ref TEXT NOT NULL, kind TEXT NOT NULL, handling TEXT NOT NULL, notice INTEGER NOT NULL, body TEXT NOT NULL, payload TEXT NOT NULL)"
        SQLite.execute_ connection "CREATE TABLE ledger_deliveries (delivered INTEGER PRIMARY KEY, delivery INTEGER NOT NULL)"
        SQLite.execute_ connection "PRAGMA user_version = 13"
    Kushim.withLedger (directory </> "kushim.db") (use directory)

-- | Events by their kind, handling, text and payload.
wrote :: FilePath -> [(Text, Text, Text, Value)] -> IO ()
wrote directory events = SQLite.withConnection (directory </> "ledger.db") \connection -> forM_ events \(kind, handling, text, payload) ->
    SQLite.execute
        connection
        "INSERT INTO ledger_events (time, ref, kind, handling, notice, body, payload) VALUES (1766600000000000, 'ref', ?, ?, 0, ?, ?)"
        (kind, handling, encodeToLazyText (toJSON [object ["tag" .= ("PlainText" :: Text), "contents" .= text]]), encodeToLazyText payload)

said :: FilePath -> [Int64] -> IO ()
said directory numbers = SQLite.withConnection (directory </> "ledger.db") \connection -> forM_ numbers \number ->
    SQLite.execute
        connection
        "INSERT INTO ledger_events VALUES (?, ?, 'ref', 'Merkavah.Message.Event.Received', 'Wake', 0, ?, ?)"
        (number, 1_766_600_000_000_000 + number, json (toJSON [object ["tag" .= ("PlainText" :: Text), "contents" .= ("note " <> show number)], object ["tag" .= ("Image" :: Text)]]), json (object ["number" .= number]))
  where
    json = encodeToLazyText

folded :: FilePath -> IO ()
folded directory = SQLite.withConnection (directory </> "state.db") \connection -> do
    SQLite.execute_ connection "CREATE TABLE state_log (id INTEGER PRIMARY KEY, time INTEGER NOT NULL, key TEXT NOT NULL, value BLOB NOT NULL)"
    SQLite.execute connection "INSERT INTO state_log (time, key, value) VALUES (0, 'memory/folds', ?)" (SQLite.Only (toStrictByteString (encodeTerm table)))
  where
    -- As the instances that GHC derives write it: a constructor's number, and then its fields.
    table = TList [TInt 0, TInt 4, TMap [(TInt 1, fold 1 1 1 3 (Just 3) "one to three"), (TInt 2, fold 2 1 4 5 (Just 3) "four and five"), (TInt 3, fold 3 2 1 5 Nothing "all")]]
    fold number level first end parent text = TList [TInt 0, TInt number, TInt level, TInt first, TInt end, TList (maybe [] (pure . TInt) parent), TString text, TList [TInt 0, TList [TInt 0, TInt 7, TString "a model", TString "a prompt"]]]
