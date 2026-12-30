-- | Tests of bodies that are bytes, and that one that is a text has the ref and the encoding that it had before there were bytes.
module BodySpec (tests, fileTests) where

import Codec.Serialise (deserialise, serialise)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Database.SQLite.Simple qualified as SQLite
import Kushim (Body (..), Entry (..), Event (..), Ref (..), Where (..), withLedger, written)
import Kushim qualified
import Support hiding (withTestLedger)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: Opening -> TestTree
tests withTestLedger =
    testGroup
        "bodies"
        [ testCase "a text has the ref that it always had" $ withTestLedger \ledger -> do
            first <- transact ledger (Kushim.append Nothing barley)
            first @?= Ref "49096990678808696599f62ca3e04125c7cc9990623f499a0efab2f676b4270d"
            transact ledger (Kushim.append (Just first) barley) >>= (@?= Ref "3f433264641bd0195716a0eca78186669adc7896439926b2ecde6af2588dcf1b")
        , testCase "bytes come back as they are, from another ledger too, and are one event however often they come" $ withTestLedger \board -> withTestLedger \own -> do
            ref <- transact board (Kushim.append Nothing picture)
            transact board (Kushim.append Nothing picture) >>= (@?= ref)
            entry <- transact board (Kushim.get ref)
            entry.event @?= picture
            transact own (Kushim.include entry >> Kushim.query (Kushim.ofKind "file")) >>= (@?= [entry])
        , testCase "bytes aren't the event that the same text is, and link to nothing" $ withTestLedger \ledger -> do
            target <- transact ledger (Kushim.append Nothing (note ""))
            [bytes, text, empty, none] <- mapM (transact ledger . Kushim.append Nothing . Event "file" mempty) [Bytes "nine sacks", "nine sacks", Bytes "", ""]
            assertBool "two are one" (bytes /= text && empty /= none)
            _ <- transact ledger (Kushim.append Nothing (Event "file" mempty (Bytes (Lazy.toStrict (serialise (written target))))))
            transact ledger (Kushim.query (Kushim.links "body" target)) >>= (@?= [])
        , testCase "a condition sees a text in place of bytes" $ withTestLedger \ledger -> do
            ref <- transact ledger (Kushim.append Nothing picture)
            transact ledger (Kushim.query (Where "body = '(bytes)'" [])) >>= (@?= [ref]) . map (\entry -> entry.ref)
        ]

fileTests :: TestTree
fileTests =
    testGroup
        "bodies in a file and on the wire"
        [ testCase "a text is encoded as it always was" do
            serialise barley @?= Lazy.fromStrict wire
            deserialise (Lazy.fromStrict wire) @?= barley
            deserialise (serialise picture) @?= picture
        , testCase "a ledger from before there were bytes takes them, and an older program reads a text in their place" $ withFile \path -> do
            withLedger path \_ -> pure ()
            SQLite.withConnection path (`SQLite.execute_` "DROP TABLE kushim_bytes")
            withLedger path \ledger -> do
                ref <- transact ledger (Kushim.append Nothing picture)
                transact ledger (Kushim.get ref) >>= (@?= picture) . (.event)
            SQLite.withConnection path \connection -> do
                SQLite.query_ connection "PRAGMA user_version" >>= (@?= [SQLite.Only (4 :: Int)])
                SQLite.query_ connection "SELECT kind, body FROM kushim_events" >>= (@?= [("file", "(bytes)") :: (Text, Text)])
        ]

barley, picture :: Event
barley = Event{kind = "said", header = Map.fromList [("by", "Kushim"), ("at", "19:29")], body = "29,086 measures of barley, 37 months. \74156\74438"}
picture = Event{kind = "file", header = Map.singleton "type" "image/png", body = Bytes "\x89PNG\r\n\x1a\n\0\xff"}

-- | @barley@ as a program from before there were bytes sends it.
wire :: ByteString
wire = "\x84\0\x64said\xa2\x62\&at\x65\&19:29\x62\&by\x66Kushim\x78\x2e\&29,086 measures of barley, 37 months. \xf0\x92\x86\xac\xf0\x92\x8b\x86"
