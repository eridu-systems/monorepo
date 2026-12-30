-- | The Antigravity CLI's conversation files.
module ConversationSpec (tests) where

import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Database.SQLite.Simple qualified as SQLite
import Relayer.Antigravity.Conversation (Row (..))
import Relayer.Antigravity.Conversation qualified as Conversation
import System.Directory qualified as Directory
import System.FilePath ((</>))
import System.IO.Temp qualified as Temp
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

-- | The tests.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "conversations"
        [ HUnit.testCase "reading an answer that is still in the file's write-ahead log leaves the file and the log as they are" $ Temp.withSystemTempDirectory "relayer-conversation" \directory -> do
            let (written, left) = (directory </> "written", directory </> "left")
                conversations home = home </> ".gemini" </> "antigravity-cli" </> "conversations"
                step = Row{stepType = 15, status = 3, errorDetails = Nothing, payload = "said"}
            (conversationID, lastStep) <- Conversation.write written directory "be brief" []
            Directory.createDirectoryIfMissing True (conversations left)
            [file] <- Directory.listDirectory (conversations written)
            let files = [file, file <> "-wal"]
                contents = mapM (ByteString.readFile . (conversations left </>)) files
            SQLite.withConnection (conversations written </> file) \connection -> do
                _ <- SQLite.query_ connection "pragma journal_mode = wal" :: IO [SQLite.Only String]
                SQLite.execute connection "insert into steps (idx, step_type, status, error_details, step_payload) values (?, ?, ?, ?, ?)" (SQLite.Only (lastStep + 1) SQLite.:. step)
                forM_ files \name -> Directory.copyFile (conversations written </> name) (conversations left </> name)
            before <- contents
            Conversation.answerAfter left conversationID lastStep >>= (@?= Just (lastStep + 1, [step]))
            contents >>= (@?= before)
        ]
