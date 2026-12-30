-- | A conversation of the Antigravity CLI, written whole, which the CLI resumes (@session/load@) as if it had lived it. It holds the history as steps, and the system prompt, which the CLI takes from the conversation's own record of its agent rather than from the agent's file, and with it none of the CLI's own sections of the prompt (about 7 KB of text on workspace, rules and style), so the model is given the client's system prompt and nothing else.
--
-- A conversation is a SQLite file, @HOME\/.gemini\/antigravity-cli\/conversations\/ID.db@, of protobuf messages whose schema isn't published. What is written is what resuming was found to read (merkavah's @Merkavah.Model.Backend.Antigravity.Conversation@ has the findings, by editing the conversations of agy 'decodedVersion' and watching the model's request): the tables and their schema (which is initialised when @user_version@ is 1), a row of @trajectory_meta@, the agent's record, and the steps.
--
-- A step's fields, by number: 1 type (14 the user's input, 15 the model's response, 132 a tool), 4 status (3 done, 7 failed), 5 its metadata (1 the time, 3 its source, and for a tool, 4 the call as the model made it, without which the CLI leaves the call and its result out of the model's request), and its content: 19 the user's text (and 9 in it, once for each file the CLI shows the model: 1 the type, 2 the bytes, 16 the resolution, of which 3 is high; it leaves out a frame rate), 20 the model's text (1), its thoughts (3), the thought signature of the text (14) or a call (7: 1 the id, 2 the name, 3 the arguments, 7 its thought signature), 140 a tool's output (2.1), 31 a failed tool's error (2 and 3).
--
-- The CLI adds a row to @gen_metadata@ for each request of the model's that was answered, before it runs the calls of the answer. Its tokens are at 1.4: 2 the input that wasn't cached, 3 the output with the thoughts, 5 the input read from the cache.
--
-- Meant to be imported qualified, as @Conversation@.
module Relayer.Antigravity.Conversation (
    decodedVersion,
    Row (..),
    write,
    answerAfter,
    Tokens (..),
    tokensAfter,
    userStep,
    shown,
    remove,
) where

import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as Aeson.KeyMap
import Data.ByteArray.Encoding qualified as ByteArray.Encoding
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Data.Time qualified as Time
import Data.Time.Clock.POSIX qualified as Time.POSIX
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID.V4
import Data.Word qualified as Word
import Database.SQLite.Simple qualified as SQLite
import Database.SQLite3 qualified as Direct
import Relayer.Antigravity.Acp qualified as Acp
import Relayer.Antigravity.Protobuf (Field (..))
import Relayer.Antigravity.Protobuf qualified as Protobuf
import Relayer.Antigravity.Transcript qualified as Transcript
import Relayer.Messages qualified as Messages
import Relayer.Session qualified as Session
import System.Directory qualified as Directory
import System.FilePath ((<.>), (</>))
import System.Posix.Files qualified as Files

-- | The version of @agy@ whose conversations this writes.
decodedVersion :: Text
decodedVersion = "1.5.16"

conversationsDirectory :: FilePath -> FilePath
conversationsDirectory home = home </> ".gemini" </> "antigravity-cli" </> "conversations"

conversationPath :: FilePath -> Text -> FilePath
conversationPath home conversationID = conversationsDirectory home </> Text.unpack conversationID <.> "db"

-- | A step as the conversation's file has it.
data Row = Row {stepType :: Int, status :: Int, errorDetails :: Maybe ByteString.ByteString, payload :: ByteString.ByteString}
    deriving (Eq, Show)

instance SQLite.ToRow Row where
    toRow Row{stepType, status, errorDetails, payload} = SQLite.toRow (stepType, status, errorDetails, payload)

instance SQLite.FromRow Row where
    fromRow = Row <$> SQLite.field <*> SQLite.field <*> SQLite.field <*> SQLite.field

-- | Writes a conversation whose agent has the system prompt, for a workspace, in the CLI's home, and gives its id and the index of its last step (-1 if it has none). An answer of the model's comes with the steps that the CLI had for it ('answerAfter'), which are written as they were, or with none, and is then made of the message.
write :: FilePath -> FilePath -> Text -> [(Messages.Message, [Row])] -> IO (Text, Int)
write home workspace systemPrompt history = do
    conversationID <- UUID.toText <$> UUID.V4.nextRandom
    trajectoryID <- UUID.toText <$> UUID.V4.nextRandom
    written <- (`steps` history) <$> Time.getCurrentTime
    let path = conversationPath home conversationID
    Directory.createDirectoryIfMissing True (conversationsDirectory home)
    -- Without a transaction each step is one of its own, which waits some 15 ms for the disk.
    SQLite.withConnection path \connection -> SQLite.withTransaction connection do
        mapM_ (SQLite.execute_ connection) schema
        SQLite.execute_ connection "PRAGMA user_version = 1"
        SQLite.execute connection "insert into trajectory_meta (trajectory_id, cascade_id, trajectory_type, source) values (?, ?, 4, 17)" (trajectoryID, conversationID)
        SQLite.execute connection "insert into trajectory_metadata_blob (id, data) values ('main', ?)" (SQLite.Only (agentRecord conversationID workspace systemPrompt))
        Monad.forM_ (zip [0 :: Int ..] written) \(index, step) ->
            SQLite.execute connection "insert into steps (idx, step_type, status, error_details, step_payload) values (?, ?, ?, ?, ?)" (SQLite.Only index SQLite.:. step)
    Files.setFileMode path (Files.unionFileModes Files.ownerReadMode Files.ownerWriteMode)
    pure (conversationID, length written - 1)

-- | The steps that an answer of the model's added to the conversation after the step with that index, and the index of the last of them: the results of the calls that it follows, the model's steps, and the calls that the CLI ran or failed by itself, up to the first call that waits for its result. Nothing while the CLI hasn't written a step of the model's. The user's message isn't among them.
--
-- The file is the only place where the CLI says a step's thought signatures, and the ids of the calls it hasn't started.
answerAfter :: FilePath -> Text -> Int -> IO (Maybe (Int, [Row]))
answerAfter home conversationID index = do
    added <- readOnly (conversationPath home conversationID) \connection -> do
        SQLite.execute_ connection "PRAGMA busy_timeout = 5000"
        SQLite.query connection "select idx, step_type, status, error_details, step_payload from steps where idx > ? order by idx" (SQLite.Only index)
    let finished = [(place, step) | SQLite.Only place SQLite.:. step <- takeWhile (\(_ SQLite.:. step) -> step.status `elem` [3, 7]) added]
        answer = [step | (_, step) <- finished, step.stepType /= userStepType]
    pure if any ((== modelStep) . (.stepType)) answer then Just (fst (last finished), answer) else Nothing

-- | What a request of the model's used: the input that wasn't read from the cache, the input that was, the output, and the model's own time.
data Tokens = Tokens {input :: Int, cacheRead :: Int, output :: Int, generation :: Session.Generation}
    deriving (Eq, Show)

-- | The tokens of the last request that the conversation records after the one with that index, and its index. Nothing while there is none, or if the model's API didn't say how many they are.
tokensAfter :: FilePath -> Text -> Int -> IO (Maybe (Int, Tokens))
tokensAfter home conversationID index = do
    recorded <- readOnly (conversationPath home conversationID) \connection -> do
        SQLite.execute_ connection "PRAGMA busy_timeout = 5000"
        SQLite.query connection "select idx, data from gen_metadata where idx > ? order by idx desc limit 1" (SQLite.Only index)
    pure case recorded of
        (last', request) : _ | tokens <- tokensOf request, tokens.input + tokens.cacheRead > 0 -> Just (last', tokens)
        _ -> Nothing
  where
    tokensOf request = Tokens{input = counted 2, cacheRead = counted 5, output = counted 3, generation = Session.Generation{firstToken = duration 11, writing = duration 12, thoughts = counted 9}}
      where
        inside number = Protobuf.bytesOf 1 request >>= Protobuf.bytesOf number
        total :: (Num number) => Word.Word64 -> [ByteString.ByteString] -> number
        total number = sum . map fromIntegral . concatMap (Protobuf.varintsOf number)
        counted number = total number (inside 4)
        duration number = total 1 (inside number) + total 2 (inside number) / 1e9

-- A connection that may write moves the log into the file when it is the last to close, even if it only read, and the CLI, when that comes between two of its prompts, now and then writes none of the steps that follow.
readOnly :: FilePath -> (SQLite.Connection -> IO result) -> IO result
readOnly path action =
    Exception.bracket (Direct.open2 (Text.pack path) [Direct.SQLOpenReadOnly] Direct.SQLVFSDefault) Direct.close \handle ->
        IORef.newIORef 0 >>= action . SQLite.Connection handle

-- | Removes a conversation, and what the CLI keeps beside it, once its session is over.
remove :: FilePath -> Text -> IO ()
remove home conversationID = do
    Monad.forM_ ["", "-wal", "-shm"] \suffix -> Directory.removePathForcibly (conversationPath home conversationID <> suffix)
    Directory.removePathForcibly (Transcript.brainDirectory home conversationID)

schema :: [SQLite.Query]
schema =
    [ "CREATE TABLE `trajectory_meta` (`trajectory_id` text,`cascade_id` text,`trajectory_type` integer,`source` integer,PRIMARY KEY (`trajectory_id`))"
    , "CREATE TABLE `steps` (`idx` integer,`step_type` integer NOT NULL DEFAULT 0,`status` integer NOT NULL DEFAULT 0,`has_subtrajectory` numeric NOT NULL DEFAULT false,`metadata` blob,`error_details` blob,`permissions` blob,`task_details` blob,`render_info` blob,`step_payload` blob,`step_format` integer NOT NULL DEFAULT 0,PRIMARY KEY (`idx`))"
    , "CREATE INDEX `idx_steps_status` ON `steps`(`status`)"
    , "CREATE INDEX `idx_steps_step_type` ON `steps`(`step_type`)"
    , "CREATE TABLE `gen_metadata` (`idx` integer,`data` blob,`size` integer NOT NULL DEFAULT 0,PRIMARY KEY (`idx`))"
    , "CREATE TABLE `executor_metadata` (`idx` integer,`data` blob,PRIMARY KEY (`idx`))"
    , "CREATE TABLE `parent_references` (`idx` integer,`data` blob,PRIMARY KEY (`idx`))"
    , "CREATE TABLE `trajectory_metadata_blob` (`id` text DEFAULT \"main\",`data` blob,PRIMARY KEY (`id`))"
    , "CREATE TABLE `battle_mode_infos` (`idx` integer,`data` blob,PRIMARY KEY (`idx`))"
    ]

agentRecord :: Text -> FilePath -> Text -> ByteString.ByteString
agentRecord conversationID workspace systemPrompt =
    Protobuf.encode
        [ Message 4 [Protobuf.text 1 Acp.agentName, Message 7 [promptConfiguration]]
        , Protobuf.text 6 conversationID
        , Protobuf.text 7 workspaceURI
        , Message 10 [promptConfiguration]
        ]
  where
    workspaceURI = "file://" <> Text.pack workspace
    promptConfiguration = Message 18 [Message 1 [Message 2 [Message 1 [Protobuf.text 1 "", Protobuf.text 2 systemPrompt]]]]

data Call = Call {callID :: Text, name :: Text, arguments :: Text}

steps :: Time.UTCTime -> [(Messages.Message, [Row])] -> [Row]
steps time = go Map.empty
  where
    go _ [] = []
    go calls ((Messages.Message{role, content}, kept) : later) = case role of
        Messages.Assistant
            | null kept -> assistantSteps content made <> go (knowing uses made) later
            | otherwise -> kept <> go (knowing uses (lastOf (length uses) (toolCalls kept))) later
        Messages.User ->
            let answers = [(Map.lookup callID calls, toolStep time callID (snd <$> Map.lookup callID calls) output (status == Messages.Failed)) | Messages.ToolResultBlock{callID, output, status} <- content]
                keptResults = concatMap (answeredCalls . snd) (take 1 later)
             in [step | (answered, step) <- List.sortOn (fmap fst . fst) answers, maybe True ((`notElem` keptResults) . (.callID) . snd) answered] <> userSteps content <> go calls later
      where
        uses = [callID | Messages.ToolUseBlock{callID} <- content]
        made = [Call{callID, name = Acp.qualifiedName name, arguments = jsonText input} | Messages.ToolUseBlock{callID, name, input} <- content]
        knowing told originals = Map.union (Map.fromList (zip told (zip [0 :: Int ..] originals))) calls
    -- All the calls of a message are one step: given a step each, agy drops all but the last call and its result.
    assistantSteps content made = case (Text.intercalate "\n\n" [text | Messages.TextBlock text <- content], made) of
        ("", []) -> []
        (text, _) -> [assistantStep time ([Protobuf.text 1 text | not (Text.null text)] <> [Message 7 (callFields call) | call <- made])]
    -- The files are a step of their own, as they are when the CLI is started on them and then given the message.
    userSteps content =
        [filesStep time files | let { files = [(Acp.Image{mimeType = mediaType, base64}, detailed) | Messages.FileBlock{mediaType, base64, detailed} <- content] }, not (null files)] <> case shown content of
            ("", []) -> []
            (text, images) -> [userStep time text images]
    lastOf count list = drop (length list - count) list

-- The request's tools that the model's last step with calls called: a response that ends at calls has the last of them.
toolCalls :: [Row] -> [Call]
toolCalls rows = case [calls | row <- reverse rows, row.stepType == modelStep, let calls = concatMap (map readCall . Protobuf.bytesOf 7) (Protobuf.bytesOf 20 row.payload), not (null calls)] of
    calls : _ -> [call | call <- calls, Just _ <- [Acp.unqualifiedName call.name]]
    [] -> []

answeredCalls :: [Row] -> [Text]
answeredCalls rows = [(readCall call).callID | row <- rows, row.stepType == toolStepType, call <- concatMap (Protobuf.bytesOf 4) (Protobuf.bytesOf 5 row.payload)]

readCall :: ByteString.ByteString -> Call
readCall call = Call{callID = field 1, name = field 2, arguments = field 3}
  where
    field number = Text.Encoding.decodeUtf8Lenient (ByteString.concat (Protobuf.bytesOf number call))

-- | What the model is shown of a user's message: its text, with a note for the images it can't be shown, and the images it can.
shown :: [Messages.Block] -> (Text, [Acp.Image])
shown = shownWith "\n\n"

shownWith :: Text -> [Messages.Block] -> (Text, [Acp.Image])
shownWith separator blocks = (Text.intercalate separator ([text | Messages.TextBlock text <- blocks] <> notes), images)
  where
    sources = [source | Messages.ImageBlock (Aeson.Object source) <- blocks]
    field name source = case Aeson.KeyMap.lookup name source of
        Just (Aeson.String value) -> value
        _ -> ""
    images = [Acp.Image{mimeType = field "media_type" source, base64 = field "data" source} | source <- sources, field "media_type" source `elem` ["image/png", "image/jpeg", "image/webp", "image/gif"]]
    notes = ["[an image that the model can't be shown was left out]" | length images < length sources]

-- | A message of the user's, at the time.
userStep :: Time.UTCTime -> Text -> [Acp.Image] -> Row
userStep time text images = stepRow userStepType 3 [metadata time 4 [], Message 19 (Protobuf.text 2 text : Message 3 [Protobuf.text 1 text] : imageFields 9 images)] Nothing

-- The CLI takes sound, videos and PDFs in no prompt, but sends those of a conversation to the model as it does an image.
filesStep :: Time.UTCTime -> [(Acp.Image, Bool)] -> Row
filesStep time files = stepRow userStepType 3 [metadata time 4 [], Message 19 (concat [mediaFields 9 [Varint 16 3 | detailed] file | (file, detailed) <- files])] Nothing

-- The CLI keeps an image alike in a message and in a tool's result, in a field of another number.
imageFields :: Word.Word64 -> [Acp.Image] -> [Field]
imageFields number = concatMap (mediaFields number [])

mediaFields :: Word.Word64 -> [Field] -> Acp.Image -> [Field]
mediaFields number more image = [Message number ([Protobuf.text 1 image.mimeType, Bytes 2 bytes] <> more) | Right bytes <- [ByteArray.Encoding.convertFromBase ByteArray.Encoding.Base64 (Text.Encoding.encodeUtf8 image.base64)]]

assistantStep :: Time.UTCTime -> [Field] -> Row
assistantStep time content = stepRow modelStep 3 [metadata time 2 [], Message 20 (content <> [Varint 12 2])] Nothing

toolStep :: Time.UTCTime -> Text -> Maybe Call -> [Messages.Block] -> Bool -> Row
toolStep time callID answered output isError
    | isError = stepRow toolStepType 7 [metadata time 2 [call], Message 31 [Protobuf.text 2 text, Protobuf.text 3 text]] (Just (Protobuf.encode [Protobuf.text 2 text, Protobuf.text 3 text]))
    | otherwise = stepRow toolStepType 3 [metadata time 2 [call], Message 140 [Message 2 (Protobuf.text 1 text : imageFields 4 images)]] Nothing
  where
    (text, images) = shownWith "\n" output
    call = Message 4 (callFields (Maybe.fromMaybe Call{callID, name = Acp.qualifiedName "", arguments = "null"} answered))

callFields :: Call -> [Field]
callFields Call{callID, name, arguments} = [Protobuf.text 1 callID, Protobuf.text 2 name, Protobuf.text 3 arguments]

userStepType, modelStep, toolStepType :: Int
userStepType = 14
modelStep = 15
toolStepType = 132

stepRow :: Int -> Int -> [Field] -> Maybe ByteString.ByteString -> Row
stepRow stepType status content errorDetails = Row{stepType, status, errorDetails, payload = Protobuf.encode (Varint 1 (fromIntegral stepType) : Varint 4 (fromIntegral status) : content)}

metadata :: Time.UTCTime -> Word -> [Field] -> Field
metadata time source extra = Message 5 ([Message 1 [Varint 1 (fromIntegral seconds), Varint 2 (floor (fraction * 1e9))], Varint 3 (fromIntegral source)] <> extra)
  where
    (seconds, fraction) = properFraction (Time.POSIX.utcTimeToPOSIXSeconds time) :: (Integer, Time.NominalDiffTime)

jsonText :: Aeson.Value -> Text
jsonText = Text.Encoding.decodeUtf8 . ByteString.Lazy.toStrict . Aeson.encode
