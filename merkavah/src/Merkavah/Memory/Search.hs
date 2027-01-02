-- | Looks things up in the agent's own past, by their words: what was said, read and done on its branch, and its memories.
--
-- The index is a file in the user's cache, one for a branch and its forks. Each search first takes in what came since the last one, so nothing keeps it up, and it can be deleted at any time.
--
-- Meant to be imported qualified, as @Memory@.
module Merkavah.Memory.Search (search, latest, around, wrote, Hit (..), Around (..)) where

import Codec.Serialise (Serialise)
import Control.Applicative ((<|>))
import Control.Monad (foldM, forM, forM_, join, unless, void, when)
import Data.Aeson (ToJSON (..), decodeStrictText)
import Data.Aeson.Text (encodeToLazyText)
import Data.Char (isAlphaNum, isSpace)
import Data.Int (Int64)
import Data.List (intersperse)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Database.SQLite.Simple (Only (..))
import Database.SQLite.Simple qualified as SQLite
import GHC.Generics (Generic)
import Kushim (Entry (..), Ledger, Mark (..), Mode (..), Ref (..), Transaction)
import Kushim qualified
import Merkavah.Event (known, newEvent)
import Merkavah.Me (Me, asMe)
import Merkavah.Memory.Passage
import Merkavah.Moment (Moment, instant)
import Merkavah.View qualified as View
import System.Directory (XdgDirectory (XdgCache), createDirectoryIfMissing, getXdgDirectory)
import System.FilePath ((<.>), (</>))

-- | An event or a memory that was found. The excerpt has the words that matched between « and », and @text@ is all of it.
data Hit = Hit {name, header, excerpt, text :: Text}
    deriving (Eq, Show, Generic, Serialise)

-- | An event, those before and after it, and the others that have its name.
data Around = Around {before :: [Hit], event :: Hit, after :: [Hit], namesakes :: [Hit]}
    deriving (Eq, Show, Generic, Serialise)

-- | Finds what was said and done before, as it was: the ten that fit best. A fold keeps what was settled and loses the talk about it, so search before you design, explain or ask what may have been talked about. All the words have to be there; @"a phrase"@, @tari*@ and @OR@ work, and all else is text: @rye-tariff@ is a word. What an event's first line says counts too, such as its name, its day and who said it: @Memory.search me "by=enki tariff 2026-12"@.
search :: Me -> Text -> IO [Hit]
search me query = asMe me \ledger branch -> concat <$> withIndex ledger branch (found query ("CASE WHEN " <> working <> " THEN words.rank * 0.85 ELSE words.rank END"))

-- | The agent's own working: the calls it made, what they answered, and its thoughts. A search is for what was said more often than for the working that surrounded it, and the working is the greater part of a ledger, so it is ranked as though it fitted a little less well. Anything else, a message or a memory or an alarm, is left as it is.
--
-- The weight is small on purpose: it moves up what somebody said, and changes almost nothing for a word that lives in the working alone, such as the name of a program only ever run.
working :: SQLite.Query
working = "(" <> mconcat (intersperse " OR " ["words.header GLOB '" <> kind <> " *'" | kind <- ["call", "result", "called", "answered", "thought"]]) <> ")"

-- | The ten newest that fit, newest first.
latest :: Me -> Text -> IO [Hit]
latest me query = asMe me \ledger branch -> concat <$> withIndex ledger branch (found query "at DESC, id DESC")

-- | The event of this name, whole, with the five before and after it in short. Where several have the name it is the newest, and the others are listed after it with their longer names.
around :: Me -> Text -> IO Around
around me name = asMe me \ledger branch -> aroundIn ledger branch name >>= maybe (ioError (userError ("nothing here has the name " <> Text.unpack name))) pure

-- | Writes something down that you want to come back to, which 'search' finds.
wrote :: Me -> Text -> IO ()
wrote me text = asMe me \ledger branch -> void (Kushim.transact ledger (Kushim.extend branch (newEvent "wrote" [] text)))

-- | Two names are the same if the one goes on where the other ends: @lusab@ and @lusab-dofip@. The name whole comes before one that only goes on from it, and then the newest: a name from Merkavah 2 is whole and five letters, and would otherwise lose to any later event whose own name begins with the same five.
aroundIn :: Ledger -> Mark -> Text -> IO (Maybe Around)
aroundIn ledger branch name =
    join <$> withIndex ledger branch \index -> do
        -- shortest first is the name whole before ones that go on from it, which is all the condition lets through
        named <- places index "names JOIN passages USING (id)" "(names.name = ? OR names.name > ? AND names.name < ?)" (map SQLite.SQLText [own, own <> "-", own <> "."]) "length(names.name), at DESC, id DESC"
        case named of
            [] -> pure Nothing
            place : others -> do
                before <- places index "passages" "id < ?" [SQLite.SQLInteger place] "id DESC LIMIT 5"
                after <- places index "passages" "id > ?" [SQLite.SQLInteger place] "id LIMIT 5"
                let begun = hitOf index "text" "words.rowid = ?" . Only
                Just <$> (Around <$> mapM begun (reverse before) <*> begun place <*> mapM begun after <*> mapM begun others)
  where
    own = Text.strip name

found :: Text -> SQLite.Query -> Index -> IO [Hit]
found query order index = case matching query of
    Nothing -> pure []
    Just match -> do
        first <- places index "words JOIN passages ON id = words.rowid" "words MATCH ?" [SQLite.SQLText match] (order <> " LIMIT 40")
        take 10 . distinct <$> mapM (\place -> (place,) <$> hitOf index "snippet(words, 1, '«', '»', '…', 40)" "words MATCH ? AND words.rowid = ?" (match, place)) first

-- | The hits in their order, leaving out one that is a near-copy of another: of two, the older stays, since the later is a retelling of it, and an older one that comes late takes the place of the first of them and carries the rest of them out with it. A memory and the memory that covers it are near-copies, as are a message and a memory that quotes it.
--
-- Two are near-copies when they share more than half of the shorter one's runs of eight words, taking only the letters and digits of each word. Sharing a sentence, as memories do that carry the same open question forward, is far below that.
distinct :: [(Int64, Hit)] -> [Hit]
distinct = map (\(_, _, hit) -> hit) . foldl' keep []
  where
    keep kept (place, hit) =
        let mine = runs hit.text
            isNear (_, theirs, _) = near mine theirs
         in if any (\entry@(there, _, _) -> isNear entry && there < place) kept
                then kept
                else case break isNear kept of
                    (_, []) -> kept <> [(place, mine, hit)]
                    (earlier, _ : rest) -> earlier <> ((place, mine, hit) : filter (not . isNear) rest)
    near mine theirs = 2 * Set.size (Set.intersection mine theirs) > min (Set.size mine) (Set.size theirs)
    runs text = Set.fromList (eights (map numberOf (Text.words (Text.toLower text))))
    -- only the letters and digits of a word, since a tool's answer holds a message with its quotes escaped, and three such words in forty break most of the runs
    numberOf = Text.foldl' (\soFar character -> if isAlphaNum character then soFar * 31 + fromEnum character else soFar) 7
    eights numbers = case splitAt 8 numbers of
        (eight, _) | length eight < 8 -> []
        (eight, _) -> foldl' (\soFar number -> soFar * 31 + number) 7 eight : eights (drop 1 numbers)

-- | The passages of the branch from the tables that meet the condition, in the order.
places :: Index -> SQLite.Query -> SQLite.Query -> [SQLite.SQLData] -> SQLite.Query -> IO [Int64]
places index tables condition values order =
    map fromOnly <$> SQLite.query index.connection ("SELECT id FROM " <> tables <> " WHERE " <> condition <> " AND (" <> mconcat (intersperse " OR " ("branch = ? AND id <= ?" <$ index.stretches)) <> ") ORDER BY " <> order) (values <> concat [[SQLite.SQLText branch, SQLite.SQLInteger end] | (branch, end) <- index.stretches])

-- | The one passage that meets the condition.
hitOf :: (SQLite.ToRow values) => Index -> SQLite.Query -> SQLite.Query -> values -> IO Hit
hitOf index excerpt condition values =
    SQLite.query index.connection ("SELECT name, header, " <> excerpt <> ", text FROM words JOIN passages ON id = words.rowid WHERE " <> condition) values >>= \case
        [(name, header, start, text)] -> pure Hit{name, header, excerpt = short start, text}
        _ -> ioError (userError "the index of the memory is broken: delete ~/.cache/merkavah/search")
  where
    short start = let (shown, rest) = Text.splitAt 400 (Text.unwords (Text.words start)) in if Text.null rest then shown else shown <> "…"

-- | A query in the syntax of FTS5, if it has a word: all the words of it, or of one side of an @OR@. One such as @by=enki@ is looked for in headers alone. What isn't a phrase in quotes, a @*@ at the end of a word or an @OR@ is text.
matching :: Text -> Maybe Text
matching query = case filter (not . null) (alternatives (pieces query)) of
    [] -> Nothing
    sides -> Just (Text.intercalate " OR " ["(" <> Text.unwords side <> ")" | side <- sides])
  where
    alternatives words' = case break (== "OR") words' of
        (side, []) -> [mapMaybe quoted side]
        (side, _ : others) -> mapMaybe quoted side : alternatives others
    pieces text = case Text.uncons (Text.stripStart text) of
        Nothing -> []
        Just ('"', rest) ->
            let (phrase, after) = Text.breakOn "\"" rest
                (stars, others) = Text.span (== '*') (Text.drop 1 after)
             in ("\"" <> phrase <> stars) : pieces others
        Just _ -> let (piece, others) = Text.break (\character -> isSpace character || character == '"') (Text.stripStart text) in piece : pieces others
    quoted piece
        | Text.any isAlphaNum piece = Just (place piece <> "\"" <> Text.filter (/= '"') (Text.dropWhileEnd (== '*') piece) <> "\"" <> if "*" `Text.isSuffixOf` piece then "*" else "")
        | otherwise = Nothing
    place piece = if any (`Text.isPrefixOf` piece) ["by=", "in=", "at=", "tool="] then "header : " else ""

-- | An open index, and what of it is on a branch: the passages of each of these branches up to the last that counts.
data Index = Index {connection :: SQLite.Connection, stretches :: [(Text, Int64)]}

-- | Opens the index of the branch, if there is anything on it, up to date. Its file is known by the first event, which the forks have too.
--
-- A ledger that knows the branch is quiet when there is nothing on it yet, as a new agent's is before it has said anything: its program has left a mark of its own there and no more. One that has never heard of the branch complains instead, since otherwise the answer is empty and reads as a past with nothing in it.
withIndex :: Ledger -> Mark -> (Index -> IO a) -> IO (Maybe a)
withIndex ledger branch use =
    Kushim.transact ledger ((,,) <$> lineage branch <*> Kushim.query (Kushim.oldest 1 mempty) <*> Kushim.marks) >>= \case
        ([], _ : _, marks) | not (any (knows branch) (Map.keys marks)) -> ioError (userError (Text.unpack ("this ledger has never heard of " <> branch.name <> ", and so has nothing to look in; it has " <> Text.intercalate ", " [name | Mark{name} <- Map.keys marks])))
        (branches@(_ : _), Entry{ref = Ref hash} : _, _) -> do
            directory <- (</> "search") <$> getXdgDirectory XdgCache "merkavah"
            createDirectoryIfMissing True directory
            SQLite.withConnection (directory </> Text.unpack (Text.take 16 hash) <.> "db") \connection -> do
                -- as long as another may take to make it
                SQLite.execute_ connection "PRAGMA busy_timeout = 300000"
                _ <- SQLite.query_ connection "PRAGMA journal_mode = WAL" :: IO [Only Text]
                SQLite.execute_ connection "PRAGMA synchronous = NORMAL"
                prepare connection
                stretches <- forM branches \stretch -> takeIn ledger connection stretch >> (stretch.branch,) <$> placeOf ledger connection stretch
                Just <$> use Index{connection, stretches}
        _ -> pure Nothing

-- | Whether the mark is the branch or something the branch keeps for itself, such as where its program last started.
knows :: Mark -> Mark -> Bool
knows branch mark = mark == branch || Text.isPrefixOf (branch.name <> "/") mark.name

-- | What a branch has of its own, after the event that it was forked from, up to another.
data Stretch = Stretch {branch :: Text, start :: Maybe Ref, end :: Ref}

-- | What the branch's past is made of, oldest first. Later queries see the oldest stretch.
lineage :: Mark -> Transaction RO [Stretch]
lineage branch = Kushim.lookup branch >>= maybe (pure []) (back branch.name)
  where
    back name end = do
        Kushim.at end
        start <- Kushim.query (Kushim.newest 1 (Kushim.ofKind ".began"))
        case start of
            [entry@Entry{parent = Just from}] | Just original <- known "original" entry -> (<> [Stretch{branch = name, start = Just from, end}]) <$> back original from
            _ -> pure [Stretch{branch = name, start = Nothing, end}]

-- | The last passage of the stretch.
placeOf :: Ledger -> SQLite.Connection -> Stretch -> IO Int64
placeOf ledger connection Stretch{branch, start, end} = go 1
  where
    go size = do
        entries <- Kushim.transact ledger (Kushim.at end >> Kushim.query (Kushim.newest size (foldMap Kushim.since start <> speaking)))
        there <- concat <$> forM entries \Entry{ref = Ref hash} -> SQLite.query connection "SELECT id FROM passages WHERE branch = ? AND ref = ?" (branch, hash)
        case map fromOnly there of
            [] | length entries == size -> go (size * 10)
            taken -> pure (maximum (0 : taken))

-- | Makes the tables, anew if an earlier version of this made them.
--
-- @passages@ is in the order of each branch, and @reached@ has the last event of each branch that was taken in, and when that was.
prepare :: SQLite.Connection -> IO ()
prepare index = SQLite.withImmediateTransaction index do
    versions <- SQLite.query_ index "PRAGMA user_version"
    when (versions /= [Only version]) do
        forM_ ["passages", "names", "words", "searching", "reached"] \table -> SQLite.execute_ index ("DROP TABLE IF EXISTS " <> table)
        -- version 4 drops searching: everyone's index is made anew, or what was once left out stays left out
        SQLite.execute_ index "CREATE TABLE passages (id INTEGER PRIMARY KEY, branch TEXT NOT NULL, at INTEGER NOT NULL, ref TEXT NOT NULL, name TEXT NOT NULL, UNIQUE (ref, branch)) STRICT"
        SQLite.execute_ index "CREATE TABLE names (name TEXT NOT NULL, id INTEGER NOT NULL, PRIMARY KEY (name, id)) STRICT, WITHOUT ROWID"
        SQLite.execute_ index "CREATE VIRTUAL TABLE words USING fts5 (header, text, tokenize = 'porter unicode61 remove_diacritics 2')"
        SQLite.execute_ index "CREATE TABLE reached (branch TEXT PRIMARY KEY, ref TEXT NOT NULL, at TEXT NOT NULL) STRICT, WITHOUT ROWID"
        SQLite.execute_ index "PRAGMA user_version = 4"
  where
    version = 4 :: Int

-- | Adds what the branch has in the stretch, after the last event that the index has of it.
takeIn :: Ledger -> SQLite.Connection -> Stretch -> IO ()
takeIn ledger index stretch@Stretch{branch, start, end} = do
    more <- SQLite.withImmediateTransaction index do
        reached <- listToMaybe <$> SQLite.query index "SELECT ref, at FROM reached WHERE branch = ?" (Only branch)
        entries <- Kushim.transact ledger (Kushim.at end >> Kushim.query (Kushim.oldest 500 (foldMap Kushim.since ((Ref . fst <$> reached) <|> start) <> speaking)))
        at <- foldM (add index branch) (reached >>= decodeStrictText . snd) entries
        forM_ (listToMaybe (reverse entries)) \Entry{ref = Ref hash} -> SQLite.execute index "INSERT OR REPLACE INTO reached VALUES (?, ?, ?)" (branch, hash, encodeToLazyText (toJSON at))
        pure (not (null entries))
    when more (takeIn ledger index stretch)

-- | Adds the event's passage, and gives when it happened: an event that doesn't say so has the time of the one before it.
--
-- A search and its answer are taken in like anything else. What a search answers is copies, which lose to what they copied.
add :: SQLite.Connection -> Text -> Maybe Moment -> Entry -> IO (Maybe Moment)
add index branch earlier entry = do
    forM_ (passageOf entry) \passage -> do
        let text = passage.text
        unless (Text.null (Text.strip text)) do
            SQLite.execute index "INSERT INTO passages (branch, at, ref, name) VALUES (?, ?, ?, ?)" (branch, maybe 0 micros at, hash, passage.name)
            place <- SQLite.lastInsertRowId index
            SQLite.execute index "INSERT INTO words (rowid, header, text) VALUES (?, ?, ?)" (place, View.header [passage.what, passage.name] passage.about, text)
            forM_ (passage.name : maybe [] pure passage.before) \name -> SQLite.execute index "INSERT OR IGNORE INTO names VALUES (?, ?)" (name, place)
    pure at
  where
    Ref hash = entry.ref
    at = momentOf entry <|> earlier
    micros moment = floor (utcTimeToPOSIXSeconds (instant moment) * 1_000_000) :: Int64
