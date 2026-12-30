-- | The tool by which an agent acts: a Haskell session that lasts, through restarts of the agent too.
--
-- Meant to be imported qualified, as @Replumb@.
module Merkavah.Replumb (tool, sourceOf) where

import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (IOException, finally, try)
import Control.Monad (unless, void, when, zipWithM, (<=<))
import Data.Aeson ((.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Text (encodeToLazyText)
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteArray.Encoding qualified as Encoding
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Monoid (First (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO.Utf8 qualified as Text.IO
import Data.Text.Lazy qualified as Lazy
import Facetious (Address (UnixSocket), ConnectionFailure, KeyPair, connect, dial, identity, identityToText, loadKeyPair, userDirectory)
import Kushim (Entry (..), Ledger, Mark (..), Ref (..), ofKind)
import Kushim qualified
import Merkavah.Agent (onBranch)
import Merkavah.Inference (Part (..), Rich)
import Merkavah.Inference qualified as Inference
import Merkavah.Picture (stored)
import Merkavah.Replumb.Kept (Kept (..))
import Merkavah.Replumb.Kept qualified as Kept
import Merkavah.Run (ledgerPath, ownBranch)
import Merkavah.Tool (Answer (..), Calls (..), Tool (..))
import Merkavah.Word (word)
import Replumb.Client (Change (..), Code (..), Content (..), Definition (..), Display (..), Session (..), Snapshot (..), Statement (..), finished, hashOf, hashToText, isNothingNew, plain, valuesIn)
import Replumb.Client qualified as Replumb
import Replumb.Remote (Home (..), at, replumb)
import Replumb.Remote qualified as Remote
import System.Directory (XdgDirectory (XdgCache), createDirectoryIfMissing, getCurrentDirectory, getXdgDirectory)
import System.Environment (getEnv, getEnvironment)
import System.FilePath ((<.>), (</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Process (getProcessID)

-- | Runs Haskell in a session of the user's process of the program @$MERKAVAH_SESSION@ (@replumb@), which is started if there is none and goes on without the agent. Its statements have the agent that they are of as @me@ ("Merkavah.Me"), which in a fork is the fork.
--
-- The session begins with the header: imports and definitions, as a statement has them. It runs again when it has changed. The names are what the model is told of: its description has what `docOf` shows of them. What is wrong with the header or a name is there instead, so that an agent can mend its own.
tool :: Text -> [Text] -> IO Tool
tool header names = do
    documentation <- if null names then pure "" else documented header names
    pure
        Tool
            { name = "haskell"
            , description = Text.intercalate "\n\n" ("Runs Haskell in your session, as GHCi would: expressions, bindings, declarations and imports, several in a row if you like. What you define or bind stays, and data and definitions outlast a restart of your program; a handle or an IORef doesn't, and then says so. Heavy loops go in a statement that is a whole module (`module Render where …`), which is compiled to optimised machine code, a hundred times faster; it sees its own imports, not what you bound. `[sh|git log --oneline -5|]` is a shell script, and #{e} in it puts in a value as one word. Code that takes more than a minute goes on beside you, or at once with `later`, and its answer reaches you when it is there, so never sleep or poll. You see what the code prints and the value of each expression; an error stops the rest, and no output means that it worked." : "Files: `view \"src/A.hs\"`, and `edit`, `write`, `grep`, `ls`, `cd` (`docOf \"Replumb.Files\"`). Look other things up with `docOf \"name\"`, `typeOf` and `hoogle` rather than guess." : ("`me` is you, for what you do in your own name. The session began with:\n\n" <> header) : [documentation | not (null names)])
            , schema = Aeson.object ["type" .= ("object" :: Text), "properties" .= Aeson.object ["code" .= Aeson.object ["type" .= ("string" :: Text)], "later" .= Aeson.object ["type" .= ("boolean" :: Text), "description" .= ("Go on at once, and get the answer later: for what you know takes long, such as a build." :: Text)]], "required" .= ["code" :: Text]]
            , whileRunning = \ref -> "Still running. You'll get its answer later; `stopCall me \"" <> word ref <> "\"` ends it."
            , opened = withSession header
            }

-- | What `docOf` shows of the names, in a session of its own that begins with the header.
documented :: Text -> [Text] -> IO Text
documented header names = do
    process <- getProcessID
    keys <- ownKeys
    program <- getEnv "MERKAVAH_SESSION"
    socket <- socketOf program keys
    home <- Home <$> getCurrentDirectory <*> (Map.fromList <$> getEnvironment)
    own <- binding <$> ledgerPath <*> ownBranch
    Remote.withSession (replumb socket [program] keys) ("documentation:" <> Text.show process) home (\_ -> pure Nothing) Replumb.empty \session -> flip finally session.end do
        let run statement text = (session.start statement Code{text, bindings = []} >>= finished) >>= uncurry (answerOf (pure . Inference.inWords))
        begun <- run "header" (Text.unlines [sessionImport, own] <> header)
        answer <- if begun.failed then pure begun else run "names" (Text.unlines ["docOf " <> Text.show name | name <- names])
        pure answer.output

-- | What a session has before its header.
sessionImport :: Text
sessionImport = "import Merkavah.Session qualified"

-- | The definition of @me@ in the session of the branch.
binding :: FilePath -> Mark -> Text
binding ledger branch = Text.unwords [bindingStart, Text.show ledger, Text.show branch.name]

bindingStart :: Text
bindingStart = "me = Merkavah.Session.agent"

-- | The snapshot with this for each definition of @me@ in it. What a fork's original defined has the original's, by its hash, and would speak as the original.
owned :: Text -> Snapshot -> Snapshot
owned own Snapshot{definitions, ..} = Snapshot{definitions = Map.map (owning own) definitions, ..}

owning :: Text -> Definition -> Definition
owning own definition@Definition{..} = case content of
    Written text | bindingStart `Text.isPrefixOf` text -> Definition{content = Written own, ..}
    _ -> definition

-- | The modules that the header imports.
importsOf :: Text -> [Text]
importsOf header = [name | line <- Text.lines header, "import" : rest <- [Text.words line], name : _ <- [filter (/= "qualified") rest]]

ownKeys :: IO KeyPair
ownKeys = userDirectory >>= loadKeyPair . (</> "identity")

-- | What a call runs: the code, or else its arguments.
sourceOf :: Inference.Call -> Text
sourceOf call = case call.arguments of
    Aeson.Object fields | Just (Aeson.String source) <- KeyMap.lookup "code" fields -> source
    arguments -> call.tool <> " " <> Lazy.toStrict (encodeToLazyText arguments)

-- | A text of more than 16,000 characters without its middle, which is in a file.
shortened :: Text -> Text -> IO Text
shortened name text
    | Text.length text <= most = pure text
    | otherwise = do
        directory <- (</> "output") <$> getXdgDirectory XdgCache "merkavah"
        createDirectoryIfMissing True directory
        let file = directory </> Text.unpack name <.> "txt"
        Text.IO.writeFile file text
        pure (Text.take half text <> "\n… " <> Text.pack (show (Text.length text - most)) <> " characters left out; all of it is in " <> Text.pack file <> " …\n" <> Text.takeEnd half text)
  where
    most = 16_000
    half = most `div` 2

withSession :: Text -> Ledger -> Mark -> (Calls -> IO a) -> IO a
withSession header ledger branch@Mark{name = branchName} action = do
    program <- getEnv "MERKAVAH_SESSION"
    keys <- ownKeys
    path <- ledgerPath
    inherited <- getEnvironment
    directory <- getCurrentDirectory
    socket <- socketOf program keys
    kept <- fromMaybe Kept{snapshot = Replumb.empty, values = mempty} . getFirst <$> onBranch ledger branch (First . Just <$> Kept.kept)
    opened <- onBranch ledger branch (Kushim.query (ofKind ".session-opened"))
    values <- newTVarIO kept.values
    let own = binding path branch
        whole = sessionImport <> "\n" <> header
        fetch hash = Map.lookup hash <$> readTVarIO values >>= maybe (pure Nothing) (Kept.readValue ledger hash)
        sockets = nub [Text.unpack entry.event.text | entry <- reverse opened]
        home = Home{directory, environment = Map.fromList [("MERKAVAH_LEDGER", path), ("MERKAVAH_BRANCH", Text.unpack branchName)] <> Map.fromList inherited}
        within :: Remote.Daemon -> (Session -> IO b) -> IO b
        within daemon = Remote.withSession daemon (Text.pack path <> ":" <> branchName) home fetch (owned own kept.snapshot)
        -- A process of the program as it was before an update has the calls that were running then.
        elsewhere name = \case
            [] -> pure Nothing
            other : others ->
                try (try (within (at (dial (UnixSocket other) >>= connect keys (== identity keys))) \session -> session.find name >>= traverse (\statement -> finished statement >>= uncurry (answerElsewhere (keeping name))))) >>= \case
                    Right (Right (Just answer)) -> pure (Just answer)
                    Left (_ :: IOException) -> elsewhere name others
                    Right (Left (_ :: ConnectionFailure)) -> elsewhere name others
                    Right (Right Nothing) -> elsewhere name others
    unless (take 1 sockets == [socket]) (void (Kushim.transact ledger (Kushim.extend branch (Kept.opened socket))))
    within (replumb socket [program] keys) \session -> do
        let settled name statement = do
                (written, result) <- finished statement
                answer <- answerOf (keeping name) written result
                pure answer{fields = if isNothingNew result.change then [] else Kept.changeWritten result.change result.values}
            -- the answer is in the ledger, and has what the call changed
            learned ref = do
                entry <- Kushim.transact ledger (Kushim.get ref)
                atomically (modifyTVar' values (<> Kept.valuesIn' entry))
                when (maybe False ((== 0) . (`mod` 50) . (.number)) (Kept.changeIn entry)) do
                    snapshot <- session.snapshot
                    known <- readTVarIO values
                    -- A statement that ended just now has yet to say where its values are.
                    when (valuesIn snapshot `Set.isSubsetOf` Map.keysSet known) (void (Kushim.transact ledger (Kept.keepWhole branch Kept{snapshot, values = known})))
        before <- onBranch ledger branch (map (.event.text) <$> Kushim.query (Kushim.newest 1 (ofKind ".session-began")))
        unless (before == [whole]) do
            -- the names of what an earlier header imported may be another module's now
            let leaving = ["Merkavah.Session.leave " <> Text.show (importsOf earlier) <> "\nimport Replumb\nimport Replumb.Introspection\n" <> sessionImport | earlier <- before]
            statement <- session.start "start" Code{text = Text.unlines (sessionImport : leaving <> [own]) <> header, bindings = []}
            answer <- settled "start" statement
            statement.forget
            if answer.failed
                then hPutStrLn stderr (Text.unpack ("the session's header failed: " <> answer.output))
                else Kushim.transact ledger (Kushim.extend branch (Kept.header answer.fields whole)) >>= learned
        action
            Calls
                { run = \ref arguments -> case Aeson.Types.parseEither (Aeson.withObject "arguments" (.: "code")) arguments of
                    Left why -> pure Answer{failed = True, fields = [], output = Text.pack why}
                    Right text -> session.start (nameOf ref) Code{text, bindings = []} >>= settled (nameOf ref)
                , resume = \ref -> session.find (nameOf ref) >>= maybe (elsewhere (nameOf ref) (filter (/= socket) sockets)) (fmap Just . settled (nameOf ref))
                , forget = \ref answer -> do
                    session.find (nameOf ref) >>= mapM_ (.forget)
                    learned answer
                }
  where
    nameOf (Ref text) = text
    keeping name = stored ledger <=< zipWithM (\number -> \case Text text -> Text <$> shortened (word (Ref name) <> if number == 0 then "" else "-" <> Text.show number) text; part -> pure part) [0 :: Int ..]

-- | The program's and the identity's own: a process serves one identity, and the sessions of an updated program don't run in the process of the one before.
socketOf :: FilePath -> KeyPair -> IO FilePath
socketOf program keys = do
    directory <- getXdgDirectory XdgCache "replumb"
    createDirectoryIfMissing True directory
    pure (directory </> Text.unpack (Text.take 16 (hashToText (hashOf (program, identityToText (identity keys))))) <.> "socket")

-- | What the statement came to, given how its output is kept.
answerOf :: (Rich -> IO Text) -> Text -> Replumb.Result -> IO Answer
answerOf keep written result = case result.shown of
    Left why -> (\output -> Answer{failed = True, fields = [], output}) <$> said [Text printed, Text why]
    Right value -> (\output -> Answer{failed = False, fields = [], output}) <$> said (Text printed : maybe [Text bound] rich value <> [Text (variable <> " can't be saved, and lasts as long as this session's process.") | variable <- passing])
  where
    said = keep . together . filter (/= Text "")
    together = \case
        Text one : Text other : later -> together (Text (one <> "\n" <> other) : later)
        part : later -> part : together later
        [] -> []
    passing = [variable | Replumb.Definition{content = Replumb.Stays{variable, shown = Just _}} <- Map.elems result.change.definitions]
    printed = Text.dropWhileEnd (== '\n') written
    bound = if null result.bound then "" else "bound " <> Text.intercalate ", " result.bound

answerElsewhere :: (Rich -> IO Text) -> Text -> Replumb.Result -> IO Answer
answerElsewhere keep written result = do
    answer <- answerOf keep written result
    pure Answer{failed = answer.failed, fields = answer.fields, output = Text.intercalate "\n" (filter (/= "") [answer.output, if null result.bound then "" else lost])}
  where
    lost = "It ran in the session from before your program was updated, so what it bound is lost."

-- | A value as the model sees it, with its pictures.
rich :: Display -> Rich
rich = \case
    Stack displays -> concatMap rich displays
    Picture{mediaType, base64} | Right content <- Encoding.convertFromBase Encoding.Base64 (encodeUtf8 base64) -> [File{mediaType, content}]
    display -> [Text (plain display)]
