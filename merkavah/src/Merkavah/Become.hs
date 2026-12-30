-- | An agent is a program, `main.hs`, which it may change itself.
--
-- What it is stands on its branch: each program that it became, with the one before. So a start can tell whether the last change ever had an answer of the model, and goes back to the one before if it hadn't.
--
-- The library changes beneath it, and the one before may not compile any more. So the last build that the model answered is kept until it has answered a later one.
module Merkavah.Become (merkavah, Program (..), program, compile, become, becoming, run, start, foresee, firstError) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race_)
import Control.Exception (throwIO)
import Control.Monad (guard, unless, void, when)
import Data.Foldable (for_)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Kushim (Entry (..), Event (..), Ledger, Mark, Mode (..), Transaction, ofKind)
import Kushim qualified
import Merkavah.Agent
import Merkavah.Conversation (isResting)
import Merkavah.Event
import Merkavah.Moment (Moment, now)
import Merkavah.Roster (enlist)
import Merkavah.Run (ledgerPath, ownBranch, withOwnLedger)
import Merkavah.View (difference)
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.Environment (getEnv, lookupEnv)
import System.Exit (ExitCode (..), die)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Process (executeFile)
import System.Process (proc, readCreateProcessWithExitCode)

-- | Runs what the agent does on the user's ledger, for as long as the program runs. An agent that has its `main.hs` to itself ('run') may become another by it.
merkavah :: Agent -> IO ()
merkavah agent = do
    path <- ledgerPath
    own <- ownBranch
    mayBecome <- isJust <$> lookupEnv "MERKAVAH_MAIN"
    let Agent start' = if mayBecome then agent <> becoming own else agent
    withOwnLedger path \ledger -> enlist ledger own >> start' ledger

-- | Where an agent's `main.hs` is, the command that compiles it as GHC does, and the directory for what that makes.
data Program = Program {source, compiler, built :: FilePath}
    deriving (Eq, Show)

-- | The agent's own, given how a variable of the environment is read: @$MERKAVAH_MAIN@, @$MERKAVAH_GHC@ and @$MERKAVAH_BUILT@.
program :: (Monad m) => (String -> m FilePath) -> m Program
program variable = Program <$> variable "MERKAVAH_MAIN" <*> variable "MERKAVAH_GHC" <*> variable "MERKAVAH_BUILT"

-- | Compiles this text as the agent's `main.hs`, and gives the program, or what GHC has against it. The modules beside `main.hs` are there for it.
compile :: Program -> Text -> IO (Either Text FilePath)
compile own text = do
    createDirectoryIfMissing True own.built
    Text.IO.writeFile copy text
    (exit, out, err) <- readCreateProcessWithExitCode (proc own.compiler ["-v0", "-w", "-fno-show-error-context", "-fmax-relevant-binds=0", "-i" <> takeDirectory own.source, "-outputdir", own.built </> "objects", "-o", executable own, copy]) ""
    pure case exit of
        ExitSuccess -> Right (executable own)
        ExitFailure _ -> Left (Text.replace (Text.pack copy) (Text.pack own.source) (Text.strip (Text.pack (out <> err))))
  where
    copy = own.built </> "main.hs"

-- | The place and the first line of the first error of what GHC says.
firstError :: Text -> Text
firstError why = case dropWhile (not . (": error:" `Text.isInfixOf`)) (Text.lines why) of
    place : message : _ -> fst (Text.breakOn " error:" place) <> " " <> Text.strip message
    _ -> Text.takeWhile (/= '\n') why

-- | What GHC made last, which may never have run.
executable :: Program -> FilePath
executable own = own.built </> "new"

-- | What a start that compiled it runs.
started :: Program -> FilePath
started own = own.built </> "agents"

-- | The last build that the model has answered, or the first of all until it answers one.
kept :: Program -> FilePath
kept own = own.built </> "answered"

-- | Has the agent start anew as what its `main.hs` says, once its turn is over. If that doesn't compile it throws what GHC says, and nothing has changed.
become :: Program -> Ledger -> Mark -> IO ()
become own ledger branch = do
    isFork <- isJust <$> beginning ledger branch
    when isFork (throwIO (userError "a fork runs in the program of its original, which alone can change that"))
    Text.IO.readFile own.source >>= compile own >>= either (throwIO . userError . Text.unpack) (const (pure ()))
    at <- now
    void (Kushim.transact ledger (Kushim.extend branch (newEvent ".becoming" (timed at) "")))

-- | The program ends, and the command @$MERKAVAH_PROGRAM run@ begins in its place, when the agent wishes for it and rests, or if its model hasn't answered it within ten minutes of its change.
becoming :: Mark -> Agent
becoming branch = Agent \ledger -> do
    began' <- Kushim.transact ledger (Kushim.lookup branch)
    command <- lookupEnv "MERKAVAH_PROGRAM"
    for_ command \path -> do
        race_ (wished ledger began') (unanswered ledger)
        executeFile path False ["run"] Nothing
  where
    wished ledger began' = void $ awaitOn ledger branch do
        wishes <- Kushim.query (Kushim.newest 1 (foldMap Kushim.since began' <> ofKind ".becoming"))
        rests <- isResting
        pure (guard (rests && not (null wishes)))
    unanswered ledger = do
        threadDelay (10 * 60 * 1_000_000)
        onBranch ledger branch latest >>= \case
            [last'] | last'.isUntried -> pure ()
            _ -> threadDelay maxBound

-- | Runs the agent whose branch this is ('ownBranch'), as this process.
run :: IO ()
run = do
    own <- program getEnv
    ledger <- ledgerPath
    branch <- ownBranch
    path <- withOwnLedger ledger \opened -> start own opened branch
    executeFile path False [] Nothing

-- | What the agent became last: the text of its program, the last one before it that the model had answered, the one that it is not since that failed, what it was told of this, and whether the model is yet to answer it.
data Last = Last {text, before :: Text, failed' :: Maybe Text, said :: Text, isUntried, isWished :: Bool}

latest :: Transaction RO [Last]
latest =
    Kushim.query (Kushim.newest 1 (ofKinds ["became", ".became", "went-back"])) >>= traverse \entry -> do
        isAnswered <- answeredSince entry
        wishes <- Kushim.query (Kushim.newest 1 (Kushim.since entry.ref <> ofKind ".becoming"))
        pure
            Last
                { text = field ".program" entry
                , before = field ".before" entry
                , failed' = known ".failed" entry
                , said = entry.event.text
                , isUntried = entry.event.kind == "became" && not isAnswered
                , isWished = not (null wishes)
                }
  where
    field name = fromMaybe "" . known name

answeredSince :: Entry -> Transaction RO Bool
answeredSince entry = do
    answers <- Kushim.query (Kushim.since entry.ref <> ofKind ".answered")
    pure (not (null [() | answer <- answers, Just (Stopped _) <- [endingOf answer]]))

-- | Puts away the build that ran last: it is the one to keep if the model answered it.
putAway :: Program -> Ledger -> Mark -> IO ()
putAway own ledger branch = do
    isAnswered <- listToMaybe <$> onBranch ledger branch (Kushim.query (Kushim.newest 1 (ofKind ".started")) >>= traverse answeredSince)
    isThere <- doesFileExist (started own)
    isKept <- doesFileExist (kept own)
    when isThere if isAnswered == Just True || not isKept then renameFile (started own) (kept own) else removeFile (started own)
    -- one is enough for all the starts without an answer
    unless (isAnswered == Just False) do
        at <- now
        void (Kushim.transact ledger (Kushim.extend branch (newEvent ".started" (timed at) "")))

-- | Decides what the agent on the branch is now, says so there if that is something else than it was, and gives the program to run.
--
-- A `main.hs` that has changed is what it becomes. If that doesn't compile, or ended before the model had answered it, the agent is the one before again, and is told why. `main.hs` stays as it is, and isn't tried again until the agent wishes for it or changes it.
start :: Program -> Ledger -> Mark -> IO FilePath
start own ledger branch = do
    putAway own ledger branch
    written' <- Text.IO.readFile own.source
    at <- now
    onBranch ledger branch latest >>= \case
        [] ->
            compile own written' >>= \case
                Left why -> earlier why
                Right path -> begin path <* say (newEvent ".became" ((".program", written') : timed at) "")
        last' : _
            | written' == last'.text, last'.isUntried -> goBack at last'.before written' "It ended, or your model hadn't answered it within ten minutes. What it wrote is in the log."
            | written' == last'.text || last' `gaveUp` written' -> again at last' written'
            | otherwise ->
                compile own written' >>= \case
                    Left why -> goBack at (settled last') written' ("It doesn't compile:\n" <> why)
                    Right path -> begin path <* tell (became at (settled last') last'.text written')
  where
    settled last' = if last'.isUntried then last'.before else last'.text
    goBack at to failing why = do
        let back = wentBack at to failing . ("You are the program that you were before, as your main.hs failed. " <>)
        compile own to >>= \case
            Right path -> begin path <* tell (back why)
            Left whyNot -> earlier whyNot <* tell (back (why <> "\n" <> outdated whyNot))
    -- the library may be another than it was
    again at last' written' =
        compile own last'.text >>= \case
            Right path -> begin path
            Left why -> earlier why <* unless (outdated why `Text.isInfixOf` last'.said) (tell (wentBack at last'.text written' (outdated why)))
    outdated why = "The program that you are doesn't compile with the library as it is now, so its earlier build runs:\n" <> why
    begin path = started own <$ copyFile path (started own)
    earlier why = do
        hPutStrLn stderr (Text.unpack why)
        isThere <- doesFileExist (kept own)
        if isThere then pure (kept own) else die "main.hs doesn't compile, and there is no program from before."
    say event = void (Kushim.transact ledger (Kushim.extend branch event))
    tell = wakeWith ledger branch

-- | Compiles the agent's program with this library, before a deploy brings it. If the next start would have to run an earlier build, it gives what GHC says, which the agent is told too; nothing if that is what it was told last.
foresee :: Program -> Ledger -> Mark -> IO (Maybe Text)
foresee own ledger branch = do
    written' <- Text.IO.readFile own.source
    (is, saidLast) <- onBranch ledger branch ((,) <$> latest <*> Kushim.query (Kushim.newest 1 (ofKind "outdated")))
    let failing last' = compile own last'.text >>= either (failingToo last') (const (pure Nothing))
        failingToo last' why
            | written' == last'.text || last' `gaveUp` written' = pure (Just why)
            | otherwise = either (const (Just why)) (const Nothing) <$> compile own written'
    found <- maybe (pure Nothing) failing (listToMaybe is)
    let new = found >>= \why -> why <$ guard (map (.event.text) saidLast /= [warning why])
    for_ new \why -> now >>= \at -> wakeWith ledger branch (newEvent "outdated" (timed at) (warning why))
    pure new
  where
    warning why = "A new library is about to be deployed, and the program that you are doesn't compile with it. An earlier build of it runs from then on, until you change your main.hs and become it:\n" <> why

-- | Whether this main.hs failed, and isn't to be tried again.
gaveUp :: Last -> Text -> Bool
gaveUp last' written' = last'.failed' == Just written' && not last'.isWished

wakeWith :: Ledger -> Mark -> Event -> IO ()
wakeWith ledger branch event = Kushim.transact ledger (Kushim.extend branch event >>= void . Kushim.extend branch . woken)

became :: Moment -> Text -> Text -> Text -> Event
became at before from to = newEvent "became" ([(".program", to), (".before", before)] <> timed at) ("Your main.hs is another now:\n" <> difference from to)

wentBack :: Moment -> Text -> Text -> Text -> Event
wentBack at to failing = newEvent "went-back" ([(".program", to), (".before", to), (".failed", failing)] <> timed at)
