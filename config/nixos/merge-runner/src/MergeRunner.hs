-- | Deploys the newest commit of eridu's main line, and tells whoever broke it.
--
-- What it does is written to its ledger before it is done, and what it has to say is in the event that it is about, so a restart at any time loses nothing.
module MergeRunner (
    runner,
    Environment (..),
    Deployment (..),
    Following (..),
    Ears (..),
    tick,
    telling,
    tellWorker,
    liveRef,
) where

import Control.Exception (IOException, displayException, try)
import Control.Monad (forever, unless, void, when)
import Data.Char (isControl)
import Data.Foldable (for_)
import Data.List (find, nub, (\\))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import Deploys
import Facetious (Address)
import Kushim (Entry (..), Event (..), Ledger, Ref, Where (..))
import Kushim qualified
import Merkavah.Agent
import Merkavah.Event (known, newEvent, timed)
import Merkavah.Fork (nameOf)
import Merkavah.Moment (now, since, sleep)
import Merkavah.Run (openTo)
import System.Exit (ExitCode (..))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Tasks (Standing (..), Task (..), board, saidOf, tasksIn)

-- | What the runner reaches out for, beside the programs git and ssh.
data Environment = Environment
    { repositories :: FilePath
    -- ^ The directory of the bare repositories on eridu.
    , ciFile :: FilePath -> IO Text
    -- ^ A file that CI wrote, by its path below 'ciURL': @index.txt@, @eridu/COMMIT.log@.
    , ciURL :: Text
    , format :: FilePath -> Text -> IO ()
    -- ^ Formats what the clone in the directory changed since the commit.
    , running :: IO Text
    -- ^ The commit that this machine runs.
    , startDeploy :: Text -> IO ()
    , deployment :: Text -> IO Deployment
    -- ^ What became of the last deploy of the commit.
    , startFollowing :: Text -> IO ()
    -- ^ Has mattock deploy the commit.
    , following :: Text -> IO Following
    -- ^ What became of that.
    , apart :: NominalDiffTime
    -- ^ From a switch to the next deploy, as a switch restarts agents.
    }

data Deployment
    = Deploying
    | Refused Text
    | -- | The commit is why it was refused.
      Broken Text
    | -- | The machine went back after the switch.
      WentBack Text
    | -- | It ended well, or never ran.
      Ended

data Following
    = Following
    | Followed
    | -- | It is the next boot's, for these reasons.
      Waits [Text]
    | -- | It was refused, or mattock went back.
      Stayed Text
    | -- | Mattock can't be reached.
      Away
    | -- | Nothing says that it ever ran.
      Lost

-- | How the worker of a running task is told something, by its name, if there is one, and how Patricia is, which goes on until she has heard it.
data Ears = Ears {worker :: Text -> Text -> IO Bool, patricia :: Text -> IO ()}

-- | The runner, whose ledger is Patricia's alone to write to: she holds and allows deploys.
runner :: Address -> NominalDiffTime -> Environment -> Ears -> Agent
runner address pause environment ears =
    openTo address ["Patricia"] branch <> telling ears <> Agent \ledger -> forever (tick environment ledger >> sleep pause)

-- | The ref at the commit that is live, which CI runs every test on (../../ci).
liveRef :: String
liveRef = "refs/ci/live"

-- | Goes on with the deploys and looks at CI's results. Of what fails, Patricia is told once.
tick :: Environment -> Ledger -> IO ()
tick environment ledger = do
    trouble <- either (\why -> "The merge runner can't go on: " <> Text.pack (displayException @IOException why)) (const "") <$> try (advance environment ledger)
    (_, standing) <- current ledger
    when (trouble /= standing.trouble) (write ledger =<< event "trouble" [("authors", "") | not (Text.null trouble)] trouble)

advance :: Environment -> Ledger -> IO ()
advance environment ledger = do
    live <- environment.running
    (end, before) <- current ledger
    deploy environment ledger live end before
    (_, standing) <- current ledger
    when (standing.phase == Resting) (void (git environment "eridu" ["update-ref", liveRef, Text.unpack live]))
    tellFailures environment ledger standing.results
    bringMattock environment ledger live standing

current :: Ledger -> IO (Maybe Ref, Deploys)
current ledger = Kushim.transact ledger do
    end <- Kushim.lookup branch
    (end,) . deploysIn <$> maybe (pure []) (\ref -> Kushim.at ref >> Kushim.query mempty) end

event :: Text -> [(Text, Text)] -> Text -> IO Event
event kind fields text = (\at -> newEvent kind (fields <> timed at) text) <$> now

write :: Ledger -> Event -> IO ()
write ledger = void . Kushim.transact ledger . Kushim.extend branch

-- What became of the deploy that was started, or the start of one of the main line's newest commit.
deploy :: Environment -> Ledger -> Text -> Maybe Ref -> Deploys -> IO ()
deploy environment ledger live end standing = case standing.phase of
    New ->
        environment.deployment live >>= \case
            Deploying -> pure ()
            _ -> isLive live
    Started commit -> do
        let failed kind authors why = write ledger =<< event kind [("commit", commit), ("authors", Text.unlines authors)] (short commit <> " isn't deployed, and " <> short live <> " goes on: " <> why)
            inFull = " (journalctl --unit=eridu-deploy@" <> commit <> ")"
        environment.deployment commit >>= \case
            Deploying -> pure ()
            Refused why -> failed "refused" [] (why <> ". The next commit of main, or `allowDeploys`, tries again.")
            Broken why -> do
                authors <- authorsOf environment "eridu" live commit []
                failed "refused" authors (why <> inFull <> ". Nothing is deployed until main has the fix.")
            WentBack why -> failed "went-back" [] ("it went back, as " <> why <> inFull <> ". Deploys are held until `allowDeploys`.")
            Ended -> contains environment live commit >>= \its -> if its then isLive commit else environment.startDeploy commit
    Resting | isNothing standing.held -> do
        rested <- maybe (pure True) (fmap (>= environment.apart) . since) standing.switched
        when rested do
            newest <- mainHead environment
            has <- contains environment live newest
            unless (has || Just newest == standing.refused) do
                formatMain environment live
                next <- mainHead environment
                started <- event "started" [("commit", next)] ""
                -- unless Patricia held it meanwhile
                for_ end \ref -> appendAfter ledger branch ref (void (Kushim.extend branch started)) >>= \isWritten -> when isWritten (environment.startDeploy next)
    Resting -> pure ()
  where
    isLive commit = do
        authors <- foldMap (\before -> authorsOf environment "eridu" before commit []) standing.live
        write ledger =<< event "live" [("commit", commit), ("authors", Text.unlines authors)] (short commit <> " is live, with your commits.")

-- Has mattock deploy what is live, once for each commit, and notes what came of it. No deploy waits for that. Patricia is told a reason once until mattock is switched again.
bringMattock :: Environment -> Ledger -> Text -> Deploys -> IO ()
bringMattock environment ledger live standing = case standing.following of
    Just commit ->
        environment.following commit >>= \case
            Following -> pure ()
            Lost -> environment.startFollowing commit
            Followed -> ended commit [] [] ""
            Away -> ended commit ["it can't be reached"] [] ""
            Stayed why -> let reason = Text.replace commit "the commit" why in tellNew commit [reason] ("mattock doesn't run " <> short commit <> ": ")
            Waits why -> tellNew commit why ("mattock isn't switched to " <> short commit <> ", which waits for its next boot: ")
    Nothing
        | standing.phase == Resting
        , isNothing standing.held
        , standing.live == Just live
        , fmap fst standing.followed /= Just live -> do
            write ledger =<< event "following" [("commit", live)] ""
            environment.startFollowing live
    Nothing -> pure ()
  where
    ended commit why authors text = write ledger =<< event "followed" ([("commit", commit), ("why", Text.unlines why)] <> authors) text
    tellNew commit why opening = case filter (`Set.notMember` standing.reasons) why of
        [] -> ended commit why [] ""
        new -> ended commit why [("authors", "")] (opening <> Text.intercalate "; " new)

-- Of each repository whose newest result isn't the one known, writes that, and which checks fail that didn't before, for whoever changed their project between the two (the check @merkavah-spec@ is of @merkavah/@), or anything, if nobody did. The first results ever are only written.
tellFailures :: Environment -> Ledger -> Map Text Result -> IO ()
tellFailures environment ledger results = do
    index <- readCI "index.txt"
    let newest = Map.fromListWith (\_ first -> first) [(name, Result{commit, failed = failedIn result failed}) | _ : result : _ : _ : name : commit : _ : failed <- map Text.words (Text.lines index)]
    for_ (Map.toList newest) \(name, result) -> do
        let previous = Map.lookup name results
            new = result.failed \\ foldMap (.failed) previous
            changedSince = authorsOf environment name (maybe (result.commit <> "~1") (.commit) previous) result.commit
            log' = name <> "/" <> result.commit <> ".log"
            tested = event "tested" . ([("repository", name), ("commit", result.commit), ("failed", Text.unlines result.failed)] <>)
        when (previous /= Just result) $
            write ledger
                =<< if
                    | Map.null results || null new -> tested [] ""
                    | otherwise -> do
                        end <- whyOf . Text.lines <$> readCI (Text.unpack log')
                        touched <- changedSince (nub (map (Text.takeWhile (/= '-')) new))
                        authors <- if null touched then changedSince [] else pure touched
                        tested [("authors", Text.unlines authors)] $
                            Text.unlines ((name <> " " <> short result.commit <> " fails " <> Text.unwords new <> foldMap (\earlier -> ", which " <> short earlier.commit <> " didn't") previous <> ". If your commits broke it, land the fix.") : (environment.ciURL <> "/" <> log') : end)
  where
    readCI path = either (\(_ :: IOException) -> "") id <$> try (environment.ciFile path)
    failedIn result failed
        | result == "pass" = []
        | null failed = ["nix flake check"]
        | otherwise = failed
    -- What ../../flake-check.py ends with, of a repository whose checks it ran to the end.
    whyOf logged = map plain case dropWhile (/= "What failed, and why:") logged of
        _ : why -> take 30 why
        [] -> drop (length logged - 30) logged

-- The line without a terminal's codes.
plain :: Text -> Text
plain line = case Text.breakOn "\ESC[" line of
    (before, code) -> Text.filter (\character -> character == '\t' || not (isControl character)) before <> if Text.null code then "" else plain (Text.drop 1 (Text.dropWhile (`notElem` ['@' .. '~']) (Text.drop 2 code)))

-- | Tells of each event that has @authors@ those of them whose task still runs, or Patricia if there is none, but for what is live.
telling :: Ears -> Agent
telling ears = follow "telling" (Where "header ->> '$.authors' IS NOT NULL" []) tell branch
  where
    tell entry = do
        heard <- traverse (\name -> ears.worker name entry.event.text) (foldMap Text.lines (known "authors" entry))
        unless (or heard || entry.event.kind == "live") (ears.patricia entry.event.text)
        pure (pure ())

-- | Says it on the message board to the worker of this name, by which it commits, if its task still runs.
tellWorker :: Ledger -> Text -> Text -> IO Bool
tellWorker shared name text = do
    time <- now
    (end, found) <- Kushim.transact shared do
        end <- Kushim.lookup board
        mapM_ Kushim.at end
        (end,) . find (\it -> nameOf it.ref == name && it.standing `elem` [Begun, Waiting]) . tasksIn <$> Kushim.query mempty
    case (end, found) of
        (Just ref, Just it) -> do
            written <- appendAfter shared board ref (void (Kushim.extend board (saidOf "told" it "merge-runner" time text)))
            if written then pure True else tellWorker shared name text
        _ -> pure False

-- git in a repository on eridu, where the forced command of ssh takes one word (../../git-ssh-shell.py).
git :: Environment -> Text -> [String] -> IO (Either Text Text)
git environment name arguments = output (proc "ssh" ["git@eridu", unwords (map quoted (["git", "-C", bare environment name] <> arguments))])
  where
    quoted word = "'" <> concatMap (\character -> if character == '\'' then "'\\''" else [character]) word <> "'"

bare :: Environment -> Text -> FilePath
bare environment name = environment.repositories <> "/" <> Text.unpack name <> ".git"

output :: CreateProcess -> IO (Either Text Text)
output process = do
    (code, out, err) <- readCreateProcessWithExitCode process ""
    pure case code of
        ExitSuccess -> Right (Text.strip (Text.pack out))
        ExitFailure _ -> Left (Text.strip (Text.pack err))

orFail :: [String] -> Either Text Text -> IO Text
orFail arguments = either (\why -> ioError (userError ("git " <> unwords arguments <> ": " <> Text.unpack why))) pure

mainHead :: Environment -> IO Text
mainHead environment = git environment "eridu" arguments >>= orFail arguments
  where
    arguments = ["rev-parse", "refs/heads/main"]

-- Whether the commit has the other's changes.
contains :: Environment -> Text -> Text -> IO Bool
contains environment commit other = either (const False) (const True) <$> git environment "eridu" ["merge-base", "--is-ancestor", Text.unpack other, Text.unpack commit]

-- Who wrote the repository's commits after the first up to the second, of those that touch the paths, if there are any.
authorsOf :: Environment -> Text -> Text -> Text -> [Text] -> IO [Text]
authorsOf environment name old new paths = either (const []) (nub . Text.lines) <$> git environment name (["log", "--format=%an", Text.unpack (old <> ".." <> new), "--"] <> map Text.unpack paths)

-- Formats what the main line changed since the commit, and pushes that as a commit on top. A push that came meanwhile wins: the next deploy formats it.
formatMain :: Environment -> Text -> IO ()
formatMain environment commit = withSystemTempDirectory "format" \clone -> do
    let inClone arguments = output (proc "git" arguments){cwd = Just clone}
        inCloneOrFail arguments = inClone arguments >>= orFail arguments
        repository = bare environment "eridu"
    _ <- inCloneOrFail ["clone", "--quiet", "--single-branch", "--branch", "main", "--reference-if-able", repository, "git@eridu:" <> repository, "."]
    environment.format clone commit
    changed <- inCloneOrFail ["status", "--porcelain"]
    unless (Text.null changed) do
        _ <- inCloneOrFail ["commit", "--quiet", "--all", "--message", "format"]
        void (inClone ["push", "--quiet", "origin", "HEAD:refs/heads/main"])
