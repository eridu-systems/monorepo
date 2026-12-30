-- | The accounts that a relayer routes requests to, each on its own. One is a subscription whose CLI runs the request (Claude Code, Antigravity), a ChatGPT plan or an API key with credit, what each has served and what it has left.
--
-- An account is measured in its own unit and never averaged with another: a subscription by the share of each usage window that a million tokens of a model use up, a key by the share of its credit. @room@ is what remains of the account in tokens of the model, at the share measured. The measure is the running average of what a request moved a window by; a request that ran beside another is not measured, and a window that reports in steps is measured over the tokens since it last moved.
--
-- Meant to be imported qualified, as @Account@.
module Relayer.Account (
    Description (..),
    Source (..),
    Models (..),
    Account (..),
    Live (..),
    open,
    close,
    Reading (..),
    Snapshot (..),
    snapshot,
    standingOf,
    limitEnds,
    Begun,
    begin,
    finish,
    remember,
    remembers,
    sessionsOf,
    serves,
    available,
) where

import Control.Concurrent.MVar qualified as MVar
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Data.Aeson ((.!=), (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.IORef qualified as IORef
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Time qualified as Time
import Data.Time.Clock.POSIX qualified as POSIX
import Relayer.ChatGPT.Login qualified as Login
import Relayer.Configuration (Backend (..), Configuration (..))
import Relayer.Facts qualified as Facts
import Relayer.Prefix qualified as Prefix
import Relayer.Sessions qualified as Sessions
import System.Directory qualified as Directory
import System.FilePath ((</>))

-- | The models an account serves: those listed, with their facts, or every model whose name starts with the prefix, with none.
data Models = Listed (Map.Map Text Facts.Facts) | Prefixed Text
    deriving (Eq, Show)

-- | What an account runs on. A CLI account keeps its login and its sessions in its state directory (by default @accounts/NAME@ of the server's) and may run another executable than the server's; a key account sends the requests it gets to the base URL with its key, and has the credit in dollars that its key was given. A ChatGPT account asks the API at the base URL (by default OpenAI's) with the login of its file ("Relayer.ChatGPT.Login").
data Source
    = ClaudeCodeSource {stateDirectory :: Maybe FilePath, command :: Maybe FilePath, oauthTokenFile :: Maybe FilePath}
    | AntigravitySource {stateDirectory :: Maybe FilePath, command :: Maybe FilePath}
    | ChatGPTSource {loginFile :: FilePath, baseUrl :: Text}
    | KeySource {baseUrl :: Text, keyFile :: FilePath, creditUsd :: Double}
    deriving (Eq, Show)

-- | An account as the configuration file states it.
data Description = Description {name :: Text, models :: Models, source :: Source}
    deriving (Eq, Show)

instance Aeson.FromJSON Description where
    parseJSON = Aeson.withObject "account" \account -> do
        name <- account .: "name"
        kind <- account .: "kind"
        models <-
            (account .:? "models" :: Aeson.Types.Parser (Maybe (Map.Map Text Facts.Facts))) >>= \case
                Just listed -> pure (Listed listed)
                Nothing -> Prefixed <$> account .: "modelPrefix"
        source <- case (kind :: Text) of
            "claude-code" -> ClaudeCodeSource <$> account .:? "stateDirectory" <*> account .:? "command" <*> account .:? "oauthTokenFile"
            "agy" -> AntigravitySource <$> account .:? "stateDirectory" <*> account .:? "command"
            "chatgpt" -> ChatGPTSource <$> account .: "loginFile" <*> account .:? "baseUrl" .!= Login.resource
            "api-key" -> KeySource <$> account .: "baseUrl" <*> account .: "keyFile" <*> account .: "creditUsd"
            other -> fail ("no such kind of account: " <> Text.unpack other)
        pure Description{name, models, source}

-- | The facts of the model at the account, if it serves it.
serves :: Account -> Text -> Maybe Facts.Facts
serves account model = case account.models of
    Listed listed -> Map.lookup model listed
    Prefixed prefix -> Facts.none <$ Monad.guard (prefix `Text.isPrefixOf` model)

-- | Whether the account has its login: one that is a file may not be in place yet.
available :: Account -> IO Bool
available account = case account.live of
    Subscription{configuration = Configuration{oauthTokenFile = Just file}} ->
        either (\(_ :: IOError) -> False) (not . ByteString.null . ByteString.Char8.strip) <$> Exception.try (ByteString.readFile file)
    Plan{login} -> Directory.doesFileExist (Login.file login)
    _ -> pure True

-- | What an account's requests go through: the sessions of a CLI, the login of a ChatGPT plan with the API it is for, or the key's endpoint.
data Live
    = Subscription {configuration :: Configuration, sessions :: Sessions.Sessions}
    | Plan {login :: Login.Login, baseURL :: Text}
    | Credit {baseUrl :: String, key :: ByteString, creditUsd :: Double}

data Standing = Standing {measured :: Map.Map Text (Map.Map Text Double), outlay :: Double}

instance Aeson.ToJSON Standing where
    toJSON standing = Aeson.object ["shares" .= standing.measured, "spent" .= standing.outlay]

instance Aeson.FromJSON Standing where
    parseJSON = Aeson.withObject "standing" \standing -> Standing <$> standing .: "shares" <*> standing .: "spent"

-- | An account at work: what it serves, what runs its requests, what it has measured and which conversations its cache holds.
data Account = Account
    { name :: Text
    , models :: Models
    , live :: Live
    , cacheLifetime :: Int
    , standing :: STM.TVar Standing
    , pending :: STM.TVar (Map.Map (Text, Text) Double)
    , activity :: STM.TVar (Int, Int)
    , cached :: STM.TVar (Map.Map Prefix.Hash UTCTime)
    , cachedFile :: FilePath
    , file :: MVar.MVar FilePath
    }

-- | The sessions of a subscription account.
sessionsOf :: Account -> Maybe Sessions.Sessions
sessionsOf account = case account.live of
    Subscription{sessions} -> Just sessions
    _ -> Nothing

-- | Opens the account from its description, with the standing that an earlier run left and the conversations that its cache held then. Its configuration is the server's, in a state directory of its own.
open :: Configuration -> Description -> IO Account
open server description = do
    rateLimits <- IORef.newIORef mempty
    let directory = Maybe.fromMaybe (server.stateDirectory </> "accounts" </> Text.unpack description.name)
        subscription backend state executable token = do
            let configuration = server{stateDirectory = directory state, backend, rateLimits, oauthTokenFile = token}
                configured = case (backend, executable) of
                    (ClaudeCode, Just path) -> configuration{claude = path}
                    (Antigravity, Just path) -> configuration{agy = path}
                    _ -> configuration
            Directory.createDirectoryIfMissing True configured.stateDirectory
            Subscription configured <$> Sessions.new configured
    live <- case description.source of
        ClaudeCodeSource{stateDirectory, command, oauthTokenFile} -> subscription ClaudeCode stateDirectory command oauthTokenFile
        AntigravitySource{stateDirectory, command} -> subscription Antigravity stateDirectory command Nothing
        ChatGPTSource{loginFile, baseUrl} -> (\login -> Plan{login, baseURL = baseUrl}) <$> Login.open loginFile
        KeySource{baseUrl, keyFile, creditUsd} -> do
            key <- ByteString.Char8.strip <$> ByteString.readFile keyFile
            pure Credit{baseUrl = Text.unpack baseUrl, key, creditUsd}
    let file = server.stateDirectory </> "usage" </> Text.unpack description.name <> ".json"
        cachedFile = server.stateDirectory </> "cached" </> Text.unpack description.name <> ".json"
        leftIn path =
            Directory.doesFileExist path >>= \case
                True -> Aeson.decodeFileStrict path
                False -> pure Nothing
    mapM_ (Directory.createDirectoryIfMissing True . (server.stateDirectory </>)) ["usage", "cached"]
    earlier <- leftIn file
    held <- leftIn cachedFile
    standing <- STM.newTVarIO (Maybe.fromMaybe Standing{measured = mempty, outlay = 0} earlier)
    Account description.name description.models live (ceiling server.cacheLifetime) standing <$> STM.newTVarIO mempty <*> STM.newTVarIO (0, 0) <*> STM.newTVarIO (Maybe.fromMaybe mempty held) <*> pure cachedFile <*> MVar.newMVar file

-- | Leaves the next run the conversations that the account's cache holds: without them it may ask another account, whose cache doesn't.
close :: Account -> IO ()
close account = STM.readTVarIO account.cached >>= Aeson.encodeFile account.cachedFile

-- | One window's use as a fraction, and when it resets (seconds since the epoch); a window of credit never does.
data Reading = Reading {utilization :: Double, reset :: Maybe Double}
    deriving (Eq, Show)

readings :: Account -> IO (Map.Map Text Reading)
readings account = case account.live of
    Subscription{configuration} -> Map.map (\(utilization, reset) -> Reading utilization (Just reset)) <$> IORef.readIORef configuration.rateLimits
    -- OpenAI doesn't tell an app what is left of the plan.
    Plan{} -> pure mempty
    Credit{creditUsd} -> (\standing -> Map.singleton "credit" (Reading (standing.outlay / creditUsd) Nothing)) <$> STM.readTVarIO account.standing

-- | What an account stands at for a model: the room it has left in tokens of the model, the least that a window it has measured (the fraction of the window that a token takes) leaves, and the tokens an hour that it takes back, the least that a window refills at (a window is capacity over length). Both are unknown until a window has been measured (a key's prices stand in for the measure until then, and a key takes nothing back).
data Snapshot = Snapshot {facts :: Facts.Facts, room :: Maybe Double, refill :: Maybe Double}

-- | The snapshot of an account for a model it serves.
snapshot :: Account -> Text -> Facts.Facts -> IO Snapshot
snapshot account model facts = do
    windows <- readings account
    standing <- STM.readTVarIO account.standing
    now <- POSIX.getPOSIXTime
    let measured = Map.findWithDefault mempty model standing.measured
        prior = case (account.live, facts.prices) of
            (Credit{creditUsd}, Just prices) -> Map.singleton "credit" (prices.input / 1e6 / creditUsd)
            _ -> mempty
        shares = measured <> prior
        left reading = if maybe False (< realToFrac now) reading.reset then 1 else 1 - reading.utilization
        rooms = [max 0 (left reading) / share | (window, reading) <- Map.toList windows, window /= "overage", Just share <- [Map.lookup window shares], share > 0]
        refills = [1 / (share * hours) | (window, share) <- Map.toList shares, Just hours <- [windowHours window], share > 0]
    pure
        Snapshot
            { facts
            , room = if null rooms then Nothing else Just (minimum rooms)
            , refill = if null refills then Nothing else Just (minimum refills)
            }

-- | What is known of the account's usage windows: @{"account": "barley", "windows": {"7d": {"utilization": 0.5, "resetsAt": 1800000000}}}@, with the reset in seconds since the epoch. One that began anew since is as unused.
standingOf :: Account -> IO Aeson.Value
standingOf account = do
    now <- realToFrac <$> POSIX.getPOSIXTime
    known <- readings account
    let shown reading = Aeson.object (("utilization" .= (if maybe False (< now) reading.reset then 0 else reading.utilization)) : ["resetsAt" .= reset | Just reset <- [reading.reset]])
    pure (Aeson.object ["account" .= account.name, "windows" .= Map.map shown known])

-- | How many seconds it is until each window of the account that is used up has been reset, if there is one.
limitEnds :: Account -> IO (Maybe Double)
limitEnds account = do
    windows <- readings account
    now <- POSIX.getPOSIXTime
    let waits = [reset - realToFrac now | (window, Reading{utilization, reset = Just reset}) <- Map.toList windows, window /= "overage", utilization >= 1, reset > realToFrac now]
    pure (if null waits then Nothing else Just (maximum waits))

windowHours :: Text -> Maybe Double
windowHours = \case
    "5h" -> Just 5
    "7d" -> Just 168
    _ -> Nothing

-- | A request under way: the windows when it began, and whether it began alone.
data Begun = Begun {before :: Map.Map Text Reading, started :: Int, alone :: Bool}

-- | A request begins.
begin :: Account -> IO Begun
begin account = do
    before <- readings account
    (started, alone) <- STM.atomically $ STM.stateTVar account.activity \(running, count) -> ((count + 1, running == 0), (running + 1, count + 1))
    pure Begun{before, started, alone}

-- | A request ends, with the usage and the model's facts if it was answered; the account measures what it moved and, for a key, what it cost.
finish :: Account -> Begun -> Text -> Facts.Facts -> Maybe Facts.Usage -> IO ()
finish account begun model facts answered = do
    crowded <- STM.atomically $ STM.stateTVar account.activity \(running, count) -> (count /= begun.started || not begun.alone, (running - 1, count))
    case answered of
        Nothing -> pure ()
        Just usage -> do
            after <- readings account
            let tokens = Facts.weight usage
                price = (`Facts.cost` usage) <$> facts.prices
            Monad.when (tokens > 0) case account.live of
                Credit{creditUsd} -> Monad.forM_ price \dollars -> sample account model "credit" (dollars / creditUsd / tokens)
                Plan{} -> pure ()
                Subscription{} -> Monad.unless crowded $ Monad.forM_ (Map.toList after) \(window, reading) -> do
                    pending <- STM.atomically (Map.findWithDefault 0 (model, window) <$> STM.readTVar account.pending)
                    let moved = reading.utilization - maybe reading.utilization (.utilization) (Map.lookup window begun.before)
                        remaining
                            | moved > 0 = 0
                            | moved == 0 = pending + tokens
                            | otherwise = 0
                    Monad.when (moved > 0) (sample account model window (moved / (pending + tokens)))
                    STM.atomically (STM.modifyTVar' account.pending (Map.insert (model, window) remaining))
            Monad.forM_ price \dollars -> case account.live of
                Credit{} -> STM.atomically (STM.modifyTVar' account.standing \standing -> standing{outlay = standing.outlay + dollars})
                _ -> pure ()
            save account

sample :: Account -> Text -> Text -> Double -> IO ()
sample account model window share = STM.atomically (STM.modifyTVar' account.standing \standing -> standing{measured = Map.alter (Just . Map.alter (Just . average) window . Maybe.fromMaybe mempty) model standing.measured})
  where
    average = maybe share \earlier -> earlier + 0.3 * (share - earlier)

save :: Account -> IO ()
save account = MVar.withMVar account.file \file -> do
    -- Read while the file is held, so that an older standing never replaces a newer one.
    standing <- STM.readTVarIO account.standing
    ByteString.Lazy.writeFile (file <> ".new") (Aeson.encode standing)
    Directory.renameFile (file <> ".new") file

-- | The account answered a request that has these prefixes (the empty one first), so that its prompt cache holds them for the cache's lifetime.
remember :: Account -> Int -> [Prefix.Hash] -> IO ()
remember account lifetime chain = do
    now <- Time.getCurrentTime
    let expires = Time.addUTCTime (fromIntegral lifetime) now
    STM.atomically (STM.modifyTVar' account.cached \held -> foldr (`Map.insert` expires) (Map.filter (> now) held) (drop 1 chain))

-- | Whether the account's cache holds a prefix of the request short of its last message: the conversation is one that it has answered.
remembers :: Account -> [Prefix.Hash] -> IO Bool
remembers account chain = do
    now <- Time.getCurrentTime
    held <- STM.readTVarIO account.cached
    pure (any (maybe False (> now) . (`Map.lookup` held)) (drop 1 (take (length chain - 1) chain)))
