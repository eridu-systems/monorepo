-- | Finding the 'Metadata' of a model: what its API's endpoint says ("Merkavah.Inference.Metadata.Endpoint"), then what OpenRouter's list says ("Merkavah.Inference.Metadata.OpenRouter"). A model is looked up at most once a day, or once a minute while nothing is known of it, and the list is fetched at most once a day; a failed request is no answer.
--
-- Meant to be imported qualified, as @Lookup@.
module Merkavah.Inference.Metadata.Lookup (
    Lookup,
    openRouterURL,
    newLookup,
    metadataOf,
) where

import Control.Concurrent.MVar qualified as MVar
import Control.Exception qualified as Exception
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Foldable qualified as Foldable
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import Data.Time qualified as Time
import Merkavah.Inference.Metadata (Metadata)
import Merkavah.Inference.Metadata.Endpoint qualified as Endpoint
import Merkavah.Inference.Metadata.OpenRouter qualified as OpenRouter
import Merkavah.Inference.Request qualified as Request
import Merkavah.Inference.UserAgent (userAgent)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.TLS qualified as HTTP.TLS
import Network.HTTP.Types qualified as HTTP.Types

-- | What was found, and where OpenRouter's list is.
data Lookup = Lookup
    { manager :: HTTP.Manager
    , listURL :: Text.Text
    , listing :: MVar.MVar (Maybe (Time.UTCTime, OpenRouter.Listing))
    , found :: MVar.MVar (Map.Map (Text.Text, Text.Text) (Time.UTCTime, Metadata))
    }

-- | The API of OpenRouter, whose list of models takes no key.
openRouterURL :: Text.Text
openRouterURL = "https://openrouter.ai/api/v1"

-- | A lookup that has found nothing yet, asking OpenRouter's list at the URL.
newLookup :: Text.Text -> IO Lookup
newLookup listURL = do
    manager <- HTTP.TLS.newTlsManager
    Lookup manager listURL <$> MVar.newMVar Nothing <*> MVar.newMVar Map.empty

-- | What is known of the model of the API: the first of its endpoint's answers that has any, then what OpenRouter's list has under the model's name, for what the endpoint left unknown.
metadataOf :: Lookup -> Request.Endpoint -> Text.Text -> IO Metadata
metadataOf source endpoint model = do
    now <- Time.getCurrentTime
    MVar.modifyMVar source.found \earlier -> case Map.lookup (endpoint.url, model) earlier of
        Just (at, metadata) | Time.diffUTCTime now at < (if metadata == mempty then minute else day) -> pure (earlier, metadata)
        _ -> do
            fromEndpoint <- endpointSays source endpoint model
            fromList <- maybe mempty (OpenRouter.metadataOf model) <$> listed source now
            let metadata = fromEndpoint <> fromList
            pure (Map.insert (endpoint.url, model) (now, metadata) earlier, metadata)

day, minute :: Time.NominalDiffTime
day = 86400
minute = 60

endpointSays :: Lookup -> Request.Endpoint -> Text.Text -> IO Metadata
endpointSays source endpoint model = do
    key <- case endpoint.key of
        Request.NoKey -> pure ByteString.empty
        Request.KeyFile file -> either (const ByteString.empty) ByteString.Char8.strip <$> Exception.try @Exception.IOException (ByteString.readFile file)
    Maybe.fromMaybe mempty . Foldable.asum <$> traverse (answer source) (Endpoint.probes endpoint key model)

answer :: Lookup -> Endpoint.Probe -> IO (Maybe Metadata)
answer source probe = fmap (either (const Nothing) id) . Exception.try @HTTP.HttpException $ do
    base <- HTTP.parseRequest (Text.unpack probe.url)
    body <- fetched source base{HTTP.method = probe.method, HTTP.requestHeaders = ("user-agent", userAgent) : probe.headers, HTTP.requestBody = maybe mempty (HTTP.RequestBodyLBS . Aeson.encode) probe.body}
    pure (Aeson.decode body >>= probe.understand)

fetched :: Lookup -> HTTP.Request -> IO ByteString.Lazy.ByteString
fetched source request = do
    response <- HTTP.httpLbs request{HTTP.responseTimeout = HTTP.responseTimeoutMicro 10000000} source.manager
    pure if HTTP.Types.statusIsSuccessful (HTTP.responseStatus response) then HTTP.responseBody response else mempty

listed :: Lookup -> Time.UTCTime -> IO (Maybe OpenRouter.Listing)
listed source now = MVar.modifyMVar source.listing \earlier -> case earlier of
    Just (at, listing) | Time.diffUTCTime now at < day -> pure (earlier, Just listing)
    _ -> do
        fetchedList <- fmap (either (const Nothing) id) . Exception.try @HTTP.HttpException $ do
            base <- HTTP.parseRequest (Text.unpack source.listURL <> "/models")
            body <- fetched source base{HTTP.requestHeaders = [("user-agent", userAgent)]}
            pure (either (const Nothing) Just (OpenRouter.decodeListing body))
        pure case fetchedList of
            Just listing -> (Just (now, listing), Just listing)
            Nothing -> (earlier, fmap snd earlier)
