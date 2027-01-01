-- | Web pages that an agent sends, each at a link that stays the same for a file of the same name.
module Merkavah.Artifact (Site (..), Shared (..), share, takeBack) where

import Control.Monad (unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Function (on)
import Data.List (nubBy)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID
import Haskcord qualified
import Kushim (Ledger, Ref (..), Transaction, ofKind, written)
import Kushim qualified
import Merkavah.Event (known, linked, newEvent, timeOf, timed)
import Merkavah.Moment (instant, now)
import Merkavah.Web.Fetch (browserAt, picture)
import Merkavah.Web.HTTP (Answer (..), send)
import Merkavah.Web.URL (parseURL)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types (Method)

-- | A web server that keeps the pages as files.
data Site = Site
    { address :: Text
    -- ^ Where everybody reads them.
    , uploads :: Text
    -- ^ Where this machine puts and deletes them.
    , browser :: Maybe FilePath
    -- ^ The socket of a @merkavah-windows pages@, for pictures of them.
    }

data Shared = Shared {url :: Text, preview :: Maybe ByteString}

-- | Uploads the page as the newest version of the file of this name, or says why it can't.
share :: Site -> Ledger -> Text -> ByteString -> IO (Either Text Shared)
share site ledger name bytes = runExceptT do
    (ref, before) <- lift (Kushim.transact ledger ((,) <$> Kushim.append Nothing (Haskcord.blob "text/html" bytes) <*> pageOf name))
    page <- maybe (UUID.toText <$> lift UUID.nextRandom) pure before
    let Ref hash = ref
        file = page <> "/" <> hash <> ".html"
    asking site "PUT" file (Lazy.fromStrict bytes)
    at <- lift now
    versions <- lift $ Kushim.transact ledger do
        void (Kushim.append Nothing (newEvent ".page" ([("page", page), ("name", name), ("shows", written ref)] <> timed at) ""))
        reverse <$> Kushim.query (ofKind ".page" <> Kushim.field "page" page)
    let version entry = [object ["ref" .= shown, "at" .= fmap instant (timeOf entry)] | Just (Ref shown) <- [linked "shows" entry]]
    asking site "PUT" (page <> "/versions.json") (Aeson.encode (object ["name" .= name, "versions" .= concatMap version (nubBy ((==) `on` linked "shows") versions)]))
    preview <- lift (traverse browserAt site.browser >>= maybe (pure Nothing) (drawn file))
    pure Shared{url = site.address <> "/" <> page, preview}
  where
    -- the link is worth sending without a picture too
    drawn file running = maybe (pure Nothing) (fmap (either (const Nothing) Just) . picture running) (parseURL (site.address <> "/" <> file))

-- | The page that the file of this name is at, unless it was taken back.
pageOf :: Text -> Transaction mode (Maybe Text)
pageOf name = do
    newest <- Kushim.query (Kushim.newest 1 (ofKind ".page" <> Kushim.field "name" name))
    case listToMaybe newest >>= known "page" of
        Nothing -> pure Nothing
        Just page -> (\gone -> if null gone then Just page else Nothing) <$> Kushim.query (ofKind ".page-gone" <> Kushim.field "page" page)

-- | Deletes the page at the link, with all its versions. The file gets another link when it is sent again.
takeBack :: Site -> Ledger -> Text -> IO (Either Text ())
takeBack site ledger link = runExceptT do
    let page = Text.takeWhileEnd (/= '/') link
    own <- lift (Kushim.transact ledger (Kushim.query (Kushim.newest 1 (ofKind ".page" <> Kushim.field "page" page))))
    when (null own) (throwE ("you have sent no page " <> link))
    asking site "DELETE" (page <> "/") ""
    at <- lift now
    void (lift (Kushim.transact ledger (Kushim.append Nothing (newEvent ".page-gone" (("page", page) : timed at) ""))))

asking :: Site -> Method -> Text -> Lazy.ByteString -> ExceptT Text IO ()
asking site method path body = do
    manager <- lift (HTTP.newManager (HTTP.managerSetProxy HTTP.noProxy HTTP.defaultManagerSettings))
    answer <- ExceptT (send 60 manager (site.uploads <> "/" <> path) \request -> request{HTTP.method = method, HTTP.requestBody = HTTP.RequestBodyLBS body})
    unless (answer.status `div` 100 == 2 || method == "DELETE" && answer.status == 404) (throwE ("the server of pages said " <> Text.show answer.status))
