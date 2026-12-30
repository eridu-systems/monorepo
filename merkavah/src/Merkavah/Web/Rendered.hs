-- | What @merkavah-windows pages@ answers for a URL, on both ends of its socket.
module Merkavah.Web.Rendered (
    Rendered (..),
    Pass (..),
    Cookie (..),
) where

import Codec.Serialise (Serialise)
import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)

-- | A page once its scripts have run: where it led, the status it came with, its document as HTML, and what the browser would ask its site with now.
data Rendered = Rendered {url :: Text, status :: Int, html :: Text, pass :: Pass}
    deriving (Eq, Show, Generic, FromJSON, ToJSON, Serialise)

-- | What a site that checked a browser knows it by. It lets nobody else through: the cookies hold only for the user agent they were given to.
data Pass = Pass {userAgent :: Text, cookies :: [Cookie]}
    deriving (Eq, Show, Generic, FromJSON, ToJSON, Serialise)

-- | A cookie as the DevTools protocol describes it.
data Cookie = Cookie
    { name :: Text
    , value :: Text
    , domain :: Text
    -- ^ With a dot before it if it holds for the hosts below it too.
    , path :: Text
    , expires :: Double
    -- ^ In seconds since 1970, or negative if it ends with the browser.
    , secure :: Bool
    }
    deriving (Eq, Show, Generic, FromJSON, ToJSON, Serialise)
