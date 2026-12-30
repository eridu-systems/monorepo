-- | OpenRouter's public list of models (@GET /api/v1/models@, which takes no key) as a source of 'Metadata', and the rule that finds a model of Merkavah's in it.
--
-- Meant to be imported qualified, as @OpenRouter@.
module Merkavah.Inference.Metadata.OpenRouter (
    Listing,
    decodeListing,
    metadataOf,
) where

import Data.Aeson ((.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Merkavah.Inference.Metadata (CachePricing (..), Metadata (..))
import Merkavah.Inference.Metadata qualified as Metadata
import Text.Regex.TDFA ((=~))

-- | The models the list has, each with what it says of it.
newtype Listing = Listing [Entry]

data Entry = Entry {identifier :: Text.Text, facts :: Metadata}

instance Aeson.FromJSON Entry where
    parseJSON = Aeson.withObject "model" \model -> do
        identifier <- model .: "id"
        window <- model .:? "context_length"
        provider <- model .:? "top_provider"
        maxOutput <- maybe (pure Nothing) (.:? "max_completion_tokens") provider
        reasoning <- model .:? "reasoning"
        named <- maybe (pure Nothing) (.:? "supported_efforts") reasoning
        prices <- model .:? "pricing"
        input <- price prices "prompt"
        cacheRead <- price prices "input_cache_read"
        cacheWriteHour <- price prices "input_cache_write_1h"
        pure
            Entry
                { identifier
                , facts =
                    Metadata
                        { window
                        , maxOutput
                        , efforts = named >>= Metadata.effortsNamed
                        , cachePricing = do
                            (paid, read', written) <- (,,) <$> input <*> cacheRead <*> cacheWriteHour
                            if paid > 0 then Just CachePricing{timeToLive = 3600, writeMultiplier = written / paid, readMultiplier = read' / paid} else Nothing
                        }
                }
      where
        price prices name = maybe (pure Nothing) (\object -> object .:? name >>= traverse rational) prices
        rational :: Text.Text -> Aeson.Types.Parser Rational
        rational text = case Aeson.decodeStrict (Text.Encoding.encodeUtf8 text) of
            Just (Aeson.Number number) -> pure (toRational number)
            _ -> fail ("not a price: " <> Text.unpack text)

-- | Reads the body of the list's response. An entry that doesn't parse is left out.
decodeListing :: ByteString.Lazy.ByteString -> Either String Listing
decodeListing body = do
    entries <- Aeson.eitherDecode body >>= Aeson.Types.parseEither (Aeson.withObject "models" (.: "data"))
    pure (Listing (Maybe.mapMaybe (Aeson.Types.parseMaybe Aeson.parseJSON) (entries :: [Aeson.Value])))

-- | What the list says of a model, by Merkavah's name for it. Its ID there is @vendor/name@, with dots in the version where Merkavah's has dashes (@anthropic/claude-opus-5.5@ is @claude-opus-5-5@), and a variant after a colon (@:batch@). Merkavah's matches when its name does, once the dates the vendors append (@-20260921@), the case, the dots and the variants are set aside, and its vendor does if Merkavah's names one; a name that two vendors have is not matched. A model that isn't matched is unknown.
metadataOf :: Text.Text -> Listing -> Metadata
metadataOf model (Listing entries) = case Map.elems byVendor of
    [candidates] | best : _ <- List.sortOn (Text.any (== ':') . (.identifier)) candidates -> best.facts
    _ -> mempty
  where
    (ourVendor, ourName) = vendorAndName (normalised model)
    byVendor = Map.fromListWith (flip (<>)) [(vendor, [entry]) | entry <- entries, let (vendor, name) = vendorAndName (normalised entry.identifier), name == ourName, Text.null ourVendor || vendor == ourVendor]

vendorAndName :: Text.Text -> (Text.Text, Text.Text)
vendorAndName spelling = case Text.breakOn "/" spelling of
    (name, "") -> ("", name)
    (vendor, name) -> (vendor, Text.drop 1 name)

normalised :: Text.Text -> Text.Text
normalised = withoutDate . Text.replace "." "-" . Text.toLower . Text.takeWhile (/= ':')
  where
    withoutDate spelling = case Text.unpack spelling =~ ("-([0-9]{8}|[0-9]{4}-[0-9]{2}-[0-9]{2})$" :: String) :: (String, String, String) of
        (before, _ : _, _) -> Text.pack before
        _ -> spelling
