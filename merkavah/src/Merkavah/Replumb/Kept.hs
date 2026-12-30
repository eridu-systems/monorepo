-- | What is kept of an agent's Haskell session, so that it is made again after a restart, in a fork, and as it was at any event: what each call changed is on the agent's branch, and each saved value and loaded file is an event of its own that the change names. All of it is in the ledger for good.
module Merkavah.Replumb.Kept (opened, header, Kept (..), kept, changeWritten, changeIn, changing, keepWhole, valuesIn', readValue) where

import Data.Aeson (ToJSON, decodeStrictText)
import Data.Aeson.Text (encodeToLazyText)
import Data.ByteArray.Encoding qualified as Encoding
import Data.ByteString (ByteString)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Text.Lazy qualified as Lazy
import Kushim (Entry (..), Event (..), Ledger, Mark (..), Mode (..), Ref, Transaction, Where (..), ofKind, refsIn, written)
import Kushim qualified
import Merkavah.Event (known, newEvent, ofKinds)
import Replumb.Client (Change (..), Hash, Snapshot (..), apply, empty, valuesIn)

-- | The process at this socket has the session of the branch from now on.
opened :: FilePath -> Event
opened socket = newEvent ".session-opened" [] (Text.pack socket)

-- | The session has what this code imports and defines.
header :: [(Text, Text)] -> Text -> Event
header = newEvent ".session-began"

-- | A session, and which event has each of its values.
data Kept = Kept {snapshot :: Snapshot, values :: Map Hash Ref}

-- | What a call changed in the session, with the bytes of the values and files that it saved, for the header of the call's result.
changeWritten :: Change -> Map Hash ByteString -> [(Text, Text)]
changeWritten change values = [(".session", json change)] <> [(".values", json (Map.map (decodeLatin1 . Encoding.convertToBase Encoding.Base64) values)) | not (Map.null values)]

changeIn :: Entry -> Maybe Change
changeIn entry = known ".session" entry >>= decodeStrictText

-- | Which event has each value that this one does.
valuesIn' :: Entry -> Map Hash Ref
valuesIn' entry = entry.ref <$ valuesOf entry

valuesOf :: Entry -> Map Hash Text
valuesOf entry = maybe Map.empty id (known ".values" entry >>= decodeStrictText)

-- | The events that change the session.
changing :: Where
changing = Where "header ->> '$.\".session\"' IS NOT NULL" []

-- | The session on the branch, as of the event that the transaction looks from.
kept :: Transaction RO Kept
kept = do
    whole <- listToMaybe <$> Kushim.query (Kushim.newest 1 (ofKind ".session-saved"))
    changed <- Kushim.query (foldMap (Kushim.since . (.ref)) whole <> ofKinds ["result", ".session-began"] <> changing)
    let start = maybe empty id (whole >>= decodeStrictText . (.event.text))
        later = sortOn (.number) (filter ((> start.number) . (.number)) (mapMaybe changeIn changed))
        before = Map.fromList [(hash, ref) | Just places <- [whole >>= known ".places" >>= decodeStrictText], (hash, place) <- Map.toList places, ref : _ <- [refsIn place]]
    pure Kept{snapshot = foldl (flip apply) start later, values = foldMap valuesIn' changed <> before}

-- | Appends the whole session, so that the changes before it needn't be read.
keepWhole :: Mark -> Kept -> Transaction RW Ref
keepWhole branch Kept{snapshot, values} = Kushim.extend branch (newEvent ".session-saved" [(".places", json (Map.map written (Map.restrictKeys values (valuesIn snapshot))))] (json snapshot))

readValue :: Ledger -> Hash -> Ref -> IO (Maybe ByteString)
readValue ledger hash ref = do
    entry <- Kushim.transact ledger (Kushim.get ref)
    pure (Map.lookup hash (valuesOf entry) >>= either (const Nothing) Just . Encoding.convertFromBase Encoding.Base64 . encodeUtf8)

json :: (ToJSON value) => value -> Text
json = Lazy.toStrict . encodeToLazyText
