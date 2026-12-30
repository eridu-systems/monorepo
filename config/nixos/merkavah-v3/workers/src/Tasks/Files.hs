-- | The files that a text shows or links to, which go with it from ledger to ledger.
module Tasks.Files (kept, whole, carry) where

import Control.Exception (Handler (..), IOException, catches)
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.Text qualified as Text
import Kushim (Ledger, Transaction)
import Kushim qualified
import Merkavah.Here.Pictures (embedded)
import Merkavah.Picture (completed, link, linking, targetText)
import Merkavah.Pointing (carried, pointed)
import Replumb.Files (FilesFailure)

-- | The text with the files that it shows by their absolute paths in the ledger. One that can't be read stays a path.
kept :: Ledger -> Text -> IO Text
kept ledger = linking \words' target ->
    let written = link words' target
     in if "/" `Text.isPrefixOf` target
            then embedded ledger written `catches` [Handler \(_ :: IOException) -> pure written, Handler \(_ :: FilesFailure) -> pure written]
            else pure written

-- | The text as another ledger can have it: with whole refs, also in links, @[formulas](ref:3f9a2c17)@.
whole :: Ledger -> Text -> IO Text
whole ledger text = Kushim.transact ledger (linked text >>= pointed)

linked :: Text -> Transaction mode Text
linked text = case Text.breakOn "](ref:" text of
    (_, "") -> pure text
    (before, found) -> do
        let (target, after) = Text.break (`elem` (")\n" :: String)) (Text.drop 2 found)
        there <- completed target
        ((before <> "](" <> maybe target targetText there) <>) <$> linked after

-- | Puts what the text shows, whose refs are 'whole', from the first ledger into the second.
carry :: Ledger -> Ledger -> Text -> IO ()
carry from to text = do
    (files, seen) <- Kushim.transact from (carried text)
    Kushim.transact to (traverse_ Kushim.include files >> traverse_ (Kushim.append Nothing) seen)
