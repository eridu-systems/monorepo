-- | "Merkavah.Attachment" by its old name. It goes with "Merkavah.Here".
module Merkavah.Here.Pictures {-# DEPRECATED "Merkavah.Attachment" #-} (attached, embedded, upload, copied, display, messages) where

import Data.Text (Text)
import Haskcord (Upload)
import Kushim (Ledger)
import Merkavah.Attachment (copied, display, messages)
import Merkavah.Attachment qualified as Attachment
import Merkavah.Me (Me (..))
import Merkavah.Session (current)

attached :: Ledger -> Text -> IO (Text, [Upload])
attached ledger text = current >>= \me -> Attachment.attached me.fileAt ledger text

embedded :: Ledger -> Text -> IO Text
embedded ledger text = current >>= \me -> Attachment.embedded me.fileAt ledger text

upload :: FilePath -> IO Upload
upload path = current >>= \me -> Attachment.upload me.fileAt path
