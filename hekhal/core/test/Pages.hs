-- | Pages for the tests of the cursor.
module Pages (Held (..), thing, fixed, Texts (..)) where

import Data.Text (Text)
import GHC.Generics (Generic)
import Hekhal.Internal.Body qualified as Body
import Hekhal.Internal.Reading (Whole (..))
import Hekhal.Widget (Editable (..), Place, Some (..), Widget (..), each)

-- | A thing that shows another, by its name if it has one.
data Held = Held (Maybe Text) Some
    deriving (Eq)

instance Widget Held where
    shown (Held _ what) = what
    name (Held called _) = called

thing :: (Widget what) => what -> Held
thing = Held Nothing . Some

-- | A page that nothing changes.
fixed :: (Widget value) => value -> Whole
fixed value = whole
  where
    whole = Whole{body = Body.body value, changedBy = const whole}

-- | Texts to edit, one under another.
newtype Texts = Texts {texts :: [Text]}
    deriving (Eq, Generic)

instance Widget (Place Texts) where
    shown page = Some (map Source (each page.texts))
