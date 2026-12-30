-- | An agent's branch, made step by step.
module Day (withLedger, clock, asked, answered, saying, thinking, running) where

import Control.Monad (void)
import Data.Aeson (object, (.=))
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time (LocalTime (..), TimeOfDay (..), ZonedTime (..), fromGregorian, utc)
import Kushim (Ledger, Mark, Mode (..), Ref, Transaction)
import Kushim qualified
import Merkavah.Event hiding (answered, asked, running, thinking)
import Merkavah.Event qualified
import Merkavah.Inference (Call (..), Effort (..), Message (..), Part (..), Stop (..), Thought (..), ThoughtForm (..))
import Merkavah.Moment (Moment (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

withLedger :: (Ledger -> IO a) -> IO a
withLedger action = withSystemTempDirectory "pages" \directory -> Kushim.withLedger (directory </> "ledger.db") action

-- | A time on the day that all of this happens on.
clock :: Int -> Int -> Moment
clock hour minute = Moment (ZonedTime (LocalTime (fromGregorian 2026 12 24) (TimeOfDay hour minute 0)) utc)

-- | A request, as it is sent.
asked :: Mark -> Moment -> Transaction RW Ref
asked branch at = Kushim.extend branch (request at "claude" Low [] 0 [])

-- | The end of a whole answer to a request.
answered :: Mark -> Ref -> Moment -> [Message] -> Transaction RW [Ref]
answered branch sent at messages = do
    outputs <- mapM (Kushim.extend branch) (mapMaybe (output sent) messages)
    outputs <$ void (Kushim.extend branch (Merkavah.Event.answered sent at (Stopped Finished) Nothing Nothing))

saying, thinking, running :: Text -> Message
saying text = Assistant [Text text]
thinking text = Thinking Thought{text, form = Full, signature = Nothing}
running code = ToolCall Call{callID = "one", tool = "haskell", arguments = object ["code" .= code]}
