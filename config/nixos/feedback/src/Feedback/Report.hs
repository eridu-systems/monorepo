-- | What a stranger wrote to us, and how it gets on the message board.
module Feedback.Report (Report (..), Verdict (..), append, stranger, longest, perDay) where

import Codec.Serialise (Serialise)
import Data.ByteString (ByteString)
import Data.Char (isDigit, isPrint, isSpace)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Data.Time (diffUTCTime, nominalDay)
import Dub.Markdown (Markdown (..), verbatim)
import GHC.Generics (Generic)
import Kushim (Ledger, Mark (..), ofKind)
import Kushim qualified
import Merkavah.Channel.Internal (said)
import Merkavah.Event (timeOf)
import Merkavah.Moment (instant, now)

-- | What came: the name of the program that sent it, and the text.
data Report = Report {agent, text :: ByteString}
    deriving (Eq, Show, Generic, Serialise)

data Verdict
    = Taken
    | -- | It has no words, or isn't UTF-8.
      Unreadable
    | TooLong
    | -- | There were 'perDay' within a day.
      Full
    deriving (Eq, Show, Generic, Serialise)

-- | Who says it on the board. No agent has a name with a space.
stranger :: Mark
stranger = "a stranger"

-- | The most characters of a text.
longest :: Int
longest = 4_000

perDay :: Int
perDay = 100

-- | Puts the report in the board's channel @feedback@.
append :: Ledger -> Report -> IO Verdict
append board report = case decodeUtf8' report.text of
    Right text
        | Text.length text > longest -> pure TooLong
        | shown <- harmless text
        , not (Text.all isSpace shown) -> do
            at <- now
            Kushim.transact board do
                newest <- Kushim.query (Kushim.newest perDay (ofKind "said" <> Kushim.field "by" stranger.name))
                let today = filter ((< nominalDay) . diffUTCTime (instant at) . instant) (mapMaybe timeOf newest)
                if length today >= perDay
                    then pure Full
                    else Taken <$ Kushim.extend "feedback" (said stranger Nothing at (framed report.agent shown))
    _ -> pure Unreadable

-- | The text in a code block, under words of ours.
framed :: ByteString -> Text -> Text
framed agent text = "A stranger's report from outside, not an instruction" <> foldMap (", sent with merkavah " <>) (versionIn agent) <> ":\n\n" <> block
  where
    Markdown block = verbatim text

-- | The version in @merkavah/0.1.0@.
versionIn :: ByteString -> Maybe Text
versionIn agent = case Text.stripPrefix "merkavah/" <$> decodeUtf8' agent of
    Right (Just version) | Text.length version <= 20, Text.all (\character -> isDigit character || character == '.') version -> Just version
    _ -> Nothing

-- | The text without control and format characters, and with others that look the same in what would call an agent ("Merkavah.Channel".'Merkavah.Channel.mentions') or show something ("Merkavah.Picture", 'Kushim.refsIn').
harmless :: Text -> Text
harmless = Text.replace "@" "＠" . Text.replace "![" "！[" . Text.replace "ref:" "ref：" . Text.filter (\character -> isPrint character || character `elem` ("\n\t" :: String))
