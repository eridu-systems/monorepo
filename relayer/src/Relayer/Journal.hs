-- | The line that the server's journal has for each request that a CLI was asked: how long its parts took, how large it was and what it used, or why it failed, and nothing of what it says.
--
-- Meant to be imported qualified, as @Journal@.
module Relayer.Journal (
    Answered (..),
    line,
    Failed (..),
    failedLine,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Numeric qualified
import Relayer.Facts qualified as Facts
import Relayer.Session qualified as Session

-- | A request that was answered. Its times are in seconds since it came: when it was read, when a session had its conversation, when the answer's first event went out and when its last did.
data Answered = Answered
    { model :: Text
    , account :: Text
    , bytes :: Int
    , messages :: Int
    , origin :: Session.Origin
    , read :: Double
    , ready :: Double
    , firstEvent :: Double
    , done :: Double
    , usage :: Facts.Usage
    , generation :: Maybe Session.Generation
    , stopReason :: Text
    }

-- | The request in one line.
line :: Answered -> Text
line answered =
    Text.intercalate
        ", "
        ( [ asked answered.model answered.account answered.bytes answered.messages
          , "read at " <> seconds answered.read
          , (case answered.origin of Session.Held -> "held session"; Session.Seeded -> "new session"; Session.Sessionless -> "no session") <> " at " <> seconds answered.ready
          , "first event at " <> seconds answered.firstEvent
          , "done at " <> seconds answered.done
          ]
            <> foldMap generated answered.generation
            <> [ "tokens " <> count (round (answered.usage.input + answered.usage.cacheWrite)) <> " new " <> count (round answered.usage.cacheRead) <> " cached " <> count (round answered.usage.output) <> " out"
               , answered.stopReason
               ]
        )
  where
    generated Session.Generation{firstToken, writing, thoughts} = ["model's first token after " <> seconds firstToken, "written in " <> seconds writing, count thoughts <> " tokens of thought"]

-- | A request that an account failed: the time is in seconds since it came, the status and the message are the client's, if no other account answers it.
data Failed = Failed
    { model :: Text
    , account :: Text
    , bytes :: Int
    , messages :: Int
    , failedAt :: Double
    , status :: Int
    , message :: Text
    }

-- | The failure in one line.
failedLine :: Failed -> Text
failedLine failed =
    asked failed.model failed.account failed.bytes failed.messages
        <> (", failed at " <> seconds failed.failedAt <> " with " <> count failed.status <> ": " <> Text.unwords (Text.words failed.message))

asked :: Text -> Text -> Int -> Int -> Text
asked model account bytes messages = model <> " on " <> account <> ": " <> decimals 2 (fromIntegral bytes / 1e6) <> " MB, " <> count messages <> " messages"

seconds :: Double -> Text
seconds time = decimals 2 time <> " s"

decimals :: Int -> Double -> Text
decimals places number = Text.pack (Numeric.showFFloat (Just places) number "")

count :: Int -> Text
count = Text.pack . show
