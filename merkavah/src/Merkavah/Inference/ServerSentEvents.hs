-- | The data of each event in a server-sent event stream, which arrives in chunks cut anywhere. Its lines end in LF or CRLF; the stream's @event:@ lines are left out, as the APIs name an event's type in its data.
--
-- Meant to be imported qualified, as @ServerSentEvents@.
module Merkavah.Inference.ServerSentEvents (
    Parser,
    newParser,
    feed,
    finish,
) where

import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.Maybe qualified as Maybe

-- | The line that has begun and the data lines of the event that has.
data Parser = Parser {unfinishedLine :: ByteString.ByteString, dataLines :: [ByteString.ByteString]}

-- | A parser that has seen nothing.
newParser :: Parser
newParser = Parser{unfinishedLine = ByteString.empty, dataLines = []}

-- | The data of the events that the chunk completes, in order.
feed :: ByteString.ByteString -> Parser -> ([ByteString.ByteString], Parser)
feed chunk Parser{unfinishedLine, dataLines} = go (ByteString.Char8.split '\n' (unfinishedLine <> chunk)) dataLines
  where
    go [lastLine] collected = ([], Parser{unfinishedLine = lastLine, dataLines = collected})
    go (line : rest) collected = case stripReturn line of
        "" | not (null collected) -> let (events, parser) = go rest [] in (ByteString.intercalate "\n" (reverse collected) : events, parser)
        content | Just payload <- ByteString.stripPrefix "data:" content -> go rest (dropSpace payload : collected)
        _ -> go rest collected
    go [] collected = ([], Parser{unfinishedLine = ByteString.empty, dataLines = collected})
    stripReturn line = Maybe.fromMaybe line (ByteString.stripSuffix "\r" line)
    dropSpace payload = Maybe.fromMaybe payload (ByteString.stripPrefix " " payload)

-- | The data of the event that the end of the stream completes, if one had begun.
finish :: Parser -> [ByteString.ByteString]
finish parser = fst (feed "\n\n" parser)
