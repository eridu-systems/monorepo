-- | Reading what a server sends without ever holding more than so much of it.
module Merkavah.MCP.Wire (Line (..), linesOf, wholeOf, most) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.IORef (newIORef, readIORef, writeIORef)

-- | How long a message may be: 8 MB.
most :: Int
most = 8_000_000

-- | A line, or the beginning and the end of one that was too long.
data Line = Line ByteString | Overlong ByteString ByteString
    deriving (Eq, Show)

data Reading = Held [ByteString] Int | Dropping ByteString ByteString

-- | The lines of what comes in chunks, without their ends, given how long one may be and what gives the next chunk, or nothing at the end.
linesOf :: Int -> IO ByteString -> IO (IO (Maybe Line))
linesOf longest chunk = do
    left <- newIORef ""
    let next reading = do
            rest <- readIORef left
            new <- if ByteString.null rest then chunk else pure rest
            writeIORef left ""
            case ByteString.Char8.elemIndex '\n' new of
                _ | ByteString.null new -> pure (ended reading)
                Nothing -> next (add new reading)
                Just end -> do
                    writeIORef left (ByteString.drop (end + 1) new)
                    pure (Just (line (add (ByteString.take end new) reading)))
        add new = \case
            Held chunks size
                | size + ByteString.length new <= longest -> Held (new : chunks) (size + ByteString.length new)
                | otherwise -> let held = ByteString.concat (reverse (new : chunks)) in Dropping (ByteString.copy (ByteString.take edge held)) (ByteString.copy (ByteString.takeEnd edge held))
            Dropping beginning end -> Dropping beginning (ByteString.copy (ByteString.takeEnd edge (end <> ByteString.takeEnd edge new)))
        line = \case
            Held chunks _ -> let held = ByteString.concat (reverse chunks) in Line (maybe held id (ByteString.stripSuffix "\r" held))
            Dropping beginning end -> Overlong beginning end
        ended = \case
            Held [] _ -> Nothing
            reading -> Just (line reading)
    pure (next (Held [] 0))
  where
    edge = 2000

-- | All of what comes in chunks, unless it is longer than this.
wholeOf :: Int -> IO ByteString -> IO (Maybe ByteString)
wholeOf longest chunk = go [] 0
  where
    go chunks size
        | size > longest = pure Nothing
        | otherwise = do
            new <- chunk
            if ByteString.null new then pure (Just (ByteString.concat (reverse chunks))) else go (new : chunks) (size + ByteString.length new)
