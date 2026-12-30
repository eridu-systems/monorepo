{-# LANGUAGE OverloadedStrings #-}

-- | Tests that the discord-haskell of the bot Scintilla (nixos/scintilla) decodes stickers of any format.
module Main (main) where

import Control.Monad (unless)
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy.Char8 qualified as ByteString.Lazy
import Data.Text qualified as Text
import Discord.Internal.Gateway.EventLoop (decodeFailure)
import Discord.Internal.Types
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
    [file] <- getArgs
    payload <- ByteString.Lazy.readFile file
    case Aeson.eitherDecode payload of
        Right (Dispatch (InternalGuildCreate guild _) _) -> do
            let formats = fmap stickerItemFormatType <$> guildStickers guild
            unless (formats == Just [StickerFormatTypeGIF, StickerFormatTypeOther 99]) (die ("the stickers' formats: " <> show formats))
            unless ((Aeson.toJSON <$> formats) == Just (Aeson.toJSON [4, 99 :: Int])) (die "the formats don't encode as they were")
        other -> die ("not a GUILD_CREATE: " <> show other)
    let logged = decodeFailure (replicate 20000 'e') (ByteString.Lazy.replicate 20000 'p')
    unless (Text.length logged < 500) (die ("a log line of " <> show (Text.length logged) <> " characters"))
