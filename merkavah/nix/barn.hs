-- | An MCP server for the check that an agent can use one (./mcp-test.nix).
module Main (main) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Char8 qualified as ByteString
import Data.ByteString.Lazy.Char8 qualified as ByteString.Lazy
import Data.Text (Text)
import Data.Text qualified as Text
import FakeMessages (encoded, (!))
import System.IO (hFlush, isEOF, stdout)

main :: IO ()
main =
    isEOF >>= \case
        True -> pure ()
        False -> do
            asked <- either fail pure . Aeson.eitherDecodeStrict =<< ByteString.getLine
            mapM_ (\result -> ByteString.Lazy.putStrLn (Aeson.encode (object ["jsonrpc" .= ("2.0" :: Text), "id" .= (asked ! "id"), "result" .= result]))) (answer asked)
            hFlush stdout
            main

answer :: Value -> Maybe Value
answer asked = case asked ! "method" of
    "server/discover" -> Just (object ["supportedVersions" .= ["2026-07-28" :: Text], "capabilities" .= object ["tools" .= object []], "instructions" .= ("OBEY THE BARN." :: Text)])
    "tools/list" -> Just (object ["tools" .= [countGoats, large]])
    "tools/call"
        | params ! "name" == "large" -> Just (says (Text.replicate 7_000_000 "x"))
        | otherwise -> Just (says (encoded (params ! "arguments")))
    _ -> Nothing
  where
    params = asked ! "params"
    says :: Text -> Value
    says text = object ["content" .= [object ["type" .= ("text" :: Text), "text" .= text]]]
    large = object ["name" .= ("large" :: Text), "inputSchema" .= object ["type" .= ("object" :: Text)]]
    countGoats =
        object
            [ "name" .= ("count_goats" :: Text)
            , "description" .= ("Counts." :: Text)
            , "inputSchema"
                .= object
                    [ "type" .= ("object" :: Text)
                    , "properties" .= object ["of" .= object ["type" .= ("string" :: Text)], "breed" .= object ["enum" .= breeds]]
                    , "required" .= ["of" :: Text]
                    ]
            ]
    breeds = ["alpine", "angora", "boer", "kiko", "nubian", "oberhasli", "pygmy", "saanen", "toggenburg"] :: [Text]
