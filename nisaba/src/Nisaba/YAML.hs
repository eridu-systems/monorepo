-- | YAML 1.2 as a value, from the events of libyaml.
module Nisaba.YAML (parse) where

import Control.Exception qualified as Exception
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, gets, modify)
import Data.Aeson (Object, Value)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char qualified as Char
import Data.Conduit ((.|))
import Data.Conduit qualified as Conduit
import Data.Conduit.List qualified as Conduit.List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Nisaba.Internal.Number (decimal)
import Numeric qualified
import System.IO.Unsafe qualified as Unsafe
import Text.Libyaml (Event (..), MarkedEvent (..), Style (..), Tag (..), YamlException (..), YamlMark (..))
import Text.Libyaml qualified as Libyaml

-- | The document, or the array of them if there are several. An empty file is null.
parse :: Text -> Either Text Value
parse text =
    eventsOf text >>= evalStateT documents . Reading Map.empty >>= \case
        [] -> Right Aeson.Null
        [document] -> Right document
        several -> Right (Aeson.toJSON several)

eventsOf :: Text -> Either Text [MarkedEvent]
eventsOf text = either (Left . described) Right (Unsafe.unsafePerformIO (Exception.try (Conduit.runConduitRes (Libyaml.decodeMarked (Text.Encoding.encodeUtf8 text) .| Conduit.List.consume))))
  where
    described = \case
        YamlException message -> Text.pack message
        YamlParseException{yamlProblem, yamlContext, yamlProblemMark} -> at yamlProblemMark (Text.pack (unwords (filter (not . null) [yamlProblem, yamlContext])))

at :: YamlMark -> Text -> Text
at mark message = "line " <> Text.pack (show (yamlLine mark + 1)) <> ": " <> message

-- | What the document's anchors name, and the events that are left.
data Reading = Reading {anchors :: Map String Value, events :: [MarkedEvent]}

type Reader = StateT Reading (Either Text)

next :: Reader MarkedEvent
next =
    gets (.events) >>= \case
        [] -> lift (Left "the text ends early")
        event : rest -> event <$ modify \reading -> reading{events = rest}

documents :: Reader [Value]
documents =
    gets (.events) >>= \case
        [] -> pure []
        _ ->
            next >>= \event -> case yamlEvent event of
                EventDocumentStart -> modify (\reading -> reading{anchors = Map.empty}) *> ((:) <$> (next >>= value) <*> documents)
                _ -> documents

-- | The value that starts with the event.
value :: MarkedEvent -> Reader Value
value event = case yamlEvent event of
    EventScalar bytes tag style anchor -> anchored anchor (scalar tag style (Text.Encoding.decodeUtf8Lenient bytes))
    EventSequenceStart _ _ anchor -> elements >>= anchored anchor . Aeson.toJSON
    EventMappingStart _ _ anchor -> entries KeyMap.empty KeyMap.empty >>= anchored anchor . Aeson.Object
    EventAlias name -> gets (Map.lookup name . (.anchors)) >>= maybe (failing event ("unknown alias *" <> Text.pack name)) pure
    _ -> failing event "a value was expected"
  where
    anchored anchor found = found <$ mapM_ (\name -> modify \reading -> reading{anchors = Map.insert name found reading.anchors}) anchor

failing :: MarkedEvent -> Text -> Reader value
failing event = lift . Left . at (yamlStartMark event)

elements :: Reader [Value]
elements =
    next >>= \event -> case yamlEvent event of
        EventSequenceEnd -> pure []
        _ -> (:) <$> value event <*> elements

-- | The rest of a mapping, from its own entries so far and those merged into it (@<<@), which its own replace.
entries :: Object -> Object -> Reader Object
entries own merged =
    next >>= \event -> case yamlEvent event of
        EventMappingEnd -> pure (own <> merged)
        EventScalar "<<" _ Plain _ -> next >>= \from -> value from >>= mergedFrom from >>= entries own . (merged <>)
        EventScalar bytes _ _ _ -> value event *> entry event (Text.Encoding.decodeUtf8Lenient bytes)
        EventAlias _ ->
            value event >>= \case
                Aeson.String key -> entry event key
                _ -> failing event "a key that is no text"
        _ -> failing event "a key that is no text"
  where
    entry event written
        | KeyMap.member key own = failing event ("two keys \"" <> written <> "\"")
        | otherwise = next >>= value >>= \found -> entries (KeyMap.insert key found own) merged
      where
        key = Key.fromText written
    mergedFrom from = \case
        Aeson.Object object -> pure object
        Aeson.Array several -> mconcat <$> traverse (mergedFrom from) (foldr (:) [] several)
        _ -> failing from "<< takes a mapping or several"

-- | A scalar by the core schema of YAML 1.2. Of tags only @!!str@ is read.
scalar :: Tag -> Style -> Text -> Value
scalar tag style text
    | tag == StrTag || style `notElem` [Plain, PlainNoTag] = Aeson.String text
    | text `elem` ["", "~", "null", "Null", "NULL"] = Aeson.Null
    | text `elem` ["true", "True", "TRUE"] = Aeson.Bool True
    | text `elem` ["false", "False", "FALSE"] = Aeson.Bool False
    | Just digits <- Text.stripPrefix "0x" text, Just number <- whole Char.isHexDigit Numeric.readHex digits = number
    | Just digits <- Text.stripPrefix "0o" text, Just number <- whole Char.isOctDigit Numeric.readOct digits = number
    | Just number <- decimal text = Aeson.Number number
    | otherwise = Aeson.String text
  where
    whole :: (Char -> Bool) -> (String -> [(Integer, String)]) -> Text -> Maybe Value
    whole isDigit read' digits = case read' (Text.unpack digits) of
        [(number, "")] | Text.all isDigit digits -> Just (Aeson.toJSON number)
        _ -> Nothing
