-- | What programs tell of their windows by AT-SPI, as things, and what it can do to them.
module Merkavah.Computer.Screen.Accessibility (Object, windows, middle, press, Put (..), put, focus) where

import Control.Concurrent qualified as Concurrent
import Control.Concurrent.Async qualified as Async
import Control.Monad qualified as Monad
import DBus (BusName, IsVariant, MemberName, ObjectPath, Variant, fromVariant, methodCallBody, methodCallDestination, methodReturnBody, toVariant)
import DBus qualified
import DBus.Client qualified as DBus.Client
import Data.Bits (testBit)
import Data.Char qualified as Char
import Data.Function (on)
import Data.Int (Int32)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word32, Word64)
import Merkavah.Computer.Keys (Key (..), Stroke (..))
import Merkavah.Computer.Words (Kind (..), Thing (..))
import System.Timeout qualified as Timeout
import Text.Read (readMaybe)

-- | Something in a program, by its connection to the bus and its path there.
data Object = Object BusName ObjectPath

-- | The windows of the programs on the bus, by their titles.
windows :: DBus.Client.Client -> IO [(Text, Thing Object)]
windows client = do
    programs <- childrenOf client (Object "org.a11y.atspi.Registry" "/org/a11y/atspi/accessible/root")
    tops <- concat <$> Async.mapConcurrently (childrenOf client) programs
    Maybe.catMaybes <$> Async.mapConcurrently (\top -> liftA2 (,) <$> (Just <$> nameOf client top) <*> thingOf client top) tops

-- | The middle of it in its window, if it is drawn. GTK 4 leaves padding out of its places, so of its things none is known.
middle :: DBus.Client.Client -> Object -> IO (Maybe (Int, Int))
middle client object = do
    program <- ask client object accessible "GetApplication" [] >>= pure . (>>= uncurry reference)
    version <- maybe (pure Nothing) (\one -> property client one "org.a11y.atspi.Application" "Version") program
    toolkit <- maybe (pure Nothing) (\one -> property client one "org.a11y.atspi.Application" "ToolkitName") program
    if (Text.toLower <$> toolkit) == Just "gtk" && maybe False ("4." `Text.isPrefixOf`) version
        then pure Nothing
        else fmap (\(x, y, width, height) -> (x + width `div` 2, y + height `div` 2)) <$> extents client object

extents :: DBus.Client.Client -> Object -> IO (Maybe (Int, Int, Int, Int))
extents client object = Monad.join . fmap drawn <$> ask client object "org.a11y.atspi.Component" "GetExtents" [toVariant (1 :: Word32)]
  where
    drawn :: (Int32, Int32, Int32, Int32) -> Maybe (Int, Int, Int, Int)
    drawn (x, y, width, height)
        | width > 1 && height > 1 && x >= 0 && y >= 0 = Just (fromIntegral x, fromIntegral y, fromIntegral width, fromIntegral height)
        | otherwise = Nothing

-- | Clicks it, if it knows how to.
press :: DBus.Client.Client -> Object -> IO Bool
press client object = do
    count <- property client object "org.a11y.atspi.Action" "NActions"
    names <- mapM (\index -> ask client object "org.a11y.atspi.Action" "GetName" [toVariant index]) [0 .. Maybe.fromMaybe 0 count - 1 :: Int32]
    case List.findIndex (maybe False ((`elem` ["click", "press", "toggle", "jump"]) . Text.toLower)) names of
        Nothing -> do
            role <- roleOf client object
            if role == "combo box" then childrenOf client object >>= anyOf else pure False
        -- A program whose click opens a box may answer only once that is gone.
        Just index -> True <$ ask @Bool client object "org.a11y.atspi.Action" "DoAction" [toVariant (fromIntegral index :: Int32)]
  where
    anyOf = \case
        [] -> pure False
        one : others -> press client one >>= \pressed -> if pressed then pure True else anyOf others

-- | What came of putting a text in something: it is there, these keys choose it, it isn't one of the choices, or it has to be typed.
data Put = There | Chosen [Stroke] | Refused Text | Untold

-- | Puts the text or the number in it in place of what it has, or opens its choices.
put :: DBus.Client.Client -> Object -> Text -> IO Put
put client object text = do
    role <- roleOf client object
    amount <- property @Double client object "org.a11y.atspi.Value" "CurrentValue"
    case (amount, readMaybe (Text.unpack text)) of
        _
            | role == "combo box" ->
                choices client object >>= \case
                    [] -> press client object >> Concurrent.threadDelay 500_000 >> choices client object >>= choose
                    some -> choose some
        (Just _, Just number) -> do
            _ <- ask @Variant client object "org.freedesktop.DBus.Properties" "Set" [toVariant ("org.a11y.atspi.Value" :: Text), toVariant ("CurrentValue" :: Text), toVariant (toVariant (number :: Double))]
            told . (== Just number) <$> property client object "org.a11y.atspi.Value" "CurrentValue"
        _ -> do
            taken <- ask @Bool client object "org.a11y.atspi.EditableText" "SetTextContents" [toVariant text]
            told <$> soon (if taken == Just True then 100 else 0) (maybe False (\now -> now == text || masked now) <$> textOf client object)
  where
    -- A password's text is one sign over and over, which depends on the font.
    masked now = Text.length now == Text.length text && not (Text.any Char.isAlphaNum now) && length (Text.group now) <= 1
    told there = if there then There else Untold
    -- a program may put it there only after it has answered, and hekhal's once it is drawn
    soon :: Int -> IO Bool -> IO Bool
    soon times isThere = isThere >>= \there -> if there || times == 0 then pure there else Concurrent.threadDelay 50_000 >> soon (times - 1) isThere
    choose options = case List.findIndex ((== text) . fst) options of
        Nothing -> pure (Refused ("it has no choice \"" <> text <> "\", but " <> Text.intercalate ", " (map fst options)))
        Just index -> do
            pressed <- press client (snd (options !! index))
            selected <- Maybe.fromMaybe 0 . List.findIndex (`testBit` 23) <$> mapM (statesOf client . snd) options
            pure (if pressed then There else Chosen (replicate (abs (index - selected)) (Stroke [] (if index > selected then ArrowDown else ArrowUp)) <> [Stroke [] Return]))

-- | The name of what says in the program that it is its label.
labelOf :: DBus.Client.Client -> Object -> IO Text
labelOf client object = do
    relations <- Maybe.fromMaybe [] <$> ask client object accessible "GetRelationSet" []
    maybe (pure "") (nameOf client) (Maybe.listToMaybe [label | (relation, labels) <- relations, relation == labelledBy, Just label <- map (uncurry reference) labels])
  where
    labelledBy = 2 :: Word32

-- | What can be chosen in it, whether that is shown or not. GTK 4 has it only once it was opened.
choices :: DBus.Client.Client -> Object -> IO [(Text, Object)]
choices client object = do
    role <- roleOf client object
    children <- childrenOf client object
    if role `elem` ["menu item", "list item"]
        then (\name -> [(name, object)]) <$> labelled object children
        else concat <$> Async.mapConcurrently (choices client) children
  where
    labelled one children = nameOf client one >>= \name -> if Text.null name then Text.unwords <$> mapM (\child -> childrenOf client child >>= labelled child) children else pure name

roleOf :: DBus.Client.Client -> Object -> IO Text
roleOf client object = ask client object accessible "GetRoleName" [] >>= maybe (Maybe.fromMaybe "" . ((`Map.lookup` roles) =<<) <$> ask client object accessible "GetRole" []) pure

-- | AT-SPI's numbers of the roles that something is made of here. A program that uses AccessKit has no names for them.
roles :: Map Word32 Text
roles =
    Map.fromList
        [ (7, "check box")
        , (8, "check menu item")
        , (10, "column header")
        , (11, "combo box")
        , (26, "icon")
        , (29, "label")
        , (32, "list item")
        , (33, "menu")
        , (35, "menu item")
        , (37, "page tab")
        , (40, "password text")
        , (42, "progress bar")
        , (43, "button")
        , (44, "radio button")
        , (45, "radio menu item")
        , (51, "slider")
        , (52, "spin button")
        , (54, "status bar")
        , (55, "table")
        , (56, "table cell")
        , (57, "table column header")
        , (60, "terminal")
        , (61, "text")
        , (62, "toggle button")
        , (65, "tree")
        , (66, "tree table")
        , (73, "paragraph")
        , (79, "entry")
        , (81, "caption")
        , (83, "heading")
        , (88, "link")
        , (90, "table row")
        , (91, "tree item")
        , (116, "static")
        , (130, "switch")
        ]

textOf :: DBus.Client.Client -> Object -> IO (Maybe Text)
textOf client object = ask client object "org.a11y.atspi.Text" "GetText" [toVariant (0 :: Int32), toVariant (-1 :: Int32)]

-- | Gives it the keyboard, and says whether it has it.
focus :: DBus.Client.Client -> Object -> IO Bool
focus client object = do
    _ <- ask @Bool client object "org.a11y.atspi.Component" "GrabFocus" []
    (`testBit` 12) <$> statesOf client object

-- | AT-SPI's states, a bit each.
statesOf :: DBus.Client.Client -> Object -> IO Word64
statesOf client object = foldr (\word above -> above * 2 ^ (32 :: Int) + fromIntegral (word :: Word32)) 0 . Maybe.fromMaybe [] <$> ask client object accessible "GetState" []

-- | It and what is in it, unless it isn't shown.
thingOf :: DBus.Client.Client -> Object -> IO (Maybe (Thing Object))
thingOf client object = do
    states <- statesOf client object
    if not (testBit states showing)
        then pure Nothing
        else do
            (role, own) <- Async.concurrently (roleOf client object) (nameOf client object)
            label <- if Text.null own && role `elem` ["combo box", "text", "entry", "spin button", "password text", "slider"] then labelOf client object else pure ""
            description <- if Text.null own then Maybe.fromMaybe "" <$> property client object accessible "Description" else pure ""
            text <- if testBit states editable || role `elem` ["text", "terminal", "paragraph", "spin button", "password text", "entry"] then Maybe.fromMaybe "" <$> textOf client object else pure ""
            amount <- if role `elem` ["slider", "progress bar"] then maybe "" (Text.pack . show @Double) <$> property client object "org.a11y.atspi.Value" "CurrentValue" else pure ""
            children <- childrenOf client object >>= fmap Maybe.catMaybes . Async.mapConcurrently (thingOf client)
            let kind = kindOf role (testBit states editable) (if Text.null text then amount else text)
                inside = Thing{kind = Block, name = "", states = [], grip = object, children}
                name = Maybe.fromMaybe "" (List.find (not . Text.null) [own, label, description, if isControl kind then says (not . isKept . (.kind)) inside else ""])
                line words' = Thing{kind = Block, name = "", states = [], grip = object, children = [Thing{kind = Plain, name = words', states = [], grip = object, children = []}]}
            rows <- if role `elem` ["table", "tree table", "tree"] then rowsOf client children else pure children
            let states' = [words' | (bit, is, words') <- telling role, testBit states bit == is]
            pure . Just $ case kind of
                -- What it has is the text in it, and its choices are below that while it is open.
                Control "choice"
                    | entries@(_ : _) <- filter isField (concatMap universe children) -> inside{kind = Inline, children = [if Text.null entry.name then entry{name} else entry | entry <- entries]}
                    | otherwise -> inside{kind = Inline, children = inside{kind = Field "choice" (if null children then own else says ((/= Control "item") . (.kind)) inside), name = if null children then "" else own, states = states', children = []} : [inside{children = [item]} | item <- concatMap universe children, item.kind == Control "item"]}
                -- Text that is only read, line by line.
                Block | not (Text.null text) -> inside{children = map line (Text.lines text)}
                -- GTK 4's menu buttons are a button in a button.
                Control _ | [one] <- filter (isControl . (.kind)) children, one.name == Text.unwords (Text.words name) -> one
                _ -> Thing{kind, name = if kind == Plain then " " <> name <> " " else Text.unwords (Text.words name), states = states', grip = object, children = rows}
  where
    editable = 7
    showing = 25
    -- Its texts, but for what is in the things that don't count.
    says counts thing = Text.unwords (Text.words (Text.unwords [part.name | part <- within thing, part.kind == Plain]))
      where
        within part = part : concatMap within (filter counts part.children)
    isKept = \case
        Control _ -> True
        Field _ _ -> True
        _ -> False
    isControl = \case
        Control _ -> True
        _ -> False
    isField = \case
        Thing{kind = Field _ _} -> True
        _ -> False
    universe thing = thing : concatMap universe thing.children
    -- By the bits of AT-SPI's states.
    telling :: Text -> [(Int, Bool, Text)]
    telling role =
        (if role `elem` ["check box", "check menu item", "radio button", "radio menu item", "switch"] then [(4, True, "on"), (4, False, "off")] else [(4, True, "pressed"), (20, True, "pressed")])
            <> [(23, True, "selected"), (10, True, "open"), (24, False, "disabled"), (12, True, "focused")]

kindOf :: Text -> Bool -> Text -> Kind
kindOf role editable value
    | editable || role `elem` ["spin button", "slider", "password text", "entry"] = Field "field" value
    | role `elem` ["label", "static", "heading", "caption", "status bar"] = Plain
    | role == "progress bar" = Field "progress" value
    | role `elem` ["button", "push button", "toggle button", "link", "menu", "menu item", "page tab", "combo box", "list item", "icon", "tree item", "switch", "radio button"] = Control (Maybe.fromMaybe role (lookup role [("push button", "button"), ("toggle button", "button"), ("page tab", "tab"), ("combo box", "choice"), ("list item", "item"), ("tree item", "item"), ("menu item", "item"), ("radio button", "radio")]))
    | role `elem` ["check box", "check menu item", "radio menu item"] = Control "checkbox"
    | role `elem` ["table cell", "table column header", "column header"] = Control "cell"
    | role `elem` ["table row", "row"] = Row
    | otherwise = Block

-- | A table's cells, where they come without their rows, by where they are.
rowsOf :: DBus.Client.Client -> [Thing Object] -> IO [Thing Object]
rowsOf client children
    | all ((== Control "cell") . (.kind)) children = do
        placed <- Async.mapConcurrently (\cell -> (\place -> (maybe 0 (\(_, y, _, _) -> y) place, cell)) <$> extents client cell.grip) children
        pure [Thing{kind = Row, name = "", states = [], grip = first.grip, children = first : map snd rest} | (_, first) : rest <- List.groupBy ((==) `on` fst) (List.sortOn fst placed)]
    | otherwise = pure children

childrenOf :: DBus.Client.Client -> Object -> IO [Object]
childrenOf client object = maybe [] (Maybe.mapMaybe (uncurry reference)) <$> ask client object accessible "GetChildren" []

reference :: String -> ObjectPath -> Maybe Object
reference program path = (`Object` path) <$> DBus.parseBusName program

nameOf :: DBus.Client.Client -> Object -> IO Text
nameOf client object = Maybe.fromMaybe "" <$> property client object accessible "Name"

accessible :: DBus.InterfaceName
accessible = "org.a11y.atspi.Accessible"

property :: (IsVariant value) => DBus.Client.Client -> Object -> DBus.InterfaceName -> Text -> IO (Maybe value)
property client object interface name = (>>= fromVariant) <$> ask @Variant client object "org.freedesktop.DBus.Properties" "Get" [toVariant (Text.pack (DBus.formatInterfaceName interface)), toVariant name]

-- | What it answers, if it does within two seconds.
ask :: (IsVariant value) => DBus.Client.Client -> Object -> DBus.InterfaceName -> MemberName -> [Variant] -> IO (Maybe value)
ask client (Object program path) interface member arguments = do
    answer <- Timeout.timeout 2_000_000 (DBus.Client.call client (DBus.methodCall path interface member){methodCallDestination = Just program, methodCallBody = arguments})
    pure case answer of
        Just (Right given) | value : _ <- methodReturnBody given -> fromVariant value
        _ -> Nothing
