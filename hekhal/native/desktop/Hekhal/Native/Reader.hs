-- | What a window says, for screen readers and other programs, by AccessKit: each pane is a document of "Hekhal.Internal.Heard", whose text is its lines, and has the caret. It is made only while somebody asks. What they ask for is done as if by the mouse.
module Hekhal.Native.Reader (
    Reader,
    open,
    update,
    focused,
) where

import Control.Monad (guard, when)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Word (Word64, Word8)
import Foreign (FunPtr, Ptr, nullPtr, withArray, withArrayLen)
import Foreign.C (CChar, CDouble (..), CFloat (..), CInt (..), CSize (..), CString)
import Hekhal.Internal.Heard (Control (..), Heard (..), Stretch (..), stretchesOf)
import Hekhal.Internal.Native (Input (..), Screen (heard, scene, title))
import Hekhal.Internal.Shape (Fonts, offsets)
import Hekhal.Scene

data Reader = Reader {adapter :: Ptr Adapter, tree :: FunPtr (Ptr () -> IO (Ptr Update))}

data Adapter

data Update

data Node

-- | As the C has them.
data Kind = Window | Document | Article | Paragraphs | Label | TextRun | Hyperlink | Pushed | Checked | Entered
    deriving (Enum)

-- | Given how to see what is shown, if anything is yet, and where to say what is asked for. Threads of AccessKit's do both.
open :: IO (Maybe (Fonts, Screen)) -> ([Input] -> IO ()) -> IO Reader
open shown request = do
    tree <- callback \_ -> shown >>= maybe (pure nullPtr) (uncurry treeOf)
    asked <- asking \node isClick text -> do
        screen <- shown
        written' <- if text == nullPtr then pure Nothing else Just . decodeUtf8Lenient <$> ByteString.packCString text
        for_ (screen >>= placeOf node . snd) \(left, top) -> request case written' of
            Just words' -> [Filled left top words']
            Nothing -> Clicked left top : [Tapped left top | isClick /= 0]
    adapter <- hekhal_reader_open tree asked
    pure Reader{adapter, tree}

-- | Tells a reader, if there is one, that something else is shown.
update :: Reader -> IO ()
update reader = hekhal_reader_update reader.adapter reader.tree

focused :: Reader -> Bool -> IO ()
focused reader = hekhal_reader_focused reader.adapter . fromIntegral . fromEnum

-- | The middle of what it is written in first.
placeOf :: Word64 -> Screen -> Maybe (Double, Double)
placeOf node screen = listToMaybe [(place.left + place.width / 2, place.top + place.height / 2) | (pane, those) <- Map.toList screen.heard, one <- concatMap everything those, nodeID pane one == node, let place = (NonEmpty.head (stretchesOf one)).place]
  where
    everything one = one : concatMap everything (insideOf one)

insideOf :: Heard -> [Heard]
insideOf = \case
    Entry inside -> toList inside
    Paragraph inside -> toList inside
    _ -> []

windowID :: Word64
windowID = 0

paneID :: Int -> Word64
paneID pane = (fromIntegral pane + 1) * 2 ^ (32 :: Int)

-- | It goes by where it begins, so that it is the same wherever it is scrolled to.
nodeID :: Int -> Heard -> Word64
nodeID pane one = idIn pane (NonEmpty.head (stretchesOf one)) case one of
    Entry _ -> 1
    Paragraph _ -> 2
    _ -> 3

runID :: Int -> Stretch -> Word64
runID pane stretch = idIn pane stretch 0

idIn :: Int -> Stretch -> Word64 -> Word64
idIn pane stretch kind = paneID pane + (fromIntegral stretch.item + 1) * 4096 + fromIntegral (min 1023 stretch.before) * 4 + kind

treeOf :: Fonts -> Screen -> IO (Ptr Update)
treeOf fonts screen = do
    tree <- accesskit_tree_update_with_focus (maybe windowID fst focus)
    accesskit_tree_info_new windowID >>= accesskit_tree_update_set_tree_info tree
    window <- node Window
    called accesskit_node_set_label window (if Text.null screen.title then "hekhal" else screen.title)
    for_ panes \(number, pane, those) -> do
        accesskit_node_push_child window (paneID number)
        document <- node Document
        called accesskit_node_set_label document pane.frame.name
        bounds document (pure pane.frame.place)
        filledWith tree number document (paneID number) those
    accesskit_tree_update_push_node tree windowID window
    pure tree
  where
    node = hekhal_node . fromIntegral . fromEnum
    panes = [(number, pane, those) | (number, those) <- Map.toList screen.heard, Just pane <- [Map.lookup number screen.scene.panes]]
    filledWith tree pane parent own those = do
        for_ those \one -> do
            accesskit_node_push_child parent (nodeID pane one)
            pushed tree pane one
        caretIn parent own
        accesskit_tree_update_push_node tree own parent
    pushed tree pane one = do
        made <- node case one of
            Entry _ -> Article
            Paragraph _ -> Paragraphs
            Said _ _ -> Label
            Control (Link _) _ _ -> Hyperlink
            Control Button _ _ -> Pushed
            Control (Checkbox _) _ _ -> Checked
            Field _ _ -> Entered
        bounds made ((.place) <$> stretchesOf one)
        case one of
            Said isWet _ -> when isWet (accesskit_node_set_busy made)
            Control control name _ -> do
                called accesskit_node_set_label made name
                case control of
                    Link address -> called accesskit_node_set_url made address
                    Checkbox isOn -> hekhal_node_checked made (fromIntegral (fromEnum isOn))
                    Button -> pure ()
            Field name _ -> called accesskit_node_set_label made name
            _ -> pure ()
        case insideOf one of
            [] -> do
                for_ (stretchesOf one) \stretch -> do
                    accesskit_node_push_child made (runID pane stretch)
                    lineOf stretch >>= accesskit_tree_update_push_node tree (runID pane stretch)
                caretIn made (nodeID pane one)
                accesskit_tree_update_push_node tree (nodeID pane one) made
            inside -> filledWith tree pane made (nodeID pane one) inside
    -- the caret is in the text that is edited, or else in its pane
    focus = do
        caret <- screen.scene.caret
        (_, _, those) <- listToMaybe [found | found@(number, _, _) <- panes, number == caret.pane]
        let holds stretch = stretch.item == caret.item && stretch.before <= caret.character
            texts one = case insideOf one of
                [] -> [one]
                inside -> concatMap texts inside
            within = [(one, stretch) | one <- concatMap texts those, stretch <- reverse (filter holds (toList (stretchesOf one)))]
        Just case reverse within of
            (one, stretch) : _ -> (case one of Field _ _ -> nodeID caret.pane one; _ -> paneID caret.pane, Just (runID caret.pane stretch, min (caret.character - stretch.before) (sum (map (Text.length . (.text)) stretch.runs))))
            [] -> (paneID caret.pane, Nothing)
    caretIn made own = for_ (focus >>= \(there, caret) -> guard (there == own) *> caret) \(run, character) -> hekhal_node_caret made run (fromIntegral character)
    called set made text = ByteString.useAsCString (encodeUtf8 text) (set made)
    bounds made (first :| others) =
        let places = first : others
         in hekhal_node_bounds made (realToFrac (minimum (map (.left) places))) (realToFrac (minimum (map (.top) places))) (realToFrac (maximum (map (\place -> place.left + place.width) places))) (realToFrac (maximum (map (\place -> place.top + place.height) places)))
    lineOf stretch = do
        made <- node TextRun
        let text = foldMap (.text) stretch.runs
            characters = Text.unpack text
            places = concatMap (placesOf stretch) stretch.runs
            sizes = map (fromIntegral . ByteString.length . encodeUtf8 . Text.singleton) characters :: [Word8]
            -- AccessKit counts to a word's start in a byte
            words' = [at | (at, before, character) <- zip3 [0 .. 255] (' ' : characters) characters, before == ' ', character /= ' '] :: [Word8]
        bounds made (pure stretch.place)
        called accesskit_node_set_value made text
        withArrayLen sizes (accesskit_node_set_character_lengths made . fromIntegral)
        withArray (map (realToFrac . fst) places) (accesskit_node_set_character_positions made (fromIntegral (length places)))
        withArray (map (realToFrac . snd) places) (accesskit_node_set_character_widths made (fromIntegral (length places)))
        withArrayLen words' (accesskit_node_set_word_starts made . fromIntegral)
        pure made
    -- from where the stretch begins; a line break is a character with no width
    placesOf stretch Run{left, style, text} =
        let shown = Text.dropWhileEnd (== '\n') text
            starts = map (left - maybe left (.left) (listToMaybe stretch.runs) +) (offsets fonts style.size style shown)
         in take (Text.length text) (zip starts (zipWith (-) (drop 1 starts) starts) <> repeat (last starts, 0))

foreign import ccall "wrapper" callback :: (Ptr () -> IO (Ptr Update)) -> IO (FunPtr (Ptr () -> IO (Ptr Update)))

foreign import ccall "wrapper" asking :: (Word64 -> CInt -> CString -> IO ()) -> IO (FunPtr (Word64 -> CInt -> CString -> IO ()))

foreign import ccall hekhal_reader_open :: FunPtr (Ptr () -> IO (Ptr Update)) -> FunPtr (Word64 -> CInt -> CString -> IO ()) -> IO (Ptr Adapter)

foreign import ccall hekhal_reader_update :: Ptr Adapter -> FunPtr (Ptr () -> IO (Ptr Update)) -> IO ()

foreign import ccall hekhal_reader_focused :: Ptr Adapter -> CInt -> IO ()

foreign import ccall unsafe hekhal_node :: CInt -> IO (Ptr Node)

foreign import ccall unsafe hekhal_node_checked :: Ptr Node -> CInt -> IO ()

foreign import ccall unsafe accesskit_node_set_url :: Ptr Node -> CString -> IO ()

foreign import ccall unsafe hekhal_node_bounds :: Ptr Node -> CDouble -> CDouble -> CDouble -> CDouble -> IO ()

foreign import ccall unsafe hekhal_node_caret :: Ptr Node -> Word64 -> CSize -> IO ()

foreign import ccall unsafe accesskit_node_push_child :: Ptr Node -> Word64 -> IO ()

foreign import ccall unsafe accesskit_node_set_busy :: Ptr Node -> IO ()

foreign import ccall unsafe accesskit_node_set_label :: Ptr Node -> CString -> IO ()

foreign import ccall unsafe accesskit_node_set_value :: Ptr Node -> Ptr CChar -> IO ()

foreign import ccall unsafe accesskit_node_set_character_lengths :: Ptr Node -> CSize -> Ptr Word8 -> IO ()

foreign import ccall unsafe accesskit_node_set_character_positions :: Ptr Node -> CSize -> Ptr CFloat -> IO ()

foreign import ccall unsafe accesskit_node_set_character_widths :: Ptr Node -> CSize -> Ptr CFloat -> IO ()

foreign import ccall unsafe accesskit_node_set_word_starts :: Ptr Node -> CSize -> Ptr Word8 -> IO ()

foreign import ccall unsafe accesskit_tree_update_with_focus :: Word64 -> IO (Ptr Update)

foreign import ccall unsafe accesskit_tree_info_new :: Word64 -> IO (Ptr Info)

foreign import ccall unsafe accesskit_tree_update_set_tree_info :: Ptr Update -> Ptr Info -> IO ()

foreign import ccall unsafe accesskit_tree_update_push_node :: Ptr Update -> Word64 -> Ptr Node -> IO ()

data Info
