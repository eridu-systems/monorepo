-- | What is on a page, from Chromium's accessibility tree, its frames' included, and how its things are acted on.
module Merkavah.Computer.Browser.Page (ask, page) where

import Control.Monad qualified as Monad
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (catchE, except, throwE)
import Data.Aeson (FromJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Computer.Browser.Accessibility (Node (..), Nodes, nodesOf, thingOf)
import Merkavah.Computer.Browser.Keys (event)
import Merkavah.Computer.Keys (Key (..), Stroke (..))
import Merkavah.Computer.Surface (Doing, Grip (..))
import Merkavah.Computer.Words (Thing (..))
import Merkavah.DevTools (DevTools, result)
import Merkavah.DevTools qualified as DevTools
import System.Timeout qualified as Timeout

-- | Asks a method of the protocol of a session, for 15 seconds at most.
ask :: DevTools -> Maybe Text -> Text -> [Aeson.Types.Pair] -> Doing Aeson.Value
ask devTools session method parameters =
    liftIO (Timeout.timeout 15_000_000 (DevTools.ask devTools session method parameters)) >>= maybe (throwE ("the page is too busy to answer " <> method)) except

-- | The page of the session, given what clicks a pixel and the sessions of the frames that have their own.
page :: DevTools -> ((Int, Int) -> Doing ()) -> Map Text Text -> Text -> Doing (Thing Grip)
page devTools clickAt sessions tab = framed tab [] (pure (0, 0))
  where
    -- Where a frame begins in the window is asked when one of its things is pointed at, as it moves when it is scrolled to.
    framed :: Text -> [Aeson.Types.Pair] -> Doing (Double, Double) -> Doing (Thing Grip)
    framed session frame origin = do
        nodes <- ask devTools (Just session) "Accessibility.getFullAXTree" frame >>= except . result "nodes" >>= pure . nodesOf
        inside <- Map.traverseMaybeWithKey (\element () -> (Just <$> inFrame session element origin) `catchE` const (pure Nothing)) (iframes nodes)
        pure (thingOf inside (gripOf session origin) nodes)
    iframes :: Nodes -> Map Int ()
    iframes nodes = Map.fromList [(element, ()) | Node{role = "Iframe", element = Just element} <- Map.elems nodes]
    inFrame session element origin = do
        node <- ask devTools (Just session) "DOM.describeNode" ["backendNodeId" .= element] >>= except . result "node"
        frame <- except (result @Text "frameId" node)
        let begins = do
                (x, y) <- origin
                (left, top) <- on session element "function() { this.scrollIntoViewIfNeeded(); const box = this.getBoundingClientRect(); return [box.left + this.clientLeft, box.top + this.clientTop] }" []
                pure (x + left, y + top)
        case Map.lookup frame sessions of
            Just own -> framed own [] begins
            Nothing -> framed session ["frameId" .= frame] begins

    gripOf session origin element =
        Grip
            { point
            , click = point >>= maybe (Monad.void (on @Aeson.Value session element "function() { (this.nodeType == 1 ? this : this.element || this.parentElement).click(); return 0 }" [])) clickAt
            , fill = \text ->
                on session element filling [text] >>= \case
                    Filled -> pure ()
                    Focused
                        | Text.null text -> typed (Stroke [] Delete)
                        | otherwise -> mapM_ (typed . Stroke [] . character) (Text.unpack text)
                    Refused why -> throwE why
            }
      where
        point = do
            place <- on session element pointing []
            Monad.forM place \(x, y) -> (\(left, top) -> (round (left + x :: Double), round (top + y))) <$> origin
    character = \case
        '\n' -> Return
        other -> Character other
    typed stroke = Monad.forM_ ["keyDown", "keyUp" :: Text] \kind -> ask devTools (Just tab) "Input.dispatchKeyEvent" (("type" .= kind) : (if kind == "keyUp" then filter ((/= "text") . fst) else id) (event stroke))

    on :: (FromJSON value) => Text -> Int -> Text -> [Text] -> Doing value
    on session element function arguments = do
        object <- ask devTools (Just session) "DOM.resolveNode" ["backendNodeId" .= element] >>= except . result "object" >>= except . result @Text "objectId"
        given <- ask devTools (Just session) "Runtime.callFunctionOn" ["objectId" .= object, "functionDeclaration" .= function, "arguments" .= [Aeson.object ["value" .= argument] | argument <- arguments], "returnByValue" .= True, "userGesture" .= True]
        except (either (const (result "result" given >>= result "value")) (Left . ("the page's scripts are in the way: " <>)) (result "exceptionDetails" given >>= result "exception" >>= result "description"))

-- | What came of putting a text in something: it has it, it has the focus and what it had is selected, or it can't have it.
data Filled = Filled | Focused | Refused Text

instance FromJSON Filled where
    parseJSON = \case
        Aeson.String "filled" -> pure Filled
        Aeson.String "focused" -> pure Focused
        other -> Refused <$> Aeson.withObject "refusal" (Aeson.Types..: "refused") other

-- | The middle of the first of the element's boxes where a pointer meets it, if there is one.
pointing :: Text
pointing =
    "function() {\
    \ const element = this.nodeType == 1 ? this : this.element || this.parentElement;\
    \ element.scrollIntoViewIfNeeded();\
    \ let boxes = [element];\
    \ if (this.nodeType == 3) { const range = document.createRange(); range.selectNodeContents(this); boxes = [range] }\
    \ for (const box of boxes[0].getClientRects()) {\
    \  const x = box.left + box.width / 2, y = box.top + box.height / 2;\
    \  const met = element.getRootNode().elementFromPoint(x, y);\
    \  if (box.width > 1 && box.height > 1 && met && (element.contains(met) || met.contains(element))) return [x, y] }\
    \ return null }"

filling :: Text
filling =
    "function(text) {\
    \ const plain = words => words.trim().replace(/\\s+/g, ' ').toLowerCase();\
    \ const told = () => { for (const kind of ['input', 'change']) this.dispatchEvent(new Event(kind, {bubbles: true})); return 'filled' };\
    \ if (this.disabled || this.readOnly) return {refused: 'it is ' + (this.disabled ? 'disabled' : 'only to be read')};\
    \ this.scrollIntoViewIfNeeded();\
    \ if (this.tagName == 'SELECT') {\
    \  const options = [...this.options], option = options.find(option => plain(option.label) == plain(text));\
    \  if (!option) return {refused: 'it has no choice \"' + text + '\", but ' + options.slice(0, 50).map(option => option.label.trim()).join(', ') + (options.length > 50 ? ', …' : '')};\
    \  option.selected = true; return told() }\
    \ if (this.tagName == 'INPUT' && ['date', 'time', 'month', 'week', 'datetime-local', 'color', 'range'].includes(this.type)) {\
    \  const before = this.value;\
    \  Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value').set.call(this, text);\
    \  if (this.value != text) { this.value = before; return {refused: 'it takes a ' + this.type + ' as ' + ({date: '2026-12-25', time: '18:30', month: '2026-12', week: '2026-W52', 'datetime-local': '2026-12-25T18:30', color: '#ff0000'}[this.type] || 'a number from ' + (this.min || 0) + ' to ' + (this.max || 100))} }\
    \  return told() }\
    \ this.focus();\
    \ if (this.select) this.select(); else getSelection().selectAllChildren(this);\
    \ return 'focused' }"
