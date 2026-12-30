-- | The minibuffer of an app with a REPL. It has what is typed, its history in a file of its own, its completions and what is known of the chosen one, how many scopes the statements have entered, and how it is drawn. The app runs what `press` says was submitted with `evaluate`.
module Hekhal.Prompt (
    Prompt (minibuffer),
    Event (..),
    Pressed (..),
    Evaluation (..),
    new,
    open,
    enter,
    isOpen,
    close,
    scrolls,
    finish,
    press,
    heard,
    evaluate,
    modeName,
    inserting,
    drawn,
    floatOpen,
    wheel,
    cursorAt,
) where

import Control.Applicative ((<|>))
import Control.Concurrent (forkIO)
import Control.Concurrent.STM qualified as STM
import Control.Monad (void)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Hekhal.Internal.Terminal.Link (Link (..))
import Replumb.Code qualified as Code
import Replumb.Complete qualified as Complete
import Replumb.Completion qualified as Completion
import Replumb.Display (Display)
import Replumb.Display qualified as Display
import Replumb.Files qualified as Files
import Replumb.REPL qualified as REPL
import Replumb.REPL.Failure qualified as REPLFailure
import Replumb.REPL.Statement (ExecResult (..))
import Replumb.Scope qualified as Scope

import Dub.Key (Key, Modifier)
import Hekhal.Cell (textWidth)
import Hekhal.Floating (FloatingWindow (..), drawFloating)
import Hekhal.History qualified as History
import Hekhal.Internal.Message qualified as Message
import Hekhal.Minibuffer (Candidate (Candidate), Minibuffer, Offered (Offered), Outcome (..))
import Hekhal.Minibuffer qualified as Minibuffer
import Hekhal.Terminal.Widget (Widget (..), stack)
import Hekhal.Text (Flow (..), TextWidget (..), textWidget)
import Hekhal.View
import Hekhal.Window (Frame, viewing)
import Hekhal.Window qualified as Window

-- | A minibuffer, if one is open, and what goes with it.
data Prompt = Prompt
    { name :: Text
    , minibuffer :: Maybe Minibuffer
    , scopes :: Int
    -- ^ How many scopes the statements have entered, which a row of arrows before the parenthesis shows.
    , info :: Maybe Text
    -- ^ What is known of the chosen completion, which a float beside the completions shows.
    }

-- | What the prompt's own threads tell it: the candidates for the text that was before the cursor, and what is known of a candidate, by its label.
data Event = Offering Text Offered | Informed Text Text

-- | What a key did: the prompt after it, the statement it submitted, and what it put in a text's register, if it did.
data Pressed = Pressed {prompt :: Prompt, submitted :: Maybe Text, copied :: Maybe Text}

-- | How a statement ended: how many scopes the session is in, where the REPL's directory is, and what it showed, or why it failed.
data Evaluation = Evaluation {depth :: Int, directory :: FilePath, result :: Either Text (Maybe Display)}

-- | A prompt whose history is the app's, which is kept in a file under the name (`Hekhal.History`).
new :: Text -> Prompt
new name = Prompt{name, minibuffer = Nothing, scopes = 0, info = Nothing}

-- | The prompt with a minibuffer opened, whose history is what the file has now, so that the statements of the other windows are in it.
open :: Prompt -> IO Prompt
open = opened Minibuffer.open

-- | 'open', but the minibuffer has no opening parenthesis until one is typed.
enter :: Prompt -> IO Prompt
enter = opened Minibuffer.enter

opened :: ([Text] -> Minibuffer.Minibuffer) -> Prompt -> IO Prompt
opened start prompt = do
    history <- History.load prompt.name
    pure prompt{minibuffer = Just (start history)}

-- | The prompt with its minibuffer closed.
close :: Prompt -> Prompt
close prompt = prompt{minibuffer = Nothing, info = Nothing}

-- | Whether the key, pressed in the minibuffer, scrolls the page under it.
scrolls :: Key -> [Modifier] -> Prompt -> Bool
scrolls key modifiers prompt = not (floatOpen prompt) && isJust (Window.scrollingKey 1 key modifiers . Minibuffer.inputWindow =<< prompt.minibuffer)

-- | Whether a minibuffer is open.
isOpen :: Prompt -> Bool
isOpen prompt = isJust prompt.minibuffer

-- | The prompt after a statement, with as many scopes as the session is in.
finish :: Int -> Prompt -> Prompt
finish depth prompt = prompt{scopes = depth}

-- | The mode of the minibuffer's text, if it is open.
modeName :: Prompt -> Maybe Text
modeName prompt = Minibuffer.modeName <$> prompt.minibuffer

-- | Whether the minibuffer is open and its text is being typed in.
inserting :: Prompt -> Bool
inserting prompt = maybe False (Window.inserting . Minibuffer.inputWindow) prompt.minibuffer

widthIn :: Int -> Prompt -> Int
widthIn free prompt = free - prompt.scopes

-- | The prompt after a key pressed in the minibuffer, which is open, in the width the status line leaves it, on a screen of the height.
press :: (Event -> IO ()) -> REPL.REPL IO -> Int -> Int -> Key -> [Modifier] -> Prompt -> IO Pressed
press post repl free height key modifiers prompt = case prompt.minibuffer of
    Nothing -> pure Pressed{prompt, submitted = Nothing, copied = Nothing}
    Just minibuffer -> case Minibuffer.press (widthIn free prompt) height key modifiers minibuffer of
        Editing edited -> do
            let copied = Window.copiedBetween (Minibuffer.inputWindow minibuffer) (Minibuffer.inputWindow edited)
            prompt' <- informing post prompt prompt{minibuffer = Just edited}
            pure Pressed{prompt = prompt', submitted = Nothing, copied}
        Cancelled -> pure Pressed{prompt = close prompt, submitted = Nothing, copied = Nothing}
        Submitted text -> do
            History.append prompt.name text
            pure Pressed{prompt = close prompt, submitted = Just text, copied = Nothing}
        WantsCompletions before waiting -> do
            void (forkIO (Completion.suggestIn repl (Text.unpack (fromMaybe before (Text.stripPrefix "(" before))) >>= either (const (pure ())) (post . Offering before . offeredFrom)))
            pure Pressed{prompt = prompt{minibuffer = Just waiting}, submitted = Nothing, copied = Nothing}

-- | The prompt after what one of its threads told it.
heard :: (Event -> IO ()) -> Event -> Prompt -> IO Prompt
heard post event prompt = case event of
    Offering before offered -> case prompt.minibuffer of
        Just minibuffer | Minibuffer.typed minibuffer == before -> informing post prompt prompt{minibuffer = Just (Minibuffer.offer offered minibuffer)}
        _ -> pure prompt
    Informed label text
        | fmap (.label) (prompt.minibuffer >>= Minibuffer.selectedCandidate) == Just label -> pure prompt{info = Just text}
        | otherwise -> pure prompt

informing :: (Event -> IO ()) -> Prompt -> Prompt -> IO Prompt
informing post before after = case after.minibuffer >>= Minibuffer.selectedCandidate of
    Just candidate
        | fmap (.label) (before.minibuffer >>= Minibuffer.selectedCandidate) /= Just candidate.label -> do
            void (forkIO (candidate.info >>= maybe (pure ()) (post . Informed candidate.label)))
            pure after{info = Nothing}
        | otherwise -> pure after
    Nothing -> pure after{info = Nothing}

offeredFrom :: Completion.Suggestions -> Offered
offeredFrom suggestions = Offered suggestions.replacing [Candidate (Text.pack candidate.replacement) (Text.pack candidate.label) (fmap describe <$> candidate.detail) candidate.kind | candidate <- suggestions.candidates]

describe :: Completion.Detail -> Text
describe detail = Text.pack detail.signature <> maybe "" (\documentation -> "\n\n" <> Text.pack documentation) detail.doc

-- | Runs the statement in the REPL, stopping it (and its programs) when the window closes or `cancelled` stops waiting, telling the function what it prints as it prints it (with what stops waiting once the statement is stopped), and to which stream (replumb's streamed commands, what the process writes to its standard streams while it is the only statement running, and the value of each expression that a later statement follows), without the parenthesis that the minibuffer opens and closes (so that @(import Data.Char)@, @(a = 2)@ and @(x <- pure 2)@ are what GHCi takes as such), and says how it ended: what it showed, or else the names it bound, but for @it@, which every statement binds.
evaluate :: REPL.REPL IO -> Int -> STM.STM () -> (STM.STM () -> REPL.Stream -> Text -> IO ()) -> Text -> IO Evaluation
evaluate repl statement cancelled printed text = do
    kept <- REPL.inSession repl (Scope.kept :: IO (Maybe Link))
    let stopped = maybe cancelled (\link -> link.closing `STM.orElse` cancelled) kept
    sink <- REPL.textSink statement (printed stopped)
    result <- REPL.withOutput repl sink (REPL.execStatement repl (\_ -> REPL.Runner id) mempty stopped (Code.plain (Text.pack (Completion.withoutParenthesis (Text.unpack text)))))
    depth <- subtract 1 <$> REPL.inSession repl Scope.scopeDepth
    Complete.Path directory <- REPL.inSession repl Files.pwd
    pure Evaluation{depth, directory, result = either (Left . REPLFailure.render) (Right . outcome) result}
  where
    outcome executed =
        executed.shown <|> case filter (/= "it") executed.bound of
            [] -> Nothing
            names -> Just (Display.Plain (Message.boundNames names))

-- | Where the terminal's cursor goes, in a prompt whose minibuffer is open, on a screen with the free width of the status line.
cursorAt :: Int -> Prompt -> Maybe (Int, Int)
cursorAt free prompt = do
    minibuffer <- prompt.minibuffer
    (x, y) <- (frameOf free prompt minibuffer).cursor
    pure (x + prompt.scopes, y)

frameOf :: Int -> Prompt -> Minibuffer -> Frame
frameOf free prompt minibuffer = Minibuffer.inputFrame (widthIn free prompt) (Minibuffer.rowsTaken (widthIn free prompt) minibuffer) minibuffer

-- | Whether the minibuffer's float of candidates is open, which is what the wheel scrolls.
floatOpen :: Prompt -> Bool
floatOpen = maybe False Minibuffer.isCycling . (.minibuffer)

-- | The prompt with its float of candidates scrolled by that many rows, on a screen of the height, with the free width of the status line.
wheel :: (Event -> IO ()) -> Int -> Int -> Int -> Prompt -> IO Prompt
wheel post free height rows prompt = case prompt.minibuffer of
    Just minibuffer -> informing post prompt prompt{minibuffer = Just (Minibuffer.wheel (widthIn free prompt) height rows minibuffer)}
    Nothing -> pure prompt

-- | What is drawn over the app: the completions with what is known of the chosen one beside them, the arrows of the scopes, and the minibuffer, on a screen of the size, with the free width of the status line.
drawn :: Int -> Int -> Int -> Prompt -> [Layer]
drawn free width height prompt = case prompt.minibuffer of
    Nothing -> []
    Just minibuffer ->
        let miniWidth = widthIn free prompt
            completions = Minibuffer.completionFloat miniWidth width height minibuffer
         in [fst (drawFloating floating) | Just floating <- [completions]]
                <> [fst (drawFloating (infoFloat width height floating text)) | Just floating <- [completions], Just text <- [prompt.info]]
                <> [Layer (Rectangle 0 0 prompt.scopes 1) [[Span plainStyle (Text.replicate prompt.scopes "→")]] | prompt.scopes > 0]
                <> [Layer (Rectangle prompt.scopes 0 miniWidth (Minibuffer.rowsTaken miniWidth minibuffer)) (Minibuffer.withSuggestion miniWidth minibuffer (frameOf free prompt minibuffer))]

infoFloat :: Int -> Int -> FloatingWindow -> Text -> FloatingWindow
infoFloat width height completions raw =
    FloatingWindow
        { title = ""
        , rectangle = Rectangle left completions.rectangle.top boxWidth (min (height - completions.rectangle.top) (length (Text.lines text) + 2 + wrapped))
        , tree = stack True [Leaf (textWidget Wrapped False text){gutter = 0}]
        , cursor = viewing
        }
  where
    text = Text.map (\c -> if c == '\t' then ' ' else c) (Text.replace "\r\n" "\n" raw)
    left = completions.rectangle.left + completions.rectangle.width
    boxWidth = max 12 (min 60 (width - left))
    wrapped = sum [textWidth row `div` max 1 (boxWidth - 4) | row <- Text.lines text]
