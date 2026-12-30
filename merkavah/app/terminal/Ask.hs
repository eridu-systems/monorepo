-- | Asks questions in the terminal.
module Ask (ask) where

import Control.Monad (join, when)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (for_, traverse_)
import Data.List ((!?))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Setup.Asking
import System.Console.Haskeline (InputT, defaultSettings, getInputLine, getPassword, outputStrLn, runInputT)
import System.Exit (exitFailure)
import Text.Read (readMaybe)

-- | Asks until all is answered, and gives what is known of the world then too. Where there is no usual answer, an empty one goes back by a question.
ask :: (world -> Asking world a) -> world -> IO (world, a)
ask asking begun = runInputT defaultSettings (go begun [] Nothing)
  where
    -- before is what was tried last for a secret, if that failed and may do later
    go world answers before = case answered answers (asking world) of
        Answered answer -> pure (world, answer)
        Leave why -> say (why <> " `merkavah init` begins again.") >> liftIO exitFailure
        Do what act -> say what >> liftIO act >>= \change -> go (change world) answers Nothing
        Choose question options -> do
            say ("\n" <> question.asks)
            explain question
            for_ (zip [1 :: Int ..] options) \(number, (option, _)) -> say ("  " <> Text.show number <> "  " <> option.called <> (if Text.null option.about then "" else ", " <> option.about))
            chosen <- numbered (map ((.called) . fst) options)
            go world (answers <> [One chosen]) Nothing
        Tick question options _ -> do
            say ("\n" <> question.asks)
            explain question
            for_ (zip [1 :: Int ..] options) \(number, (option, isTicked)) -> say ("  " <> Text.show number <> "  " <> option.called <> ", " <> option.about <> (if isTicked then " *" else ""))
            chosen <- several (map (\(option, isTicked) -> (option.called, isTicked)) options)
            go world (answers <> [Several chosen]) Nothing
        Write question usual _ -> do
            say ""
            explain question
            line <- line' (getInputLine (prompt question (Just usual)))
            case if Text.null line then usual else line of
                "" -> go world (back answers) Nothing
                answer -> go world (answers <> [One answer]) Nothing
        Hide question secret -> do
            let again = join before
            when (isNothing before) (say "" >> explain question)
            typed <- line' (getPassword (Just '*') (prompt question (if isJust again then Just "the same again" else secret.usual)))
            if
                | Text.null typed, Nothing <- secret.usual, isNothing again -> go world (back answers) Nothing
                | otherwise -> do
                    let given = if Text.null typed then fromMaybe "" again else typed
                    say secret.doing
                    liftIO (secret.try given) >>= \case
                        Right change -> go (change world) answers Nothing
                        Left (Wrong why) -> say why >> go world answers (Just Nothing)
                        Left (Unanswered why) -> say why >> go world answers (Just (Just given))
    back = reverse . drop 1 . reverse
    explain question = say question.about >> traverse_ say question.link
    prompt question usual = Text.unpack (question.asks <> maybe "" (\it -> if Text.null it then "" else " [" <> it <> "]") usual <> ": ")
    -- their numbers, with spaces between
    several names = do
        let ticked = [name | (name, True) <- names]
        typed <- line' (getInputLine ("Numbers" <> (if null ticked then "" else " [those with *]") <> ": "))
        case traverse (\word -> readMaybe (Text.unpack word) >>= (names !?) . subtract 1) (Text.words (Text.replace "," " " typed)) of
            Just [] | not (null ticked) -> pure ticked
            Just chosen@(_ : _) -> pure (map fst chosen)
            _ -> several names
    numbered names = do
        typed <- line' (getInputLine ("1 to " <> show (length names) <> " [1]: "))
        maybe (numbered names) pure (if Text.null typed then names !? 0 else readMaybe (Text.unpack typed) >>= (names !?) . subtract 1)

line' :: InputT IO (Maybe String) -> InputT IO Text
line' getting = getting >>= maybe (say "Nothing more is done. `merkavah init` begins again." >> liftIO exitFailure) (pure . Text.strip . Text.pack)

say :: Text -> InputT IO ()
say = outputStrLn . Text.unpack
