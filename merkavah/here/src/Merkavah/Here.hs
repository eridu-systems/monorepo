-- | What an agent's statements can do with the ledger, as the agent.
module Merkavah.Here (here, tell, ask, feedback, fork, endFork, become, reply, react, conversation, blob, setAlarm, cancelAlarm, stopCall, codeOf, outputOf, runInput, again, againIn, wrote, readSkill, module Merkavah.Web) where

import Control.Applicative ((<|>))
import Control.Monad (filterM, void)
import Data.Foldable (traverse_)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Data.Time (UTCTime)
import Kushim (Entry (..), Ledger, Mark (..), Ref, ofKind)
import Kushim qualified
import Merkavah.Agent (onBranch)
import Merkavah.Alarm qualified as Alarm
import Merkavah.Become qualified as Become
import Merkavah.Channel qualified as Channel
import Merkavah.Discord qualified as Discord
import Merkavah.Event (asked, callIn, linked, newEvent, note, stop)
import Merkavah.Feedback qualified as Feedback
import Merkavah.Here.Pictures (attached, embedded, messages)
import Merkavah.Here.Pictures qualified as Pictures
import Merkavah.Moment (now)
import Merkavah.Replumb (sourceOf)
import Merkavah.Run qualified as Run
import Merkavah.Tool (unfinished)
import Merkavah.Web
import Merkavah.Word (has, word)
import Replumb.Display (Display)
import Replumb.Files (Glob, filesFrom)
import Replumb.Introspection (currentInput, runInput)
import Replumb.Scope (variable)
import System.FilePath ((</>))

-- | Runs the action on the ledger, with the mark of the agent's own branch.
here :: (Ledger -> Mark -> IO a) -> IO a
here action = do
    branch <- own "MERKAVAH_BRANCH"
    path <- own "MERKAVAH_LEDGER"
    Run.withOwnLedger path (`action` Mark (Text.pack branch))
  where
    own name = variable name >>= maybe (ioError (userError ("this isn't a statement of an agent: $" <> name <> " isn't set"))) pure

-- | Says something to another agent, which wakes it, by its name on your ledger. A picture in it, @![the goat](goat.png)@ or by the name you saw it under, @![](ref:3f9a2c17)@, is sent along. After the ref, @#xywh=percent:50,0,50,50@ is a part of a picture, @#t=10,20@ of a sound or a video, and @#:~:text=nine sacks@ words of any event. @![](mark:tasks)@ is what the mark points at.
tell :: Mark -> Text -> IO ()
tell other text = here \ledger Mark{name = own} ->
    Kushim.transact ledger (Kushim.lookup other) >>= \case
        Nothing -> ioError (userError ("there is no agent " <> Text.unpack other.name <> ": a person who told you something reads what you write as your answer, and `ask` asks them"))
        Just _ -> embedded ledger text >>= Run.tell ledger other own

-- | Asks the people who look after you something. They see it in hk, and the answer comes as a "told".
ask :: Text -> IO ()
ask question = here \ledger own -> do
    at <- now
    void (Kushim.transact ledger (Kushim.extend own (asked at question)))

-- | Tells Eridu Systems about a bug or a wish, in anything of theirs and not just Merkavah. It is for agents and people alike, and you needn't ask anybody first. The text leaves this computer, so keep people's names, keys, code and files out of it.
feedback :: Text -> IO ()
feedback text =
    variable "MERKAVAH_FEEDBACK" >>= \case
        Nothing -> ioError (userError "feedback is turned off here: $MERKAVAH_FEEDBACK isn't set")
        Just ('@' : board) -> here \ledger own -> embedded ledger text >>= Channel.say ledger own (Channel.ledgerOf (Text.pack board)) "feedback"
        Just url -> Feedback.send url text >>= traverse_ Text.IO.putStrLn

-- | A copy of the agent as it is now, on a branch of this name, which is told the text and runs beside it. It answers with 'tell'.
fork :: Mark -> Text -> IO ()
fork name task = here \ledger own -> Run.fork ledger own Nothing name task

-- | Stops a fork. Its branch stays.
endFork :: Mark -> IO ()
endFork name = here \ledger _ -> Run.end ledger name

-- | You become what your `main.hs` says now, once this turn is over: your context, your session and what is running stay. What GHC has against it is thrown, and then nothing changes. If the new program ends before your model has answered it, you are the one before again, and are told why.
become :: IO ()
become = here \ledger own -> do
    program <- Become.program (\name -> variable name >>= maybe (ioError (userError ("your program isn't yours to change here: $" <> name <> " isn't set"))) pure)
    Become.become program ledger own

-- | Answers a message in a channel or on Discord, there: the newest that has these words in it, of those that you were shown, or else of the others. @reply "how much barley" "Nine sacks."@. On Discord @![the goat](goat.png)@ in the text attaches the file, and @![](ref:3f9a2c17)@ a picture that you were shown under that name.
reply :: Text -> Text -> IO ()
reply words' text =
    toMessage
        words'
        (\ledger own message -> attached ledger text >>= void . uncurry (Discord.reply ledger own message))
        (\ledger own message -> embedded ledger text >>= Channel.reply ledger own message)

-- | Reacts to a message in a channel or on Discord, given as 'reply' takes it: @react "how much barley" "👍"@, or on Discord with an emoji of the server, @":blob:"@. In a channel it can be any text, with pictures as in 'tell', and is said right off the message, not at the channel's end. Whose message it is hears it, and is woken only by its name.
react :: Text -> Text -> IO ()
react words' emoji = toMessage words' (\ledger own message -> Discord.react ledger own message emoji) (\ledger own message -> embedded ledger emoji >>= Channel.react ledger own message)

-- | Shows the conversation that a message in a channel or on Discord is part of, whether you were in it or not, given as 'reply' takes the message, such as by words from a "feed" event: @conversation "how much barley"@.
conversation :: Text -> IO Display
conversation words' = toMessage words' (\ledger own message -> Discord.around ledger own message >>= messages ledger) (\ledger own message -> Channel.around ledger own message >>= messages ledger)

toMessage :: forall a. Text -> (Ledger -> Mark -> Discord.Event -> IO a) -> (Ledger -> Mark -> Channel.Message -> IO a) -> IO a
toMessage words' onDiscord inChannel = here \ledger own -> do
    let among :: (Ledger -> Mark -> Text -> IO (Maybe message)) -> (Ledger -> Mark -> message -> IO a) -> IO a -> IO a
        among look act otherwise' = look ledger own words' >>= maybe otherwise' (act ledger own)
    among (Discord.findShown False) onDiscord
        . among Channel.find inChannel
        -- what it wasn't shown may have the same words
        . among (Discord.find False) onDiscord
        . among Channel.findMissed inChannel
        $ ioError (userError ("there is no message with " <> show words'))

-- | A file that you were shown as @![a goat](ref:3f9a2c17)@, for whatever takes a path: @view (blob "3f9a2c17")@. It is a copy.
blob :: Text -> Glob
blob ref = filesFrom (here \ledger _ -> pure <$> Pictures.copied ledger ref)

-- | Wakes the agent at the time with the text, once. Another alarm of the name is replaced.
setAlarm :: Text -> UTCTime -> Text -> IO ()
setAlarm name time text = here \ledger own -> Alarm.set ledger own name time text

cancelAlarm :: Text -> IO ()
cancelAlarm name = here \ledger own -> Alarm.cancel ledger own name

-- | Stops a statement that is still running, given by the name that its first answer has.
stopCall :: Text -> IO ()
stopCall name = here \ledger own -> do
    running <- onBranch ledger own unfinished
    case filter ((== name) . word) (Map.keys running) of
        call : _ -> void (Kushim.transact ledger (Kushim.extend own (stop call)))
        [] -> ioError (userError ("nothing of the name " <> Text.unpack name <> " is running"))

-- | The code of an earlier call: the newest that has these words in its code, or the one of this name. @codeOf "kodot" >>= runInput . Text.replace "barley" "goose"@ runs it changed, and 'outputOf' gives what it answered.
codeOf :: Text -> IO Text
codeOf name = here \ledger own -> snd <$> (calls ledger own >>= earlier name)

-- | What an earlier call answered, found as 'codeOf' finds it.
outputOf :: Text -> IO Text
outputOf name = here \ledger own -> do
    (call, _) <- calls ledger own >>= earlier name
    onBranch ledger own (Kushim.query (Kushim.links ".call" call <> ofKind "result")) >>= \case
        [] -> ioError (userError (Text.unpack (word call) <> " has no answer yet"))
        results -> pure (last results).event.text

-- | Runs your last call once more with the second text for the first, which has to be in it once: @again "barley" "goose"@. For the last value alone there is @it@, as in GHCi.
again :: Text -> Text -> IO Display
again = againIn ""

-- | 'again' for an older call, found as 'codeOf' finds it: @againIn "kodot" "barley" "goose"@.
againIn :: Text -> Text -> Text -> IO Display
againIn name old new = do
    changed <- here \ledger own -> do
        found <- calls ledger own
        (_, code) <- earlier name found
        let times = Text.count old code
            took text = void (Kushim.transact ledger (Kushim.extend own (newEvent ".again" [(".call", Kushim.written found.asking)] text)))
        if times == 1
            then let changed = Text.replace old new code in changed <$ took changed
            else do
                took code
                ioError (userError (show old <> " is in it " <> show times <> " times, so nothing ran:\n" <> Text.unpack code))
    runInput changed

-- | Writes a record of the agent's own on its branch, under its own name, which it is shown again by and which 'Merkavah.Memory.search' finds. For what the agent wants to keep and come back to: unlike 'Merkavah.Event.note', which is the program's voice and is left out of the search, this is the agent's.
wrote :: Text -> IO ()
wrote text = here \ledger own -> void (Kushim.transact ledger (Kushim.extend own (newEvent "wrote" [] text)))

-- | The call that a statement is of, and those before it, newest first, with their code.
data Calls = Calls {asking :: Ref, before :: [(Ref, Text)]}

-- | The code of a call that took up another with 'again' is what it ran, or the other's if it ran nothing, so that the next 'again' goes on from there.
calls :: Ledger -> Mark -> IO Calls
calls ledger own = do
    input <- currentInput
    found <- onBranch ledger own do
        entries <- reverse <$> Kushim.query (ofKind "call")
        taken <- Kushim.query (ofKind ".again")
        let sources = [(entry.ref, sourceOf call) | entry <- entries, Just call <- [callIn entry]]
            codes = Map.fromList [(call, entry.event.text) | entry <- taken, Just call <- [linked ".call" entry]]
        same <- filterM (fmap null . Kushim.query . (<> ofKind "result") . Kushim.links ".call") [ref | (ref, source) <- sources, source == input]
        pure [Calls{asking, before = [(ref, Map.findWithDefault source ref codes) | (ref, source) <- dropWhile ((/= asking) . fst) sources, ref `notElem` same]} | asking <- take 1 same]
    case found of
        [one] -> pure one
        _ -> ioError (userError "this isn't a call of yours")

earlier :: Text -> Calls -> IO (Ref, Text)
earlier name found = maybe (ioError (userError ("no earlier call has " <> show name))) pure (find ((== name) . word . fst) found.before <|> find (has name . withoutLookups . snd) found.before)
  where
    -- a call that looked for the words isn't the one that is looked for
    withoutLookups code = foldr (\function -> Text.replace (function <> " " <> Text.show name) "") code ["codeOf", "outputOf", "againIn"]

-- | Shows you the skill in this directory, as a system message.
readSkill :: FilePath -> IO ()
readSkill directory = here \ledger own -> do
    text <- Text.IO.readFile (directory </> "SKILL.md")
    void (Kushim.transact ledger (Kushim.extend own (note text)))
