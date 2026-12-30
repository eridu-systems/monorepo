-- | The calls that an agent made, for its statements.
module Merkavah.Calls (again, againIn, codeOf, outputOf, runInput, stopCall) where

import Control.Applicative ((<|>))
import Control.Monad (filterM, void)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Kushim (Entry (..), Ledger, Mark (..), Ref, ofKind)
import Kushim qualified
import Merkavah.Agent (onBranch)
import Merkavah.Event (callIn, linked, newEvent, stop)
import Merkavah.Me (Me, asMe)
import Merkavah.Replumb (sourceOf)
import Merkavah.Tool (unfinished)
import Merkavah.Word (has, word)
import Replumb.Display (Display)
import Replumb.Introspection (currentInput, runInput)

-- | Stops a statement that is still running, given by the name that its first answer has.
stopCall :: Me -> Text -> IO ()
stopCall me name = asMe me \ledger own -> do
    running <- onBranch ledger own unfinished
    case filter ((== name) . word) (Map.keys running) of
        call : _ -> void (Kushim.transact ledger (Kushim.extend own (stop call)))
        [] -> ioError (userError ("nothing of the name " <> Text.unpack name <> " is running"))

-- | The code of an earlier call: the newest that has these words in its code, or the one of this name. @codeOf me "kodot" >>= runInput . Text.replace "barley" "goose"@ runs it changed, and 'outputOf' gives what it answered.
codeOf :: Me -> Text -> IO Text
codeOf me name = asMe me \ledger own -> snd <$> (calls ledger own >>= earlier name)

-- | What an earlier call answered, found as 'codeOf' finds it.
outputOf :: Me -> Text -> IO Text
outputOf me name = asMe me \ledger own -> do
    (call, _) <- calls ledger own >>= earlier name
    onBranch ledger own (Kushim.query (Kushim.links ".call" call <> ofKind "result")) >>= \case
        [] -> ioError (userError (Text.unpack (word call) <> " has no answer yet"))
        results -> pure (last results).event.text

-- | Runs your last call once more with the second text for the first, which has to be in it once: @again me "barley" "goose"@. For the last value alone there is @it@, as in GHCi.
again :: Me -> Text -> Text -> IO Display
again me = againIn me ""

-- | 'again' for an older call, found as 'codeOf' finds it: @againIn me "kodot" "barley" "goose"@.
againIn :: Me -> Text -> Text -> Text -> IO Display
againIn me name old new = do
    changed <- asMe me \ledger own -> do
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
    withoutLookups code = foldr (\before -> Text.replace (before <> " " <> Text.show name) "") code [function <> agent | function <- ["codeOf", "outputOf", "againIn"], agent <- ["", " me"]]
