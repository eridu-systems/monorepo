-- | What an agent says to others, for its statements. What is only for Discord or for channels is in "Merkavah.Discord" and "Merkavah.Channel".
module Merkavah.Talk (agents, Listed (..), tell, ask, reply, react, takeBack, conversation) where

import Control.Monad (void)
import Data.List (partition)
import Data.Text (Text)
import Data.Text qualified as Text
import Kushim (Ledger, Mark (..))
import Kushim qualified
import Merkavah.Artifact qualified as Artifact
import Merkavah.Attachment (attached, embedded, messages)
import Merkavah.Channel.Internal qualified as Channel
import Merkavah.Discord.Internal qualified as Discord
import Merkavah.Event (asked)
import Merkavah.Me (Me (..), asMe)
import Merkavah.Moment (now)
import Merkavah.Roster (Listed (..), roster)
import Merkavah.Run qualified as Run
import Replumb.Client (Display)

-- | The other agents on your ledger, for 'tell': those that run, and the ten closed last, which hear you once somebody goes on with them.
agents :: Me -> IO [Listed]
agents me = asMe me \ledger own -> do
    (running, closed) <- partition (.runs) . filter ((/= own.name) . (.name)) <$> roster ledger
    pure (running <> take 10 closed)

-- | Says something to another agent, which wakes it, by its name on your ledger. Files in it are sent along, and @![](mark:tasks)@ is what the mark points at.
tell :: Me -> Mark -> Text -> IO ()
tell me other text = asMe me \ledger own ->
    Kushim.transact ledger (Kushim.lookup other) >>= \case
        Nothing -> ioError (userError ("there is no agent " <> Text.unpack other.name <> ": a person who told you something reads what you write as your answer, and `ask` asks them"))
        Just _ -> embedded me.fileAt ledger text >>= Run.tell ledger other own.name

-- | Asks the people who look after you something. They see it in hk, and the answer comes as a "told".
ask :: Me -> Text -> IO ()
ask me question = asMe me \ledger own -> do
    at <- now
    void (Kushim.transact ledger (Kushim.extend own (asked at question)))

-- | Answers a message in a channel or on Discord, there: the newest that has these words in it, of those that you were shown, or else of the others. @reply me "how much barley" "Nine sacks."@. Files in the text go along.
reply :: Me -> Text -> Text -> IO ()
reply me words' text =
    toMessage
        me
        words'
        (\ledger own message -> attached me ledger text >>= void . uncurry (Discord.reply ledger own message))
        (\ledger own message -> embedded me.fileAt ledger text >>= Channel.reply ledger own message)

-- | Reacts to a message in a channel or on Discord, given as 'reply' takes it: @react me "how much barley" "👍"@, or on Discord with an emoji of the server, @":blob:"@. In a channel it can be any text, with files too, and is said right off the message, not at the channel's end. Whose message it is hears it, and is woken only by its name.
react :: Me -> Text -> Text -> IO ()
react me words' emoji = toMessage me words' (\ledger own message -> Discord.react ledger own message emoji) (\ledger own message -> embedded me.fileAt ledger emoji >>= Channel.react ledger own message)

-- | Takes back a web page that you sent, with all its versions, by its link.
takeBack :: Me -> Text -> IO ()
takeBack me link = asMe me \ledger _ -> do
    site <- me.site >>= maybe (ioError (userError "web pages aren't shared here")) pure
    Artifact.takeBack site ledger link >>= either (ioError . userError . Text.unpack) pure

-- | Shows the conversation that a message in a channel or on Discord is part of, whether you were in it or not, given as 'reply' takes the message, or by the name that a "feed" event has for it: @conversation me "3f9a2c17"@.
conversation :: Me -> Text -> IO Display
conversation me words' = toMessage me words' (\ledger own message -> Discord.around ledger own message >>= messages ledger) (\ledger own message -> Channel.around ledger own message >>= messages ledger)

toMessage :: forall a. Me -> Text -> (Ledger -> Mark -> Discord.Event -> IO a) -> (Ledger -> Mark -> Channel.Message -> IO a) -> IO a
toMessage me words' onDiscord inChannel = asMe me \ledger own -> do
    let among :: (Ledger -> Mark -> Text -> IO (Maybe message)) -> (Ledger -> Mark -> message -> IO a) -> IO a -> IO a
        among look act otherwise' = look ledger own words' >>= maybe otherwise' (act ledger own)
    among (Discord.findShown False) onDiscord
        . among Channel.find inChannel
        -- what it wasn't shown may have the same words
        . among (Discord.find False) onDiscord
        . among Channel.findMissed inChannel
        $ ioError (userError ("there is no message with " <> show words'))
