-- | Discord for bots: a ledger that mirrors what happens in its channels, and functions to speak there.
--
-- > let bot = account "discord-token"
-- > _ <- forkIO (mirror bot ledger "discord" >>= print)
-- > withStream (Kushim.follow ledger "discord" "answerer" mempty) \stream -> forever do
-- >     Just Entry{ref, event} <- stream.next
-- >     for_ (happening event) \this -> when (this.what.pings == Just Loud) (void (reply bot this "Yes?" []))
-- >     Kushim.transact ledger (Kushim.mark "answerer" ref)
--
-- The bot needs the privileged intents Message Content and Server Members.
module Haskcord (
    Account (..),
    account,
    GuildID (..),
    ChannelID (..),
    MessageID (..),
    sentAt,
    UserID (..),
    Failure (..),

    -- * Hearing
    mirror,
    module Haskcord.Event,

    -- * Speaking
    module Haskcord.Send,
    Upload (..),
) where

import Haskcord.Event
import Haskcord.Internal.Object (ChannelID (..), GuildID (..), MessageID (..), UserID (..), sentAt)
import Haskcord.Internal.Rest
import Haskcord.Mirror
import Haskcord.Send
