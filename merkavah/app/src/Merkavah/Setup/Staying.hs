-- | What an agent asks who is to keep running when nobody talks to it, and what is done then: it becomes a service, shut in if the system can.
module Merkavah.Setup.Staying (Staying (..), lookAt, staying, stay) where

import Control.Monad (when)
import Data.Text (Text)
import Merkavah.Setup.Asking
import Merkavah.Setup.Program (Directories (..))
import Merkavah.Setup.Service (Confinement (..), Systemd (..))
import Merkavah.Setup.Service qualified as Service
import System.Directory (createDirectoryIfMissing)
import System.Environment (getEnv)
import System.FilePath ((</>))

data Staying = Staying
    { here :: Directories
    , systemd :: Systemd
    , confinement :: Confinement
    , wantsRule :: Bool
    -- ^ Whether a rule for AppArmor may let the agents be confined, as it was at first.
    , asksPassword :: Bool
    , triedRule :: Bool
    }
    deriving (Eq, Show)

lookAt :: Directories -> IO Staying
lookAt here = do
    systemd <- Service.systemd
    confinement <- if systemd == Available then mapM_ (createDirectoryIfMissing True) [here.configuration, here.private, here.state, here.cache </> "replumb"] >> Service.confinement here else pure Refused
    wantsRule <- if systemd == Available && confinement /= Confined then Service.namespacesForbidden else pure False
    asksPassword <- if wantsRule then Service.asksPassword else pure False
    pure Staying{here, systemd, confinement, wantsRule, asksPassword, triedRule = False}

-- | Starts the service, and gives what to know of it.
stay :: Staying -> IO [Text]
stay known = do
    program <- getEnv "MERKAVAH_PROGRAM"
    lingers <- Service.start known.here program known.confinement
    pure $
        [if lingers then "It starts with this computer." else "It runs while you are logged in. sudo loginctl enable-linger $USER has it start with this computer."]
            <> ["It can use the network, and writes only to its own directories. It doesn't see the rest of your home." | known.confinement == Confined]

-- | Goes on once the agents are kept from the user's files, or may do without.
staying :: Staying -> Asking Staying ()
staying known = do
    when (known.systemd /= Available) (Leave (Service.missing known.systemd))
    when known.wantsRule do
        isWanted <-
            choose
                Question{asks = "May your agent be shut in?", about = "Shut in, it sees and changes only directories of its own, and none of your files. This system lets no program be shut in like that until a rule allows it: a small file, /etc/apparmor.d/merkavah. Writing it takes the password of this computer.", link = Nothing}
                [(Option "Yes, write the rule" "", True), (Option "No" "it could read and change all your files", False)]
        when (isWanted && not known.triedRule) if known.asksPassword then Hide password Hidden{usual = Nothing, doing, try = allowing} else Do doing (const . either (const known{triedRule = True}) ($ known) <$> allowing "")
    when (known.confinement /= Confined) do
        isWanted <-
            choose
                Question{asks = "Start your agent without shutting it in?", about = "This system can't keep it away from your files. It could read and change all of them.", link = Nothing}
                [(Option "Don't start it" "", False), (Option "Start it all the same" "", True)]
        when (not isWanted) (Leave "Your agent stops when you close it, as before.")
  where
    doing = "Writing the rule …"
    password = Question{asks = "Your password", about = "The one that you log in to this computer with. It isn't kept.", link = Nothing}
    allowing typed =
        Service.allowNamespaces typed >>= \case
            Left why -> pure (Left (Wrong ("The rule isn't written: " <> why)))
            Right () -> (\confinement -> Right \before -> before{confinement, triedRule = True}) <$> Service.confinement known.here
