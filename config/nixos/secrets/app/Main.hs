-- | The proxy that puts the real secrets in the place of agents' fakes, and the operator's command for them.
module Main (main) where

import Control.Concurrent.Async (race_)
import Control.Exception (bracket, bracket_, try)
import Control.Monad (join)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import Data.X509.CertificateStore (readCertificateStore)
import GHC.Conc (setUncaughtExceptionHandler)
import Network.HTTP.Client (Proxy (Proxy))
import Network.Socket
import Network.Socket.ByteString (sendAllTo)
import Options.Applicative hiding (hidden, value)
import System.Environment (lookupEnv)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (hFlush, hIsTerminalDevice, hSetEcho, stdin, stdout)
import System.IO.Error (ioeGetErrorType)
import System.Posix.Files (setFileMode)

import Authority
import Operator
import Proxy
import Secret (Place, placeText, readPlace)
import Store

main :: IO ()
main = join (customExecParser (prefs showHelpOnEmpty) (info (commands <**> helper) (progDesc "Secrets that agents only have fakes of.")))

commands :: Parser (IO ())
commands =
    hsubparser $
        command "add" (info (adding <$> name <*> some site <*> some place <*> some user) (progDesc "Add or replace one; its value is asked for, or read from stdin"))
            <> command "remove" (info (tell . Remove <$> name) (progDesc "Remove one"))
            <> command "list" (info (pure (tell List)) (progDesc "List them, without their values"))
            <> command "serve" (info (serve <$> number "PORT" <*> number "SQUID-PORT" <*> path "STATE" <*> path "RUNTIME" <*> path "CERTIFICATES") (progDesc "Run the proxy, which goes out through squid alone"))
  where
    name = strArgument (metavar "NAME" <> help "The environment variable that agents find it in")
    site = strOption (long "site" <> metavar "HOST" <> help "An exact host name")
    place = option (maybeReader (readPlace . Text.pack)) (long "place" <> metavar "PLACE" <> help "`header NAME`, `form /PATH FIELD` or `json /PATH FIELD`")
    user = strOption (long "for" <> metavar "USER" <> help "The Unix user of an agent")
    number :: (Read a) => String -> Parser a
    number = argument auto . metavar
    path = strArgument . metavar

adding :: Text -> [Text] -> [Place] -> [Text] -> IO ()
adding name sites places users = do
    asked <- hIsTerminalDevice stdin
    value <- if asked then hidden Text.IO.getLine else Text.dropWhileEnd (`elem` ['\r', '\n']) <$> Text.IO.getContents
    tell (Add New{name, value, sites, places, users})
  where
    hidden read' = do
        putStr "value: " >> hFlush stdout
        bracket_ (hSetEcho stdin False) (hSetEcho stdin True >> putStrLn "") read'

-- | Asks the proxy, and prints the secrets that there are then.
tell :: Command -> IO ()
tell asked =
    try (ask (operatorSocket "/run/secrets-proxy") asked) >>= \case
        Left failure -> die ("secret: the proxy can't be asked: " <> show (ioeGetErrorType failure))
        Right Nothing -> die "secret: the proxy's answer can't be read"
        Right (Just (Left refused)) -> die ("secret: " <> Text.unpack refused)
        Right (Just (Right known)) -> for_ known \secret ->
            Text.IO.putStrLn (secret.name <> ": at " <> listed secret.sites <> ", in " <> listed (placeText <$> secret.places) <> ", for " <> listed secret.users)
  where
    listed = Text.intercalate ", "

operatorSocket :: FilePath -> FilePath
operatorSocket runtime = runtime </> "operator.sock"

serve :: Int -> Int -> FilePath -> FilePath -> FilePath -> IO ()
serve port squid state runtime certificates = do
    setUncaughtExceptionHandler sayKind
    store <- openStore (state </> "secrets.json")
    authority <- openAuthority (state </> "authority.pem")
    trusted <- maybe (die "there are no certificates") pure =<< readCertificateStore certificates
    usual <- ByteString.readFile certificates
    publish (runtime </> "authority.pem") (certificatePEM authority)
    publish (runtime </> "certificates.pem") (usual <> "\n" <> certificatePEM authority)
    serveOperator store (operatorSocket runtime)
        `race_` runProxy
            Configuration
                { port
                , squid = Proxy "127.0.0.1" squid
                , trusted
                , authority
                , secrets = secrets store
                , whenReady = lookupEnv "NOTIFY_SOCKET" >>= mapM_ notify
                }

publish :: FilePath -> ByteString -> IO ()
publish path content = ByteString.writeFile path content >> setFileMode path 0o644

notify :: FilePath -> IO ()
notify path = bracket (socket AF_UNIX Datagram defaultProtocol) close \systemd -> sendAllTo systemd "READY=1" (SockAddrUnix path)
