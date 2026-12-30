-- | Hekhal in a window. A program is a configuration, made of the libraries that it is to have pages of:
--
-- > main = hekhal (defaultHekhal <> agents "me" ["@Nammu"] <> startAt "agents")
module Hekhal (
    hekhal,
    windowed,
    module Hekhal.App,
) where

import Control.Monad (join)
import Data.Text.IO qualified as Text
import Facetious qualified
import Hekhal.App hiding (runApp)
import Hekhal.Internal.Look (Look, light)
import Hekhal.Native qualified as Native
import Hekhal.TryWindow (tryWindow)
import Options.Applicative qualified as Options
import System.Directory (XdgDirectory (XdgState), getXdgDirectory)
import System.Environment (lookupEnv)
import System.Exit (die)
import System.FilePath ((</>))

-- | Runs until its window is closed. The fonts are the directory `$HEKHAL_FONTS`. With `--identity` it prints who the user is over facetious, and opens nothing.
hekhal :: Config -> IO ()
hekhal config = join (Options.execParser (Options.info (command Options.<**> Options.helper) mempty))
  where
    command =
        Options.flag' printIdentity (Options.long "identity" <> Options.help "Print your facetious identity, which is no secret")
            Options.<|> Options.flag' (withLook Native.tried tryWindow >>= Text.putStr) (Options.long "try-window" <> Options.help "Open a page to try the window with, and print what draws it and how fast")
            Options.<|> pure (getXdgDirectory XdgState "hekhal" >>= \directory -> windowed (Just directory) config)

-- | The window alone, for a program with a name and arguments of its own. Its past is kept in the directory, if in any.
windowed :: Maybe FilePath -> Config -> IO ()
windowed directory = withLook (Native.hekhal directory)

printIdentity :: IO ()
printIdentity = Facetious.userDirectory >>= Facetious.loadKeyPair . (</> "identity") >>= Text.putStrLn . Facetious.identityToText . Facetious.identity

withLook :: (Look -> Config -> IO result) -> Config -> IO result
withLook opened config = lookupEnv "HEKHAL_FONTS" >>= maybe (die "HEKHAL_FONTS, a directory of fonts, isn't set") (\fonts -> opened (light fonts) config)
