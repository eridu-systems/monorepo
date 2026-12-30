{-# OPTIONS_GHC -Wno-orphans #-}

-- | What the session of an agent begins with ("Merkavah.Replumb").
module Merkavah.Session (agent, current, leave) where

import Control.Exception (try)
import Control.Monad (void)
import Data.Foldable (for_)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Kushim (Mark (..))
import Merkavah.Me (Me (..))
import Merkavah.Memory.Search (Around (..), Hit (..))
import Merkavah.Run (withOwnLedger)
import Replumb.Display (Display (..), ToDisplay (..))
import Replumb.Files (Path (..), only, pwd)
import Replumb.Haskell (Name (..), Namespace (Modules))
import Replumb.Introspection (unscope)
import Replumb.REPL.Failure (REPLFailure)
import Replumb.Scope (variable)
import System.FilePath ((</>))

-- | The agent on the branch of the ledger that is here. The paths in its texts begin at a statement's directory.
agent :: FilePath -> Text -> Me
agent place branch = Me{opening = withOwnLedger place, branch = Mark branch, fileAt}
  where
    fileAt path = do
        Path file <- only "attach" (fromString path)
        Path directory <- pwd
        pure (directory </> file)

-- | The agent whose statement this is, for functions that aren't given it.
current :: IO Me
current = agent <$> own "MERKAVAH_LEDGER" <*> (Text.pack <$> own "MERKAVAH_BRANCH")
  where
    own name = variable name >>= maybe (ioError (userError ("this isn't a statement of an agent: $" <> name <> " isn't set"))) pure

-- | Takes these modules out of the session's scope, as far as they are in it.
leave :: [Text] -> IO ()
leave modules = for_ modules \name -> void (try @REPLFailure (unscope (Name (Just Modules) name)))

instance ToDisplay Hit where
    toDisplay hit = pure (Plain (hit.header <> "\n  " <> hit.excerpt))

instance ToDisplay Around where
    toDisplay found = do
        before <- toDisplay found.before
        after <- toDisplay found.after
        pure (Stack ([before, Plain (Text.intercalate "\n  " (found.event.header : Text.lines found.event.text)), after] <> [Plain (Text.intercalate "\n  " ("others of that name:" : map (.header) found.namesakes)) | not (null found.namesakes)]))
