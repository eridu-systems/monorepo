-- | Brings main to the public repository: by hand, all that isn't there yet, once somebody has read it; and then by itself, each commit that is live, if neither the check nor the reader has anything against it.
module Publish (
    Publisher (..),
    prepare,
    prepareAsOne,
    publish,
    tick,
) where

import Control.Exception (SomeAsyncException, SomeException, displayException, fromException, tryJust)
import Control.Monad (unless, when)
import Data.IORef
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Text.IO
import Leaks (Leak, shown)
import Repository
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import Text.Read (readMaybe)

data Publisher = Publisher
    { repository :: Repository
    , state :: FilePath
    -- ^ The directory of what was judged.
    , leaks :: [Commit] -> IO [Leak]
    , reads :: Commit -> IO [Text]
    -- ^ What the reader has against a commit.
    , tell :: Text -> IO ()
    }

-- | What was found of a commit. A refusal stays: asking again until the answer is another would be no check.
data Judged = Passed | Held Text
    deriving (Show, Read)

-- | The public commit of main's newest, and what the check finds in all that would go with it.
prepare :: Publisher -> IO (Commit, [Leak])
prepare publisher = do
    newest <- create publisher.repository >> fetch publisher.repository
    commit <- anchor publisher.repository >>= maybe (asOne publisher.repository "Eridu Systems' software, and the configuration of its machines" newest) (\start -> made publisher.repository start newest)
    checked publisher commit

-- | The same with all that isn't public yet in one commit with this message: the way on when one of main's own may never be public.
prepareAsOne :: Publisher -> Text -> IO (Commit, [Leak])
prepareAsOne publisher message = do
    newest <- create publisher.repository >> fetch publisher.repository
    asOne publisher.repository message newest >>= checked publisher

checked :: Publisher -> Commit -> IO (Commit, [Leak])
checked publisher commit = (commit,) <$> (unpublished publisher.repository commit >>= publisher.leaks)

-- | Sends this commit, which 'prepare' made and somebody has read, and nothing newer. The check is run again, as it may know more by now.
publish :: Publisher -> Commit -> IO ()
publish publisher commit = do
    found <- unpublished publisher.repository commit >>= publisher.leaks
    unless (null found) (fail (unlines ("not published:" : map (Text.unpack . shown) found)))
    send publisher.repository commit

-- | Looks once at what is live, and publishes what may be. What holds a commit is told once, and so is what keeps failing, the third time in a row that it does.
tick :: Publisher -> IORef Int -> IO ()
tick publisher failures =
    tryJust failure (create publisher.repository >> fetch publisher.repository >>= onwards) >>= \case
        Right () -> writeIORef failures 0
        Left why -> do
            count <- atomicModifyIORef' failures \before -> (before + 1, before + 1)
            when (count == 3) (publisher.tell ("Nothing is published for now: " <> Text.pack why))
  where
    -- a program's failure too, which isn't an IOException
    failure why
        | Just (_ :: SomeAsyncException) <- fromException why = Nothing
        | otherwise = Just (displayException (why :: SomeException))
    onwards newest =
        anchor publisher.repository >>= \case
            Nothing -> pure ()
            Just start -> made publisher.repository start newest >>= unpublished publisher.repository >>= go
    go = \case
        [] -> pure ()
        commit : later ->
            judged publisher commit >>= \case
                Held _ -> pure ()
                Passed -> do
                    grows <- follows publisher.repository commit
                    when grows (send publisher.repository commit)
                    go later

judged :: Publisher -> Commit -> IO Judged
judged publisher commit = do
    createDirectoryIfMissing True publisher.state
    known <- doesFileExist file
    before <- if known then readMaybe . Text.unpack <$> Text.IO.readFile file else pure Nothing
    maybe judge pure before
  where
    file = publisher.state </> Text.unpack commit
    judge = do
        found <- map shown <$> publisher.leaks [commit]
        unread <- map (<> ": not text, so somebody has to look at it") <$> binaries publisher.repository commit
        against <- if null (found <> unread) then publisher.reads commit else pure []
        let why = found <> unread <> against
            now = if null why then Passed else Held (Text.unlines why)
        unless (null why) do
            subject <- Text.takeWhile (/= '\n') <$> messageOf publisher.repository commit
            publisher.tell (Text.unlines (["The public commit " <> commit <> " (" <> subject <> ") is held, and all after it:"] <> why <> ["If it may go as it is: publish " <> commit <> ". If not: publish --show --as-one MESSAGE, once main has it mended."]))
        now <$ Text.IO.writeFile file (Text.pack (show now))
