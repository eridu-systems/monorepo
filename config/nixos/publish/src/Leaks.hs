-- | What may not be published, found by its shape or by being named in the input private: in a commit's files, their names and its message. It knows only what it is given, so anything told in other words goes by it; that is for "Reader".
module Leaks (
    Secrets (..),
    Leak (..),
    leaksIn,
    shown,
) where

import Control.Monad (unless)
import Data.Aeson ((.:))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (isAlphaNum)
import Data.Foldable (for_)
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Repository
import System.Directory (createDirectory)
import System.FilePath (takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed

-- | What is searched for: words, which count only whole, and values such as addresses and identities, which count anywhere. A kind of thing and what of it there is.
data Secrets = Secrets {words, values :: Map Text [Text]}

instance Aeson.FromJSON Secrets where
    parseJSON = Aeson.withObject "secrets" \secrets -> do
        words' <- secrets .: "words"
        values <- secrets .: "values"
        let blank = [kind | (kind, entries) <- Map.toList (words' <> values), null entries || any (Text.null . Text.strip) entries]
        unless (null blank) (fail ("nothing to look for in " <> show blank))
        if Map.null words' || Map.null values then fail "nothing to look for" else pure Secrets{words = words', values}

-- | A kind of thing and where it is; never the thing.
data Leak = Leak {commit :: Commit, place, kind :: Text}
    deriving (Eq, Ord, Show)

shown :: Leak -> Text
shown leak = Text.take 12 leak.commit <> " " <> leak.place <> ": " <> leak.kind

-- | All that is found in the commits, each of which is looked at by itself, as what a later one removes is still public.
leaksIn :: Repository -> Secrets -> FilePath -> [Commit] -> IO [Leak]
leaksIn repository secrets rules commits = nub . concat <$> traverse leaks commits
  where
    leaks commit = do
        message <- messageOf repository commit
        changed <- changes repository commit
        contents <- traverse (\change -> (Text.pack change.path,) <$> contentOf repository change.blob) changed
        let texts = ("its message", encodeUtf8 message) : ("the names of its files", encodeUtf8 (Text.unlines (map fst contents))) : contents
        keys <- keysIn rules texts
        pure ([Leak{commit, place, kind} | (place, content) <- texts, kind <- named secrets content] <> [Leak{commit, place, kind} | (place, kind) <- keys])

-- | The kinds of what is named in the content, whatever the case. Text of two bytes a letter is read too.
named :: Secrets -> ByteString -> [Text]
named secrets content = [kind | (kind, entries) <- Map.toList secrets.words, any whole entries] <> [kind | (kind, entries) <- Map.toList secrets.values, any anywhere entries]
  where
    texts = map (Text.toLower . decodeUtf8Lenient) (content : [ByteString.filter (/= 0) content | ByteString.elem 0 content])
    anywhere entry = any (Text.toLower entry `Text.isInfixOf`) texts
    whole entry = any (any bounded . Text.breakOnAll (Text.toLower entry)) texts
      where
        bounded (before, from) = edge (Text.takeEnd 2 before) && maybe True (not . isAlphaNum . fst) (Text.uncons (Text.drop (Text.length entry) from))
    -- the n of an escaped line's end is no letter of a word
    edge before = before `elem` ["\\n", "\\t"] || maybe True (not . isAlphaNum . snd) (Text.unsnoc before)

data Finding = Finding {file, rule :: Text}

instance Aeson.FromJSON Finding where
    parseJSON = Aeson.withObject "finding" \finding -> Finding <$> finding .: "File" <*> (finding .: "RuleID" :: Parser Text)

-- | What gitleaks takes for a key or token, by its rules and ours. It skips files by their names, so each has a number for one here, and an archive its ending, by which gitleaks knows to open it.
keysIn :: FilePath -> [(Text, ByteString)] -> IO [(Text, Text)]
keysIn rules texts = withSystemTempDirectory "leaks" \directory -> do
    let files = directory </> "files"
        report = directory </> "report.json"
        numbered = [(show number <> archive place, text) | (number, text@(place, _)) <- zip [0 :: Int ..] (texts <> [(place, ByteString.filter (/= 0) content) | (place, content) <- texts, ByteString.elem 0 content])]
        archive place = concat (take 1 [ending | ending <- [".tar.gz", ".tgz", ".tar.xz", ".tar.bz2", ".tar.zst", ".tar", ".zip", ".7z", ".rar", ".gz", ".xz", ".bz2", ".zst"], Text.pack ending `Text.isSuffixOf` Text.toLower place])
    createDirectory files
    for_ numbered \(name, (_, content)) -> ByteString.writeFile (files </> name) content
    code <- runProcess (setStdout nullStream (setStderr nullStream (proc "gitleaks" ["dir", files, "--config", rules, "--gitleaks-ignore-path", directory, "--no-banner", "--redact", "--ignore-gitleaks-allow", "--max-decode-depth", "3", "--max-archive-depth", "3", "--exit-code", "9", "--report-format", "json", "--report-path", report])))
    unless (code `elem` [ExitSuccess, ExitFailure 9]) (fail ("gitleaks ended with " <> show code))
    findings :: [Finding] <- either fail pure . Aeson.eitherDecodeStrict =<< ByteString.readFile report
    let places = Map.fromList [(name, place) | (name, (place, _)) <- numbered]
        placeOf finding = Map.findWithDefault finding.file (takeFileName (takeWhile (/= '!') (Text.unpack finding.file))) places
    pure [(placeOf finding, "a key or token (" <> finding.rule <> ")") | finding <- findings]
