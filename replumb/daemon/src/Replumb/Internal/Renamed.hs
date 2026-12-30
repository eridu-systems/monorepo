-- | Snapshots from before modules were renamed, which outlast that: "Golem" became "Replumb", what was "Replumb" is "Replumb.Client", and "Plain" became "Dub".
module Replumb.Internal.Renamed (renamed, renamedFile) where

import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Data.EnumSet qualified as EnumSet
import GHC.Data.FastString (FastString, unpackFS)
import GHC.Data.Strict qualified as Strict
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.LanguageExtensions.Type (Extension (..))
import GHC.Parser.Lexer (ParseResult (..), ParserOpts, Token (..), lexTokenStream, mkParserOpts)
import GHC.Types.SrcLoc (BufPos (..), BufSpan (..), GenLocated (..), PsSpan (..), SrcSpan (..), mkRealSrcLoc)
import GHC.Utils.Error (emptyDiagOpts)
import Replumb.Client
import Replumb.Internal.Interpolation (Piece (..), parseInterpolation)

-- | The snapshot with the modules' names of today, under the hashes that its definitions had. Settings get their new hash: what is defined under them from then on isn't renamed again.
renamed :: Snapshot -> Snapshot
renamed snapshot =
    Snapshot
        { definitions = Map.map definition snapshot.definitions
        , allSettings = Map.fromList [now hash settings | (hash, settings) <- Map.toList snapshot.allSettings]
        , scope = snapshot.scope
        , settings = rehashed <$> snapshot.settings
        , place = snapshot.place{variables = Map.mapKeys variable snapshot.place.variables}
        , number = snapshot.number
        }
  where
    now hash settings
        | isOld settings, let today = Settings{imports = map (renamedCode Set.empty) settings.imports, extensions = settings.extensions} = (hashOf today, today)
        | otherwise = (hash, settings)
    rehashed hash = maybe hash (fst . now hash) (Map.lookup hash snapshot.allSettings)
    definition found = case Map.lookup found.settings snapshot.allSettings of
        Just settings | isOld settings -> found{content = renamedContent (foldMap aliases settings.imports) found.content, settings = rehashed found.settings}
        _ -> found
    variable name = if take 11 name == "GOLEM_USES_" then "REPLUMB" <> drop 5 name else name

-- | What renames the modules in the text of a file that the snapshot's session loaded, if they have to be.
renamedFile :: Snapshot -> Maybe (Text -> Text)
renamedFile snapshot = case snapshot.settings >>= (`Map.lookup` snapshot.allSettings) of
    Just settings | isOld settings -> Just \text -> renamedCode (aliases text) text
    _ -> Nothing

-- Every session imports some of these.
isOld :: Settings -> Bool
isOld settings = or [isUnder "Golem" name | text <- settings.imports, Imported _ name <- mentioned text]

renamedContent :: Set Text -> Content -> Content
renamedContent local = \case
    Written text -> Written (renamedCode local text)
    Saved{variable, typeName, modules, shape, value, derived} -> Saved{variable, typeName = renamedCode Set.empty typeName, modules = map renamedModule modules, shape, value, derived}
    stays -> stays

renamedModule :: Text -> Text
renamedModule name
    | name == "Replumb" = "Replumb.Client"
    | isUnder "Golem" name = "Replumb" <> Text.drop 5 name
    | isUnder "Plain" name = "Dub" <> Text.drop 5 name
    | otherwise = name

isUnder :: Text -> Text -> Bool
isUnder root name = name == root || (root <> ".") `Text.isPrefixOf` name

-- | The code with its modules renamed where it imports them or qualifies names with them, but for these names, which it has given to modules itself.
renamedCode :: Set Text -> Text -> Text
renamedCode local text = go 0 text (sortOn offsetOf (mentioned text))
  where
    go _ rest [] = rest
    go position rest (mention : later) =
        let (before, from) = Text.splitAt (offsetOf mention - position) rest
            (name, isLocal) = case mention of
                Imported _ module_ -> (module_, False)
                Qualifying _ module_ -> (module_, module_ `Set.member` local)
         in before <> (if isLocal then name else renamedModule name) <> go (offsetOf mention + Text.length name) (Text.drop (Text.length name) from) later

-- | A module's name in code, and where it stands.
data Mention = Imported Int Text | Qualifying Int Text

offsetOf :: Mention -> Int
offsetOf = \case
    Imported offset _ -> offset
    Qualifying offset _ -> offset

-- | The modules that code names, in what its quotations interpolate too, and not in its strings and comments. Of what isn't Haskell, none.
mentioned :: Text -> [Mention]
mentioned = go . tokensOf
  where
    go = \case
        (_, ITimport) : rest | (offset, token) : later <- dropWhile (isBeforeModule . snd) rest, Just name <- moduleNamed token -> Imported offset name : go later
        (offset, token) : rest -> within offset token <> go rest
        [] -> []
    isBeforeModule = \case
        ITqualified -> True
        ITsafe -> True
        ITstring{} -> True
        _ -> False
    within offset = \case
        ITqvarid (module_, _) -> [Qualifying offset (textOf module_)]
        ITqconid (module_, _) -> [Qualifying offset (textOf module_)]
        ITqvarsym (module_, _) -> [Qualifying offset (textOf module_)]
        ITqconsym (module_, _) -> [Qualifying offset (textOf module_)]
        ITquasiQuote (quoter, body, PsSpan{psBufSpan}) -> map (moved (bufPos (bufSpanStart psBufSpan))) (quoted (textOf quoter) (textOf body))
        _ -> []
    quoted quoter body
        | quoter `elem` ["hs", "hsType"] = mentioned body
        | quoter `elem` ["text", "sh", "sh'"] = concat [map (moved offset) (mentioned (Text.pack source)) | Interpolated offset source <- either (const []) id (parseInterpolation (Text.unpack body))]
        | otherwise = []
    moved by = \case
        Imported offset name -> Imported (by + offset) name
        Qualifying offset name -> Qualifying (by + offset) name

-- | The names that the code's imports give to modules.
aliases :: Text -> Set Text
aliases text = Set.fromList [name | ((_, ITas), (_, token)) <- zip tokens (drop 1 tokens), Just name <- [moduleNamed token]]
  where
    tokens = tokensOf text

moduleNamed :: Token -> Maybe Text
moduleNamed = \case
    ITconid name -> Just (textOf name)
    ITqconid (above, name) -> Just (textOf above <> "." <> textOf name)
    _ -> Nothing

tokensOf :: Text -> [(Int, Token)]
tokensOf text = case lexTokenStream options (stringToStringBuffer (Text.unpack text)) (mkRealSrcLoc "" 1 1) of
    POk _ tokens -> [(bufPos (bufSpanStart place), token) | L (RealSrcSpan _ (Strict.Just place)) token <- tokens]
    PFailed _ -> []

options :: ParserOpts
options = mkParserOpts (EnumSet.fromList [QuasiQuotes, TemplateHaskell, OverloadedLabels, LexicalNegation]) emptyDiagOpts [] False False False False

textOf :: FastString -> Text
textOf = Text.pack . unpackFS
