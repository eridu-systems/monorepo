-- | Input taken apart as GHC's lexer and parser take it, item by item: GHC's parser says where each item ends, so an error is GHC's, at the line and column of the input.
--
-- The input is the body of a module that has no header: its items are separated by semicolons, written or made by layout at the column of the first token. The parser runs on what is left of the input as an import, a statement or a declaration, and if it stops at a top-level semicolon the item ends there; GHC applies the rule that a parse error closes a layout block, not this module. A declaration splice is one only when written @$(…)@; any other expression is a statement. A module with a header is an item, and takes the rest of the input. A line that starts with a colon is a command, and goes to the end of the line; the @:{@ and @:}@ that GHCi wants around input of many lines are passed over. Comments between items go with the item after them, so that a doc comment stays with its declaration.
module Replumb.Internal.REPL.Input (
    Cursor,
    Item (..),
    Parsed (..),
    Rejected (..),
    cursor,
    next,
    itemsOf,
    endedEarly,
    nesting,
) where

import Control.Monad (replicateM_)
import Data.Char qualified as Char
import Data.Either qualified as Either
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Text qualified as Text
import GHC qualified
import GHC.Data.Strict qualified as Strict
import GHC.Data.StringBuffer qualified as GHC (stringToStringBuffer)
import GHC.Parser qualified as Parser (parseDeclaration, parseHeader, parseImport, parseStmt)
import GHC.Parser.Errors.Types qualified as GHC (PsMessage)
import GHC.Parser.Lexer qualified as GHC (P, PState (..), ParseResult (PFailed, POk), ParserOpts, Token (..), getPsMessages, initParserState, lexTokenStream, lexer, unP)
import GHC.Parser.PostProcess.Haddock qualified as Haddock (addHaddockToModule)
import GHC.Types.Error qualified as GHC (Messages, isEmptyMessages, unionMessages)
import GHC.Types.SrcLoc qualified as GHC (BufPos (..), PsLoc (..), advanceSrcLoc, mkRealSrcLoc, mkRealSrcSpan, psRealSpan, realSrcSpanEnd, realSrcSpanStart)
import GHC.Utils.Outputable qualified as GHC (text)
import Replumb.Internal.Diagnostic (syntaxError)
import Replumb.Internal.Nesting qualified as Nesting
import Replumb.Message qualified as Message

-- | Where the rest of the input starts, and the column its items start at.
data Cursor = Cursor {margin :: Int, location :: GHC.RealSrcLoc, remaining :: String}

-- | What an item is, as GHC's parser has it. A colon command is for its caller to take apart.
data Parsed
    = ParsedImport (GHC.LImportDecl GHC.GhcPs)
    | ParsedStatement (GHC.GhciLStmt GHC.GhcPs)
    | -- | With its doc comments, which are declarations of their own to GHC.
      ParsedDeclaration [GHC.LHsDecl GHC.GhcPs]
    | ParsedModule GHC.ModuleName
    | ParsedCommand

-- | An item: the line it starts at, its source, what it is, and whether input follows it. A source of many lines keeps the column that the item starts at, so that it reads as typed.
data Item = Item {line :: Int, source :: String, parsed :: Parsed, more :: Bool}

-- | An item that GHC doesn't take: the line it starts at, its source up to the line that GHC stopped at, and GHC's messages, at places in the whole input.
data Rejected = Rejected {line :: Int, source :: String, messages :: GHC.Messages GHC.PsMessage}

data Outcome a
    = Took a
    | Stopped {at :: GHC.RealSrcLoc, atSemicolon :: Bool, failure :: GHC.Messages GHC.PsMessage}
    deriving (Functor)

data First = NoToken | Unlexable | Token GHC.RealSrcLoc GHC.Token

-- | The cursor at the start of the input.
cursor :: GHC.ParserOpts -> String -> Cursor
cursor options remaining = Cursor{margin, location, remaining}
  where
    location = GHC.mkRealSrcLoc "<interactive>" 1 1
    margin = case firstToken options location remaining of
        Token place _ -> GHC.srcLocCol place
        _ -> 1

-- | The items of the input, in order, under the same options throughout, up to the one that GHC doesn't take, which ends them.
itemsOf :: GHC.ParserOpts -> String -> [Either Rejected Item]
itemsOf options input = go (cursor options input)
  where
    go from = case next options from of
        Left rejected -> [Left rejected]
        Right Nothing -> []
        Right (Just (item, after)) -> Right item : go after

-- | The input with the quotations in its quotations' texts taken as text, if GHC takes it only so: what GHC takes as it is stays.
nesting :: GHC.ParserOpts -> String -> String
nesting options input = Maybe.fromMaybe input do
    _ <- Nesting.endedEarly input
    whole <- Nesting.nested input
    if any Either.isLeft (itemsOf options input) && all Either.isRight (itemsOf options whole) then Just whole else Nothing

-- | What is wrong with input that GHC doesn't take and that has a quotation ended early: that, and what GHC says. Known before any item runs, since the item with the quotation parses, its text cut short.
endedEarly :: GHC.ParserOpts -> String -> Maybe (GHC.Messages GHC.PsMessage)
endedEarly options input = do
    Nesting.EndedEarly{name, opened, closed} <- Nesting.endedEarly input
    Rejected{messages} <- Maybe.listToMaybe (Either.lefts (itemsOf options input))
    let locationAt offset = advance (GHC.mkRealSrcLoc "<interactive>" 1 1) (take offset input)
        start = locationAt opened
        place = Text.pack (show (GHC.srcLocLine start) <> ":" <> show (GHC.srcLocCol start))
        closing = GHC.RealSrcSpan (GHC.mkRealSrcSpan (locationAt closed) (locationAt (closed + 2))) Strict.Nothing
    pure (syntaxError closing [] (GHC.text (Text.unpack (Message.quotationEndedEarly (Text.pack name) place))) `GHC.unionMessages` messages)

firstToken :: GHC.ParserOpts -> GHC.RealSrcLoc -> String -> First
firstToken options place text = case GHC.unP (GHC.lexer False pure) (GHC.initParserState options (GHC.stringToStringBuffer text) place) of
    GHC.POk _ (GHC.L span_ token)
        | GHC.ITeof <- token -> NoToken
        | GHC.RealSrcSpan real _ <- span_ -> Token (GHC.realSrcSpanStart real) token
    _ -> Unlexable

-- | The next item and the cursor after it, or what GHC says is wrong with it; nothing if the input holds no more.
next :: GHC.ParserOpts -> Cursor -> Either Rejected (Maybe (Item, Cursor))
next options Cursor{margin, location, remaining} = case firstToken options location remaining of
    NoToken -> Right Nothing
    Unlexable -> reading start text classify
    Token place token ->
        let (tokenStart, tokenText) = advanceTo location remaining place
         in case token of
                GHC.ITsemi -> next options (Cursor margin (GHC.advanceSrcLoc tokenStart ';') (drop 1 tokenText))
                GHC.ITimport -> reading tokenStart tokenText (\place' -> fmap (Just . ParsedImport) . parseWith options margin Parser.parseImport place')
                GHC.ITmodule -> reading tokenStart tokenText (\place' -> fmap (fmap (ParsedModule . GHC.unLoc) . GHC.hsmodName . GHC.unLoc) . parsedIn id options Parser.parseHeader place')
                _
                    | ':' : _ <- tokenText
                    , (command, later) <- break (== '\n') tokenText ->
                        if trimmed command `elem` [":{", ":}"]
                            then next options (Cursor margin (advance tokenStart command) later)
                            else Right (Just (item tokenStart (trimmed command) ParsedCommand later, Cursor margin (advance tokenStart command) later))
                    | otherwise -> reading tokenStart tokenText classify
  where
    (start, text) = uncurry skipSpace (skipLineComment location remaining)
    classify = classifyWith options margin
    reading tokenStart tokenText parser = case parser tokenStart tokenText of
        Took Nothing -> Right Nothing
        Took (Just parsed) -> accept parsed tokenText
        Stopped{atSemicolon = True, at} ->
            let (source, later) = split (trimmed (fst (takeUntil tokenStart at tokenText)))
             in case parser tokenStart (drop (length leading) source) of
                    Took (Just parsed) -> Right (Just (item start source (commented source parsed) later, Cursor margin (advance start source) later))
                    Took Nothing -> Right Nothing
                    Stopped{failure} -> Left (Rejected{line = GHC.srcLocLine start, source, messages = failure})
        Stopped{at, failure} ->
            let (before, rest) = takeUntil tokenStart at tokenText
             in Left (Rejected{line = GHC.srcLocLine start, source = trimmed (leading <> before <> takeWhile (/= '\n') rest), messages = failure})
      where
        leading = take (length text - length tokenText) text
        accept parsed whole =
            let (source, later) = split whole
             in Right (Just (item start source (commented source parsed) later, Cursor margin (advance start source) later))
        commented source = \case
            ParsedDeclaration found -> ParsedDeclaration (documented options margin start (length leading) source found)
            parsed -> parsed
        split whole =
            let (body, _) = takeUntil tokenStart (lastTokenEnd options tokenStart whole) whole
             in (leading <> body, drop (length body) tokenText)
    item itemStart source parsed later =
        Item
            { line = GHC.srcLocLine itemStart
            , source = if '\n' `elem` source then replicate (GHC.srcLocCol itemStart - 1) ' ' <> source else source
            , parsed
            , more = case firstToken options (advance itemStart source) later of NoToken -> False; _ -> True
            }
    trimmed = List.dropWhileEnd Char.isSpace

-- | The declaration of an item, which starts this far into the item's source, with the doc comments of the source, which starts at the place.
documented :: GHC.ParserOpts -> Int -> GHC.RealSrcLoc -> Int -> String -> [GHC.LHsDecl GHC.GhcPs] -> [GHC.LHsDecl GHC.GhcPs]
documented options margin place offset source declarations = case GHC.unP (comments >> Haddock.addHaddockToModule (GHC.noLoc module_)) started of
    GHC.POk _ (GHC.L _ GHC.HsModule{hsmodDecls}) -> hsmodDecls
    GHC.PFailed _ -> declarations
  where
    comments = GHC.lexer True \case
        GHC.L _ GHC.ITeof -> pure ()
        _ -> comments
    module_ = GHC.HsModule{hsmodExt = GHC.XModulePs{hsmodAnn = GHC.noAnn, hsmodLayout = GHC.EpVirtualBraces margin, hsmodDeprecMessage = Nothing, hsmodHaddockModHeader = Nothing}, hsmodName = Nothing, hsmodExports = Nothing, hsmodImports = [], hsmodDecls = declarations}
    -- GHC tells by offsets what a comment is of, and the declaration's are from its own start.
    started = (GHC.initParserState options (GHC.stringToStringBuffer source) place){GHC.loc = GHC.PsLoc place (GHC.BufPos (negate offset))}

classifyWith :: GHC.ParserOpts -> Int -> GHC.RealSrcLoc -> String -> Outcome (Maybe Parsed)
classifyWith options margin place text = case (parseWith options margin Parser.parseStmt place text, parseWith options margin Parser.parseDeclaration place text) of
    (Took Nothing, _) -> Took Nothing
    (Took (Just statement), Took declaration)
        | wantsDeclaration declaration -> Took (Just (ParsedDeclaration [declaration]))
        | otherwise -> Took (Just (ParsedStatement statement))
    (Took (Just statement), _) -> Took (Just (ParsedStatement statement))
    (_, Took declaration) -> Took (Just (ParsedDeclaration [declaration]))
    (statement, declaration) -> case (statement, declaration) of
        (Stopped{at = statementAt}, Stopped{at = declarationAt}) | declarationAt > statementAt -> Nothing <$ declaration
        _ -> Nothing <$ statement

wantsDeclaration :: GHC.LHsDecl GHC.GhcPs -> Bool
wantsDeclaration (GHC.L _ declaration) = case declaration of
    GHC.SigD{} -> True
    GHC.SpliceD _ (GHC.SpliceDecl _ (GHC.L _ GHC.HsUntypedSpliceExpr{}) GHC.DollarSplice) -> True
    _ -> False

parseWith :: GHC.ParserOpts -> Int -> GHC.P a -> GHC.RealSrcLoc -> String -> Outcome a
parseWith options margin = parsedIn (inLayout options margin) options

parsedIn :: (GHC.PState -> GHC.PState) -> GHC.ParserOpts -> GHC.P a -> GHC.RealSrcLoc -> String -> Outcome a
parsedIn context options parser place text = case GHC.unP parser (context (GHC.initParserState options (GHC.stringToStringBuffer text) place)) of
    GHC.POk state result
        | GHC.isEmptyMessages (snd (GHC.getPsMessages state)) -> Took result
        | otherwise -> Stopped{at = advance place text, atSemicolon = False, failure = snd (GHC.getPsMessages state)}
    GHC.PFailed state@GHC.PState{GHC.last_loc = stoppedAt, GHC.last_tk = stoppedOn} ->
        Stopped
            { at = GHC.realSrcSpanStart (GHC.psRealSpan stoppedAt)
            , atSemicolon = case stoppedOn of
                Strict.Just (GHC.L _ GHC.ITsemi) -> True
                _ -> False
            , failure = snd (GHC.getPsMessages state)
            }

inLayout :: GHC.ParserOpts -> Int -> GHC.PState -> GHC.PState
inLayout options margin state = state{GHC.context = GHC.context opened, GHC.lex_state = [0]}
  where
    header = "module M where\n" <> replicate (margin - 1) ' ' <> "x"
    opened = case GHC.unP (replicateM_ 4 (GHC.lexer False pure)) (GHC.initParserState options (GHC.stringToStringBuffer header) (GHC.mkRealSrcLoc "<layout>" 1 1)) of
        GHC.POk finished () -> finished
        GHC.PFailed finished -> finished

lastTokenEnd :: GHC.ParserOpts -> GHC.RealSrcLoc -> String -> GHC.RealSrcLoc
lastTokenEnd options start text = case GHC.lexTokenStream options (GHC.stringToStringBuffer text) start of
    GHC.POk _ tokens -> case [GHC.realSrcSpanEnd real | GHC.L (GHC.RealSrcSpan real _) token <- tokens, not (isTrivia token)] of
        [] -> start
        ends -> last ends
    GHC.PFailed _ -> advance start text
  where
    isTrivia = \case
        GHC.ITeof -> True
        GHC.ITdocComment comment _ -> not (isOfItemBefore comment)
        GHC.ITlineComment{} -> True
        GHC.ITblockComment{} -> True
        _ -> False
    isOfItemBefore = \case
        GHC.MultiLineDocString GHC.HsDocStringPrevious _ -> True
        GHC.NestedDocString GHC.HsDocStringPrevious _ -> True
        _ -> False

skipLineComment :: GHC.RealSrcLoc -> String -> (GHC.RealSrcLoc, String)
skipLineComment place text
    | GHC.srcLocCol place > 1, '-' : '-' : later <- dropWhile Char.isSpace line, isComment (dropWhile (== '-') later) = (advance place line, drop (length line) text)
    | otherwise = (place, text)
  where
    line = takeWhile (/= '\n') text
    isComment = \case
        [] -> True
        character : _ -> not (Char.isSymbol character || Char.isPunctuation character)

skipSpace :: GHC.RealSrcLoc -> String -> (GHC.RealSrcLoc, String)
skipSpace place = \case
    character : later | Char.isSpace character -> skipSpace (GHC.advanceSrcLoc place character) later
    text -> (place, text)

advance :: GHC.RealSrcLoc -> String -> GHC.RealSrcLoc
advance = List.foldl' GHC.advanceSrcLoc

advanceTo :: GHC.RealSrcLoc -> String -> GHC.RealSrcLoc -> (GHC.RealSrcLoc, String)
advanceTo place text target = case text of
    character : later | place < target -> advanceTo (GHC.advanceSrcLoc place character) later target
    _ -> (place, text)

takeUntil :: GHC.RealSrcLoc -> GHC.RealSrcLoc -> String -> (String, String)
takeUntil place target text = case text of
    character : later | place < target -> let (taken, left) = takeUntil (GHC.advanceSrcLoc place character) target later in (character : taken, left)
    _ -> ([], text)
