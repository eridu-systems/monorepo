-- | @src/Merkavah/Viewing/PDF/symbols.tsv@, which says what each glyph of the fonts of mathematics is: TeX typesets every command of LaTeX and of AMS with each package of fonts, and the glyphs that come out are the command's.
module Symbols (symbols) where

import Data.ByteString.Lazy.Char8 qualified as ByteString
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Merkavah.Viewing.PDF.Internal.Symbols (Font (family), fontOf)
import Merkavah.Viewing.PDF.Internal.Trace (Glyph (..), Page (..))
import Numeric (showFFloat)
import System.Process.Typed (proc, readProcessStdout_)
import Typeset (Typeset (..), typeset)

symbols :: IO ()
symbols = do
    declared <- commandsOf . Text.concat <$> mapM source ["fontmath.ltx", "amsfonts.sty", "amssymb.sty"]
    rows <- concat <$> mapM (rowsWith declared) packages
    Text.putStr (Text.unlines (Set.toList (Set.fromList (Map.elems (Map.fromListWith (\_ earlier -> earlier) rows)))))
  where
    source file = do
        path <- readProcessStdout_ (proc "kpsewhich" [file])
        Text.readFile (ByteString.unpack (ByteString.takeWhile (/= '\n') path))

data Kind = Single | Pieces | Accent | Radical | Text

-- | What the rows say, by what they are looked up with.
rowsWith :: [Text] -> Text -> IO [([Text], Text)]
rowsWith declared package = do
    pages <- typeset ("\\documentclass{article}\n" <> package) [formula | (_, _, formula) <- formulas]
    let texts = Set.fromList [familyOf g | ((Text, _, _), Right t) <- zip formulas pages, g <- t.page.glyphs]
        ofMathematics (looked, _) = case looked of "glyph" : font : _ -> font `Set.notMember` texts; _ -> True
    pure (filter ofMathematics (concat (zipWith (\(kind, command, _) -> either (const []) (rowsOf kind command)) formulas pages)))
  where
    formulas =
        [(Single, c, c' <> "$") | c <- preferred <> filter (`notElem` preferred <> ["\\intop", "\\ointop", "\\bracevert", "\\arrowvert", "\\Arrowvert"]) declared, let c' = "$" <> c]
            <> [(Single, if Text.null alphabet then letter else (if alphabet == "\\mathds" then "\\mathbb" else alphabet) <> "{" <> letter <> "}", "$" <> alphabet <> "{" <> letter <> "}$") | (alphabet, letters) <- alphabets, letter <- map Text.singleton letters]
            <> [(Single, "\\boldsymbol{" <> c <> "}", "$\\boldsymbol{" <> c <> "}$") | c <- map Text.singleton (['a' .. 'z'] <> ['A' .. 'Z']) <> greek <> ["\\ell", "\\nabla", "\\partial", "\\infty", "\\cdot", "\\times", "\\pm", "\\otimes", "\\oplus", "\\to", "\\sim"]]
            <> [(Single, size <> d, "$" <> size <> d <> "$") | d <- delimiters, size <- ["\\big", "\\Big", "\\bigg", "\\Bigg"]]
            <> [(Pieces, d, "\\delimitershortfall0pt\\delimiterfactor1000$\\left" <> d <> "\\vcenter{\\hbox{\\rule{0pt}{80pt}}}\\right.$") | d <- delimiters]
            <> [(Single, o, "$\\displaystyle" <> o <> "$") | o <- operators]
            <> [(Pieces, c, "$" <> c <> "{\\rule{80pt}{1pt}}$") | c <- ["\\overbrace", "\\underbrace"]]
            <> [(Radical, "\\sqrt", "$\\sqrt{\\rule{0pt}{" <> Text.pack (show height) <> "pt}}$") | height <- [3 :: Int, 8, 9, 10, 11, 12, 16, 22, 28, 60]]
            <> [(Text, "", "\\text" <> style <> "{a}") | style <- ["rm", "bf", "it", "sf", "tt", "sc", "bf\\itshape"]]
            <> [(Accent, a, "$" <> a <> "{" <> w <> "}$") | (a, ws) <- accents, w <- ws]

-- | The preferred of the commands for one glyph come first.
preferred :: [Text]
preferred = map ("\\" <>) (Text.words "to le ge ne in wedge vee perp neg emptyset setminus cdot circ bullet star ast sim preceq succeq subset square triangle angle epsilon phi") <> Text.words ", . ; : ! ? / * | = + - ( ) [ ] < > \\{ \\} \\| \\not" <> more
  where
    more = map ("\\" <>) (Text.words "models bowtie cong doteq notin longleftarrow longrightarrow longleftrightarrow Longleftarrow Longrightarrow Longleftrightarrow longmapsto mapsto hookrightarrow hookleftarrow ldots cdots vdots ddots llbracket rrbracket Box Diamond leadsto dashrightarrow dashleftarrow lightning coloneqq eqqcolon Coloneqq") <> ["\\prime"] <> operators

greek :: [Text]
greek = map ("\\" <>) (Text.words "alpha beta gamma delta epsilon varepsilon zeta eta theta vartheta iota kappa lambda mu nu xi pi varpi rho varrho sigma varsigma tau upsilon phi varphi chi psi omega Gamma Delta Theta Lambda Xi Pi Sigma Upsilon Phi Psi Omega")

alphabets :: [(Text, String)]
alphabets = [("", letters <> digits), ("\\mathcal", capitals), ("\\mathscr", capitals), ("\\mathbb", capitals <> "k"), ("\\mathfrak", letters), ("\\mathds", capitals <> "1k")]
  where
    capitals = ['A' .. 'Z']
    letters = ['a' .. 'z'] <> capitals
    digits = ['0' .. '9']

delimiters, operators :: [Text]
delimiters = ["(", ")", "[", "]", "\\{", "\\}", "\\langle", "\\rangle", "\\lfloor", "\\rfloor", "\\lceil", "\\rceil", "|", "\\|", "/", "\\backslash", "\\uparrow", "\\downarrow", "\\Uparrow", "\\Downarrow", "\\updownarrow", "\\llbracket", "\\rrbracket"]
operators = map ("\\" <>) (Text.words "sum int oint iint iiint iiiint prod coprod bigcup bigcap bigsqcup biguplus bigvee bigwedge bigodot bigoplus bigotimes")

accents :: [(Text, [Text])]
accents = [("\\" <> a, ["x"]) | a <- Text.words "hat tilde bar vec dot ddot check breve acute grave mathring"] <> [("\\" <> a, "x" : ["\\rule{" <> Text.pack (show width) <> "pt}{4pt}" | width <- [4 :: Int, 7 .. 70]]) | a <- ["widehat", "widetilde", "widecheck"]]

rowsOf :: Kind -> Text -> Typeset -> [([Text], Text)]
rowsOf kind command t = case (kind, t.page.glyphs) of
    (Single, [g]) | not (Text.null g.name) -> [row ("glyph" : key g) ([command, em (rise g), em (t.height / g.size), em (t.depth / g.size)] <> [g.unicode | Text.length g.unicode == 1, g.unicode /= "\xfffd"])]
    (Single, first : _ : _) | length t.page.glyphs <= 3 -> let joined = [part | g <- t.page.glyphs, part <- key g <> [em ((g.x - first.x) / first.size), em ((g.y - baseline) / first.size)]] in [row ("joined" : joined) [command]]
    (Pieces, some@(first : _ : _)) ->
        let ends = [em ((baseline + t.height * point - maximum (map (.y) some)) / first.size), em ((minimum (map (.y) some) - baseline + t.depth * point) / first.size)]
         in [row ("pieces" : command : ends <> [font] <> List.sort (List.nub [g.name | g <- some, familyOf g == font])) [] | font <- List.nub (map familyOf some)]
    (Pieces, [g]) -> [row ("glyph" : key g) [command, em (rise g), em (t.height / g.size), em (t.depth / g.size)]]
    -- over a rule it is alone, and may have a letter's name
    (Accent, [accent]) -> [row ("accent" : key accent) [command]]
    (Accent, gs) | accent : _ <- filter ((`notElem` ["x", "u1D465", "uni1D465"]) . (.name)) (filter ((`notElem` ["y", "z", "w"]) . (.name)) gs) -> [row ("accent" : key accent) [command]]
    (Radical, gs) -> [row ("radical" : key g) [] | g <- gs]
    _ -> []
  where
    key g = [familyOf g, g.name]
    row looked said = (looked, Text.intercalate "\t" (looked <> said))
    -- its origin above the formula's baseline
    rise g = (g.y - baseline) / g.size
    baseline = t.page.height - 72 - (100 + t.height) * point
    -- the points of TeX in those of PDF
    point = 72 / 72.27
    em v = Text.pack (showFFloat (Just 2) (if abs v < 0.005 then 0 else v) "")

-- | The commands that LaTeX's files declare for glyphs.
commandsOf :: Text -> [Text]
commandsOf text = List.nub [Text.takeWhile (`notElem` ("}{ \n" :: String)) (Text.dropWhile (`elem` ("{ " :: String)) after) | declaration <- ["\\DeclareMathSymbol", "\\DeclareMathDelimiter"], after <- map (Text.drop (Text.length declaration) . snd) (Text.breakOnAll declaration text), "\\" `Text.isPrefixOf` Text.dropWhile (`elem` ("{ " :: String)) after]

packages :: [Text]
packages =
    map
        (<> alphabetsOf)
        [ ams
        , ams <> "\\usepackage{lmodern}"
        , ams <> "\\usepackage{mathptmx}"
        , ams <> "\\usepackage{mathpazo}"
        , ams <> "\\usepackage{eulervm}"
        , ams <> "\\usepackage{stmaryrd}"
        , ams <> "\\usepackage{esint}"
        , ams <> "\\usepackage{latexsym}"
        , "\\usepackage{newtxtext,newtxmath}"
        , "\\usepackage{newpxtext,newpxmath}"
        , "\\usepackage{amsmath,txfonts}"
        , "\\usepackage{amsmath,pxfonts}"
        , "\\usepackage{amsmath,stix}"
        , "\\usepackage{amsmath,stix2}"
        , "\\usepackage{amsmath,libertinus-type1,libertinust1math}"
        , "\\usepackage{amsmath,mathabx}"
        , "\\usepackage{amsmath,kpfonts}"
        , "\\usepackage{amsmath,fourier}"
        , "\\usepackage{amsmath}\\usepackage[charter]{mathdesign}"
        , "\\usepackage{amsmath}\\usepackage[utopia]{mathdesign}"
        ]
  where
    ams = "\\usepackage{amsmath,amssymb}"
    -- each only where the package has none itself
    alphabetsOf = "\\ifdefined\\mathscr\\else\\DeclareFontFamily{U}{rsfs}{\\skewchar\\font127}\\DeclareFontShape{U}{rsfs}{m}{n}{<-6>rsfs5<6-8>rsfs7<8->rsfs10}{}\\DeclareMathAlphabet\\mathscr{U}{rsfs}{m}{n}\\fi\\usepackage{dsfont}"

familyOf :: Glyph -> Text
familyOf g = (fontOf g.font).family
