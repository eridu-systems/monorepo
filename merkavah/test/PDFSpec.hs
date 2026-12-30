-- | Documents that TeX makes here, read back.
module PDFSpec (tests) where

import Compare (compared, unlike)
import Data.Foldable (for_)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Merkavah.Viewing.PDF qualified as PDF
import Merkavah.Viewing.PDF.Internal.Document qualified as Document
import Merkavah.Viewing.PDF.Internal.Text (Formula (..))
import Merkavah.Viewing.PDF.Internal.Trace qualified as Trace
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed (proc, readProcessStdout_, readProcess_, setWorkingDir)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

tests :: TestTree
tests =
    testGroup
        "PDF"
        [ testGroup "formulas come back the same" [testCase (Text.unpack name) (roundTrip preamble) | (name, preamble) <- fonts]
        , testCase "headings, lists, footnotes and emphasis" $ reads' "" structured \page ->
            for_ ["## 1 The title", "Some *slanted* and **heavy** words[^1]", "- the first", "- 2. another", "[^1]"] (`isIn` page)
        , testCase "a display has its number" $ reads' "" "Then\\begin{equation}x^2=1\\end{equation}holds." ("$$x^{2} = 1 \\tag{1}$$" `isIn`)
        , testCase "a line's end keeps a word's own hyphen and drops TeX's" $ reads' "" "A dimensional space is five-\\linebreak dimensional, and dimen-\\linebreak sional too." \page -> do
            "five-dimensional" `isIn` page
            "and dimensional too" `isIn` page
        , testCase "a table" $ reads' "" "\\begin{tabular}{lr}\\hline Name & Size\\\\ \\hline a & $2$\\\\ b & $3$\\\\ \\hline\\end{tabular}" ("| Name | Size |\n| --- | --- |\n| a |" `isIn`)
        , testCase "two columns, one after the other" $ reads' "twocolumn" ("First column begins here and goes on for a while, " <> filler <> "\\newpage Second column begins here and goes on for a while, " <> filler) \page ->
            assertBool (Text.unpack page) (Text.isInfixOf "Second column" (snd (Text.breakOn "First column" page)))
        , testCase "a figure's text isn't the page's" $ withPages "" ("Before the figure there is a line of text that is wider than what is drawn.\n\n\\noindent\\pdfliteral{q 0 0 m 10 40 90 60 100 120 c S Q}\\hbox{\\kern40pt\\vbox to130pt{\\kern40pt\\hbox{label}\\vfil}}\n\nAfter the figure there is another, which is also a good deal wider.") \pages -> do
            let page = only pages
            assertEqual "figures" 1 (length page.figures)
            assertEqual "glyphs in it" (Just 5) (Map.lookup PDF.InFigure page.leftOut)
            assertBool "label" (not ("label" `Text.isInfixOf` page.markdown))
            "[figure, page 1, box" `isIn` page.markdown
        , testCase "heads and page numbers are left out" $ withPages "" "\\pagestyle{myheadings}\\markright{THE HEAD}\\thispagestyle{empty}One.\\newpage Two.\\newpage Three." \pages -> do
            assertEqual "text" ["One.", "Two.", "Three."] (map (.markdown) pages)
            assertBool "counted" (all ((> 0) . Map.findWithDefault 0 PDF.RunningHead . (.leftOut)) (drop 1 pages))
        , testCase "a page without text says so" $ withPages "" "One.\\newpage\\null\\thispagestyle{empty}" (assertEqual "" "[page 2 has no text]" . (.markdown) . last')
        , testCase "what TeX wouldn't write is marked with its place" $ reads' "" "Let $a\\raise2.5pt\\hbox{$b$}$ be." ("[unsure of this formula, page 1, box" `isIn`)
        , testCase "a footnote is at the end, and what it interrupts goes on" $ withPages "twocolumn" ("\\noindent " <> filler <> "begins here,\\footnote{A note with some words of its own.} " <> Text.replicate 90 "and goes on with more of the same " <> "ends there.") \pages -> do
            let page = only pages
            assertBool (Text.unpack page.markdown) ("[^1]: A note with some words of its own." `Text.isSuffixOf` page.markdown)
            assertEqual "paragraphs" 2 (length (Text.splitOn "\n\n" page.markdown))
        , testCase "bold italic words are none of mathematics" $ withDocument "" "\\usepackage{mathptmx}" "\\textbf{\\textit{Abstract}} of it." \path -> PDF.pages path >>= either (assertFailure . Text.unpack) (("***Abstract*** of it." `isIn`) . (.markdown) . only)
        , testCase "a hyphen after a bracket, a digit or a formula at a line's end is the word's" $ reads' "" ("\\noindent " <> filler <> "radio (RoF)-\\linebreak based, a 30-\\linebreak minute and an $n$-\\linebreak dimensional one") \text -> mapM_ (`isIn` text) ["(RoF)-based", "30-minute", "$n$-dimensional"]
        , testCase "the signs of sections and paragraphs are text" $ reads' "" "See 5 U. S. C. \\S~706 (and \\S3.4, \\P~2) for $x$." ("5 U. S. C. § 706 (and §3.4, ¶ 2) for $x$." `isIn`)
        , testCase "a link has its address, once" $ withDocument "" "\\usepackage{hyperref}" "See \\href{https://a.org/b(c)}{the \\emph{first} page}, \\url{https://a.org/x_y} (\\href{https://www.a.org/}{A.org.}) and \\hyperlink{here}{here}\\hypertarget{here}{}." \path -> PDF.pages path >>= either (assertFailure . Text.unpack) (("See [the *first* page](https://a.org/b%28c%29), https://a.org/x_y (https://www.a.org/.) and here." `isIn`) . (.markdown) . only)
        , testCase "a small bullet is a list's" $ reads' "" "Some text.\\par\\noindent\\raise-1pt\\hbox{\\scriptsize$\\bullet$}\\quad We say so." ("- We say so." `isIn`)
        , testGroup
            "what TeX didn't make"
            [ testCase "is text, however it is stacked and in whatever order" $ withContent [Text' 72 700 20 "2025", Text' 125 698 9 "Returns", Text' 72 650 10 "You", Text' 116 650 10 "pay.", Text' 94 650 10 "may", Text' 72 600 10 "Twice", Text' 72.2 600 10 "Twice"] \page -> do
                assertEqual "text" "2025 Returns\n\nYou may pay.\n\nTwice" page.markdown
                assertEqual "drawn again" (Just 5) (Map.lookup PDF.Repeated page.leftOut)
            , testCase "has the text over its pictures" $ withContent [Curve 60 690 200 720, Text' 72 700 10 "In a box"] \page -> "In a box" `isIn` page.markdown
            , testCase "is left out and counted where its tags say that a drawing has it, but for the caption" $
                withContent
                    [Tagged "Document" [Tagged "P" [Text' 72 700 10 "Before it."], Tagged "Figure" [Curve 100 500 300 600, Text' 90 520 8 "10", Text' 90 560 8 "20", Text' 200 550 8 "Growth", Text' 100 480 10 "Figure 1. The growth"], Tagged "P" [Text' 72 400 10 "After it."], Tagged "Figure" [Text' 72 300 10 "Only words"]]]
                    \page -> do
                        assertEqual "text" "Before it.\n\n[figure, page 1, box 86,180,304,324]\n\nFigure 1. The growth\n\nAfter it.\n\nOnly words" page.markdown
                        assertEqual "left out" (Just 10) (Map.lookup PDF.InFigure page.leftOut)
            , testCase "is what its tags say" $
                withContent
                    [ Tagged "Document" [Tagged "H1" [Text' 72 700 10 "Head"], Tagged "P" [Text' 72 680 10 "Some words", Tagged "Link" [Text' 130 680 10 "and a link."]], Tagged "L" [Tagged "LI" [Tagged "Lbl" [Text' 72 660 10 "1."], Tagged "LBody" [Text' 90 660 10 "One"]]], Tagged "Table" [Tagged "TR" [Tagged "TH" [Text' 72 640 10 "Name"], Tagged "TH" [Text' 172 640 10 "Size"]], Tagged "TR" [Tagged "TD" [Text' 72 620 10 "a"], Tagged "TD" [Text' 172 620 10 "1"]], Tagged "TR" [Tagged "TD" [Text' 172 600 10 "2"]]], Tagged "Note" [Text' 72 580 8 "A note."], Tagged "P" [Text' 72 560 10 "The end."]]
                    ]
                    \page -> assertEqual "text" "# Head\n\nSome words and a link.\n\n- 1. One\n\n| Name | Size |\n| --- | --- |\n| a | 1 |\n|  | 2 |\n\nThe end.\n\nA note." page.markdown
            ]
        , testCase "a file that is no PDF" $ withSystemTempDirectory "pdf" \directory -> do
            Text.writeFile (directory </> "not.pdf") "no"
            PDF.pages (directory </> "not.pdf") >>= either (assertBool "says why" . not . Text.null) (const (assertFailure "it was read"))
        ]
  where
    only = \case [page] -> page; pages -> error (show (length pages) <> " pages")
    last' = foldl1 (\_ page -> page)
    reads' options body check = withPages options body (check . (.markdown) . only)
    structured = "\\section{The title}Some \\emph{slanted} and \\textbf{heavy} words\\footnote{A note.} are here.\\begin{itemize}\\item the first\\end{itemize}\\begin{enumerate}\\setcounter{enumi}{1}\\item another\\end{enumerate}"
    filler = Text.replicate 12 "with some more words of no weight that fill it, "

isIn :: Text -> Text -> Assertion
isIn part whole = assertBool ("no " <> Text.unpack part <> " in:\n" <> Text.unpack whole) (part `Text.isInfixOf` whole)

-- | TeX's fonts with the names of their glyphs, others', and a font whose glyphs have the names of other things.
fonts :: [(Text, Text)]
fonts =
    [ ("Computer Modern", "\\usepackage{amssymb}")
    , ("Latin Modern", "\\usepackage{amssymb,lmodern}\\usepackage[T1]{fontenc}")
    , ("newtx", "\\usepackage{newtxtext,newtxmath}")
    , ("mathabx", "\\usepackage{amsfonts,mathabx}")
    ]

roundTrip :: Text -> Assertion
roundTrip preamble = withDocument "" ("\\usepackage{amsmath}" <> preamble) (Text.unlines (["\\[" <> f <> "\\]" | f <- formulas] <> ["\n\nSo let $" <> f <> "$ be.\n" | f <- formulas])) \path -> do
    traced <- Trace.pages <$> readProcessStdout_ (proc "mutool" ["trace", path])
    let read' = concatMap (.formulas) (Document.document mempty traced)
    differences <- compared traced read'
    assertEqual "wrong" [] [f.latex <> ": " <> unlike d | (f, Just d) <- zip read' differences]
    assertEqual "marked" [] [f.latex | f <- read', f.doubtful]
    assertEqual "how many" (2 * length formulas) (length read')

formulas :: [Text]
formulas =
    [ "\\frac{a+b}{c_1^2}"
    , "\\sqrt{x^2+1}+\\sqrt[3]{y}"
    , "\\sum_{i=1}^n x_i\\le\\int_0^1 f(t)\\,dt"
    , "\\left(\\frac{a}{b}\\right)^2\\in\\mathbb{R}"
    , "\\max_{A\\in V}|A|"
    , "x\\notin\\overline{X\\cup Y}"
    , "\\widehat{ab}\\to\\tilde z"
    , "f(x)=\\begin{cases}1&x>0\\\\0&x<0\\end{cases}"
    , "\\begin{pmatrix}a&b\\\\c&d\\end{pmatrix}"
    , "e^{-x^2/2}\\mathcal{L}'"
    ]

withPages :: Text -> Text -> ([PDF.Page] -> Assertion) -> Assertion
withPages options body check = withDocument options "" body \path -> PDF.pages path >>= either (assertFailure . Text.unpack) check

-- | The PDF of a document with the options, preamble and body.
withDocument :: Text -> Text -> Text -> (FilePath -> Assertion) -> Assertion
withDocument options preamble body check = withSystemTempDirectory "pdf" \directory -> do
    Text.writeFile (directory </> "document.tex") ("\\documentclass[" <> options <> "]{article}" <> preamble <> "\\begin{document}" <> body <> "\\end{document}")
    _ <- readProcess_ (setWorkingDir directory (proc "pdflatex" ["-interaction=nonstopmode", "-halt-on-error", "document.tex"]))
    check (directory </> "document.pdf")

-- | What a page of ours has on it: text at a place in a size, a curve from corner to corner, or an element of the document's structure.
data Content = Text' Double Double Int Text | Curve Double Double Double Double | Tagged Text [Content]

withContent :: [Content] -> (PDF.Page -> Assertion) -> Assertion
withContent content check = withSystemTempDirectory "pdf" \directory -> do
    Text.writeFile (directory </> "own.pdf") (written content)
    PDF.pages (directory </> "own.pdf") >>= \case
        Right [page] -> check page
        other -> assertFailure (show other)

-- | A PDF of one page. It has no table of its objects, so its reader makes one.
written :: [Content] -> Text
written content = Text.unlines (["%PDF-1.7"] <> [shown n <> " 0 obj " <> object <> " endobj" | (n, object) <- fixed <> concatMap (.elements) made] <> ["trailer <</Root 1 0 R>>"])
  where
    fixed =
        [ (1, "<</Type/Catalog/Pages 2 0 R/MarkInfo<</Marked true>>/StructTreeRoot 5 0 R>>")
        , (2, "<</Type/Pages/Kids[3 0 R]/Count 1>>")
        , (3, "<</Type/Page/Parent 2 0 R/MediaBox[0 0 612 792]/StructParents 0/Contents 4 0 R/Resources<</Font<</F <</Type/Font/Subtype/Type1/BaseFont/Helvetica>>>>>>>>")
        , (4, "<</Length " <> shown (Text.length drawn) <> ">>stream\n" <> drawn <> "\nendstream")
        , (5, "<</Type/StructTreeRoot/K[" <> Text.unwords (map (.kid) made) <> "]/ParentTree<</Nums[0[" <> Text.unwords (map reference (concatMap (.owners) made)) <> "]]>>>>")
        ]
    drawn = Text.unlines (map (.drawing) made)
    made = snd (List.mapAccumL (make Nothing) (6, 0) content)

-- | How a part of the content is drawn, and what it is in the document's structure: how its parent calls it, the objects of the elements in it, and those that each of its texts is in.
data Made = Made {drawing, kid :: Text, elements :: [(Int, Text)], owners :: [Int]}

-- | Counts the objects and the texts in elements.
make :: Maybe Int -> (Int, Int) -> Content -> ((Int, Int), Made)
make parent (object, text) = \case
    Curve left bottom right top -> ((object, text), Made{drawing = Text.unwords (map shown [left, bottom] <> ["m"] <> map shown [left, top, right, top, right, bottom] <> ["c S"]), kid = "", elements = [], owners = []})
    Text' x y size t ->
        let drawing = "BT /F " <> shown size <> " Tf " <> shown x <> " " <> shown y <> " Td (" <> t <> ") Tj ET"
         in case parent of
                Nothing -> ((object, text), Made{drawing, kid = "", elements = [], owners = []})
                Just owner -> ((object, text + 1), Made{drawing = "/Span<</MCID " <> shown text <> ">>BDC " <> drawing <> " EMC", kid = shown text, elements = [], owners = [owner]})
    Tagged name inner ->
        let (next, made) = List.mapAccumL (make (Just object)) (object + 1, text) inner
            element = "<</Type/StructElem/S/" <> name <> "/P " <> reference (fromMaybe 5 parent) <> "/Pg 3 0 R/K[" <> Text.unwords (map (.kid) made) <> "]>>"
         in (next, Made{drawing = Text.unlines (map (.drawing) made), kid = reference object, elements = (object, element) : concatMap (.elements) made, owners = concatMap (.owners) made})

reference :: Int -> Text
reference n = shown n <> " 0 R"

shown :: (Show a) => a -> Text
shown = Text.pack . show
