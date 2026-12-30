-- | Tests of what makes Markdown: whatever text goes in is the text that a reader sees.
module MarkdownSpec (tests) where

import Data.Text (Text)
import Data.Text qualified as Text
import Dub.File qualified as File
import Dub.Markdown
import Dub.Markdown.Tree
import Test.QuickCheck (Gen, (===))
import Test.QuickCheck qualified as QuickCheck
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit
import Test.Tasty.QuickCheck qualified as Tasty.QuickCheck

-- | Text with much in it that Markdown has a meaning for.
awkward :: Gen Text
awkward = Text.concat <$> QuickCheck.listOf (QuickCheck.frequency [(3, piece), (1, QuickCheck.elements ["é", "ß", "漢", "—", "€", "“", "\160", "🙂", "."])])
  where
    piece = QuickCheck.elements ["*", "**", "_", "`", "```", "~~", "~", "[", "]", "(", ")", "{", "}", "{.right}", "](", "]{.a}", "![", "!", "<", ">", "<b>", "<!--", "&", "&amp;", "&#42;", ";", "&lt", "://", "\\", "|", "|---|", "#", "# ", "- ", "+ ", "1. ", "2) ", "---", "===", ":", "foo", "foo_bar", " ", "  ", "\t", "http://", "https://example.com/a_b?c=d&e=f", "www.", "a@b.c", "file:"]

line :: Gen Text
line = Text.strip <$> awkward

printed :: [Inline] -> Text
printed = foldMap \case
    Words text -> text
    Link{content} -> printed content
    LineBreak -> "\n"
    other -> Text.pack ("<" <> show other <> ">")

blockText :: [Block] -> Text
blockText =
    Text.intercalate "\n" . map \case
        Paragraph inlines -> printed inlines
        other -> Text.pack ("<" <> show other <> ">")

literalOf :: Text -> Text
literalOf text = let Markdown source = literal text in source

tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Markdown"
        [ Tasty.QuickCheck.testProperty "a literal line reads as itself" (QuickCheck.withMaxSuccess 3000 (QuickCheck.forAll line \text -> blockText (parse (literal text)) === text))
        , Tasty.QuickCheck.testProperty "literal lines stay lines" (QuickCheck.withMaxSuccess 3000 (QuickCheck.forAll (QuickCheck.listOf (QuickCheck.suchThat line (not . Text.null))) \texts -> blockText (parse (literal (Text.intercalate "\n" texts))) === Text.intercalate "\n" texts))
        , Tasty.QuickCheck.testProperty "two literals side by side read as the two texts" (QuickCheck.withMaxSuccess 3000 (QuickCheck.forAll ((,) <$> line <*> line) \(one, other) -> blockText (parse (literal one <> literal other)) === one <> other))
        , Tasty.QuickCheck.testProperty "a literal is a link's text" (QuickCheck.withMaxSuccess 3000 (QuickCheck.forAll line \text -> parse (link (literal text) "agent:lusab") === [Paragraph [Link "agent:lusab" [Words text | not (Text.null text)]]]))
        , Tasty.QuickCheck.testProperty "the plain text of a literal line is the line" (QuickCheck.withMaxSuccess 3000 (QuickCheck.forAll line \text -> plainText (literal text) === text))
        , Tasty.QuickCheck.testProperty "verbatim text is a code block, and its plain text itself" (QuickCheck.withMaxSuccess 3000 (QuickCheck.forAll (Text.dropWhileEnd (== '\n') . Text.intercalate "\n" <$> QuickCheck.listOf awkward) \text -> (parse (verbatim text), plainText (verbatim text)) === ([Code "" (if Text.null text then "" else text <> "\n")], text)))
        , HUnit.testCase "a literal escapes no more than it must" do
            map literalOf ["foo_bar", "a - b", "3.14", "-5", "x < y", "R&D now", "f(x) = 2", "it's #1!?", "C:\\dir"] @?= ["foo_bar", "a - b", "3.14", "-5", "x < y", "R&D now", "f(x) = 2", "it's #1!?", "C:\\dir"]
        , HUnit.testCase "a bare URL in a literal is a link to all of it" do
            mapM_
                (\url -> parse (literal ("see " <> url <> " now")) @?= [Paragraph [Words "see ", Link url [Words url], Words " now"]])
                ["https://example.com/a?b=1&c=2", "https://example.com/~lusab/a_b", "http://example.com/x#y-z", "https://example.com/_a*b*{d}&lt;e", "https://en.wikipedia.org/wiki/Go_(game)"]
        , HUnit.testCase "a destination can't end early" do
            parse (link "x" "https://e.org/a (b)\\c>") @?= [Paragraph [Link "https://e.org/a%20%28b%29%5Cc%3E" [Words "x"]]]
        , HUnit.testCase "a file is embedded by its hash and its name" do
            let file = File.File{hash = File.hashOf "bytes", name = "a [b]\nc_.png", mime = File.mediaTypeOf "image/png"}
            case parse (embed file) of
                [Paragraph [Embed{url, content}]] -> (File.hashFromURL url, content) @?= (Just file.hash, [Words "a [b] c_.png"])
                other -> HUnit.assertFailure (show other)
        , HUnit.testCase "plain text undoes escapes and leaves the rest, code too" do
            plainText "# A \\*title\\*\n\n- **b** `\\*` \\[x\\]\n\n```sh\necho \\*\n```\n\n| a\\_b |\n|--|\n| \\_c\t\\_d |" @?= "# A *title*\n\n- **b** `\\*` [x]\n\n```sh\necho \\*\n```\n\n| a_b |\n|--|\n| _c\t_d |"
        , HUnit.testCase "plain text has a URL without its brackets, and accents as they were" do
            plainText (literal "e\x301 *e\x301* <https://e.org/_a_>") @?= "e\x301 *e\x301* <https://e.org/_a_>"
            plainText "see <https://e.org/_a_>, [x](https://e.org)" @?= "see https://e.org/_a_, [x](https://e.org)"
            plainText (verbatim "e\x301\n  *") @?= "e\x301\n  *"
        , HUnit.testCase "blocks are apart, and empty ones are nothing" do
            blocks ["a", "", "b"] @?= "a\n\nb"
        ]
