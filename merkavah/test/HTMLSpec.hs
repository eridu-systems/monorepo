-- | Tests of the Markdown that a fetched page becomes.
module HTMLSpec (tests) where

import Data.Text (Text)
import Data.Text qualified as Text
import Merkavah.Web.HTML (Document (..), pageMarkdown)
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

page :: Text -> Text -> Text
page head' body = "<!doctype html><html><head>" <> head' <> "</head><body>" <> body <> "</body></html>"

untitled :: Text -> Text
untitled = page "<title> A page </title>"

markdown :: Text -> Text -> Text
markdown html url = (pageMarkdown html url).text

-- | The tests of the web markdown.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "an HTML page as Markdown"
        [ HUnit.testCase "gives the title, and the body as Markdown" do
            let Document{title, text} = pageMarkdown (untitled "<h1>Heading</h1><p>Some <b>bold</b> text.</p>") "https://example.com/"
            (title, text) @?= (Just "A page", "# Heading\n\nSome **bold** text.")
            pageMarkdown "<p>untitled</p>" "https://example.com/" @?= Document{title = Nothing, text = "untitled"}
        , HUnit.testCase "keeps to the main content, if the page marks it, and leaves out navigation" do
            let body = "<nav><a href='/'>Home</a></nav><header>Site</header><main><nav>Contents</nav><p>Article</p></main><footer>Footer</footer>"
            markdown (untitled body) "https://example.com/" @?= "Article"
            markdown (untitled "<div role=main>Article</div><div>Sidebar</div>") "https://example.com/" @?= "Article"
            markdown (untitled "<nav>Menu</nav><p>Body</p>") "https://example.com/" @?= "Body"
        , HUnit.testCase "keeps what follows an element inside one of its own name" do
            markdown (untitled "<div><main><div><div>One</div></div><p>Two</p></main></div><footer>Footer</footer>") "https://example.com/" @?= "One\n\nTwo"
        , HUnit.testCase "makes links and images absolute, against the base the page gives if it gives one" do
            let body = "<a href='b/c_d'>link</a> <img src='/e.png' alt='image'>"
            markdown (untitled body) "https://example.com/a/" @?= "[link](https://example.com/a/b/c_d) ![image](https://example.com/e.png)"
            markdown (page "<base href='https://other.org/x/'>" body) "https://example.com/a/" @?= "[link](https://other.org/x/b/c_d) ![image](https://other.org/e.png)"
        , HUnit.testCase "keeps destinations as they are but for parentheses, and drops titles" do
            let body = "<a href='https://en.wikipedia.org/wiki/Go_(game)' title='Go'>Go</a> <img src='https://example.com/a*b.png' alt='x' title='tip'>"
            markdown (untitled body) "https://example.com/" @?= "[Go](https://en.wikipedia.org/wiki/Go_%28game%29) ![x](https://example.com/a*b.png)"
            let table = "<table><tr><th>a</th></tr><tr><td><a href='https://example.com/x_y'>link</a></td></tr></table>"
            HUnit.assertBool "the link is in the cell" ("[link](https://example.com/x_y)" `Text.isInfixOf` markdown (untitled table) "https://example.com/")
        , HUnit.testCase "writes a link whose text is its destination as an autolink" do
            markdown (untitled "<a href='https://example.com/x'>https://example.com/x</a>") "https://example.com/" @?= "<https://example.com/x>"
        , HUnit.testCase "embeds videos and audio as images, of their first source that leads outside the page" do
            let body =
                    "<video src='/v.mp4'><p>Your browser can't play this.</p></video> "
                        <> "<audio><source src='data:audio/ogg,'><source src='/a.ogg'><source src='/a.mp3'></audio> "
                        <> "<video src='blob:https://example.com/1'>Fallback</video> <img src='data:image/gif,' alt='placeholder'>"
            markdown (untitled body) "https://example.com/" @?= "![](https://example.com/v.mp4) ![](https://example.com/a.ogg)"
            let table = "<table><tr><th>a</th></tr><tr><td><audio><source src='/b.ogg'></audio></td></tr></table>"
            HUnit.assertBool "the embed is in the cell" ("| ![](https://example.com/b.ogg) |" `Text.isInfixOf` markdown (untitled table) "https://example.com/")
            markdown (untitled "<a href='/x'><video src='/c.mp4'></video></a>") "https://example.com/" @?= "[![](https://example.com/c.mp4)](https://example.com/x)"
        , HUnit.testCase "keeps images' alt text and destinations from ending them early" do
            markdown (untitled "<img src='/a(b).png' alt='a [b]\nc'>") "https://example.com/" @?= "![a \\[b\\] c](https://example.com/a%28b%29.png)"
        , HUnit.testCase "fences preformatted text, whatever it holds" do
            markdown (untitled "<pre><span>a</span>\n  b</pre>") "https://example.com/" @?= "```\na\n  b\n```"
            markdown (untitled "<pre><code class='language-sh'>ls</code></pre>") "https://example.com/" @?= "```sh\nls\n```"
        , HUnit.testCase "doesn't pad tables' cells" do
            let table = "<table><tr><th>name</th><th>n</th></tr><tr><td>a much longer name</td><td>1</td></tr></table>"
            markdown (untitled table) "https://example.com/" @?= "| name | n |\n| --- | --- |\n| a much longer name | 1 |"
        , HUnit.testCase "writes lists, nested ones indented, and quotes" do
            markdown (untitled "<ul><li>one<li>two<ul><li>inner</li></ul></li></ul><ol><li>first</li><li>second</li></ol>") "https://example.com/" @?= "- one\n- two\n  - inner\n\n1. first\n2. second"
            markdown (untitled "<blockquote><p>quoted</p></blockquote>") "https://example.com/" @?= "> quoted"
        , HUnit.testCase "leaves out scripts and styles, and reads entities" do
            markdown (untitled "<script>if (a < b) { x() }</script><style>p { color: red }</style><p>fish &amp; chips</p>") "https://example.com/" @?= "fish & chips"
            markdown (untitled "<SCRIPT>x()</SCRIPT><style-guide>One</style-guide><p>Two</p><script src=x></script>") "https://example.com/" @?= "One\n\nTwo"
            markdown (untitled "<!-- <p>a</p> --><p>1 < 2 &#39;&nbsp;&nope; &lt</p><IMG alt=x src=/a.png/><br/>") "https://example.com/" @?= "1 < 2 ' &nope; &lt\n\n![x](https://example.com/a.png/)"
        ]
