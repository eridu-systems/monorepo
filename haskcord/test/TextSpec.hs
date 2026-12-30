-- | Tests of Discord's markup and of splitting messages.
module TextSpec (tests) where

import Data.Functor.Identity qualified as Identity
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Haskcord.Internal.Object
import Haskcord.Internal.Text
import Test.Tasty qualified as Tasty
import Test.Tasty.HUnit ((@?=))
import Test.Tasty.HUnit qualified as HUnit

names :: MentionNames
names = MentionNames{users = Map.singleton 100 "alice", channels = Map.singleton 200 "general", roles = Map.singleton 300 "mods"}

lookups :: Markup Identity.Identity
lookups =
    Markup
        { user = \name -> pure (Map.lookup (Text.toLower name) (Map.fromList [("alice", UserID 100), ("bob.b", UserID 101), ("ann lee", UserID 102), ("zoë!", UserID 103)]))
        , role = \name -> pure (Map.lookup name (Map.singleton "Mods" (RoleID 300)))
        , channel = \name -> pure (Map.lookup name (Map.singleton "general" (ChannelID 200)))
        , emoji = \name -> pure (Map.lookup name (Map.singleton "blob" CustomEmoji{id = EmojiID 123, name = "blob", animated = False}))
        }

marked :: Text.Text -> Text.Text
marked = Identity.runIdentity . markup lookups

fencesBalanced :: Text.Text -> Bool
fencesBalanced part = even (length (filter ("```" `Text.isPrefixOf`) (Text.lines part)))

-- | The tests of the discord text.
tests :: Tasty.TestTree
tests =
    Tasty.testGroup
        "Discord's text"
        [ HUnit.testCase "mentions become names and custom emoji become :name:" do
            readable names "hi <@100> and <@!100>, see <#200>, ping <@&300> <:blob:123> <a:party:456>"
                @?= "hi @alice and @alice, see #general, ping @mods :blob: :party:"
        , HUnit.testCase "unknown mentions are left as they are" do
            readable names "<@999> <#999> <x" @?= "<@999> <#999> <x"
        , HUnit.testCase "known users, roles, channels and emoji become Discord markup" do
            marked "hey @alice @Mods :blob: in #general and @nobody #nowhere :smile:"
                @?= "hey <@100> <@&300> <:blob:123> in <#200> and @nobody #nowhere :smile:"
        , HUnit.testCase "usernames match in any case" do
            marked "@Alice" @?= "<@100>"
        , HUnit.testCase "a period ending a sentence is not part of the name" do
            marked "thanks @alice. and @bob.b..." @?= "thanks <@100>. and <@101>..."
            marked "@alice.b" @?= "@alice.b"
        , HUnit.testCase "display names match, spaces and punctuation included" do
            marked "ask @Ann Lee, or @Zoë! about it" @?= "ask <@102>, or <@103> about it"
        , HUnit.testCase "a name ends between words" do
            marked "@alicex and @alice's" @?= "@alicex and <@100>'s"
        , HUnit.testCase "adjacent emoji all become markup, and an animated one is marked so" do
            marked ":blob::blob:" @?= "<:blob:123><:blob:123>"
            let animated = Markup{user = const (pure Nothing), role = const (pure Nothing), channel = const (pure Nothing), emoji = \name -> pure (Just CustomEmoji{id = EmojiID 7, name, animated = True})}
            Identity.runIdentity (markup animated ":party:") @?= "<a:party:7>"
        , HUnit.testCase "code, emails, times, headings and links are left alone" do
            let text = "`@alice :blob:` mail me@alice.example at 12:30:00\n# general\nhttps://x.example/#general\n```\n@alice\n```"
            marked text @?= text
            marked "me@alice <@alice @@alice" @?= "me@alice <@alice @@alice"
        , HUnit.testCase "short text is one message, and no text none" do
            splitMessage messageLimit "hello" @?= ["hello"]
            splitMessage messageLimit "" @?= []
        , HUnit.testCase "a split prefers paragraph boundaries" do
            let a = Text.replicate 60 "a"
                b = Text.replicate 30 "b"
            splitMessage 80 (a <> "\n\n" <> b) @?= [a, b]
        , HUnit.testCase "every part fits, and the parts make the text" do
            let text = Text.intercalate "\n" [Text.pack ("line " <> show i <> " ") <> Text.replicate i "x" | i <- [0 .. 49 :: Int]]
                parts = splitMessage 200 text
            all ((<= 200) . discordLength) parts @?= True
            Text.intercalate "\n" parts @?= text
        , HUnit.testCase "length counts UTF-16 code units, so characters beyond the BMP count twice" do
            discordLength "a😀" @?= 3
            all ((<= 10) . discordLength) (splitMessage 10 (Text.replicate 20 "😀")) @?= True
        , HUnit.testCase "a cut code block is closed and reopened" do
            let body = Text.intercalate "\n" [Text.pack ("console.log(" <> show i <> ");") | i <- [0 .. 19 :: Int]]
                parts = splitMessage 200 ("intro\n```js\n" <> body <> "\n```")
            HUnit.assertBool "more than one part" (length parts > 1)
            all fencesBalanced parts @?= True
            HUnit.assertBool "the second reopens the block" ("```js\n" `Text.isPrefixOf` (parts !! 1))
        , HUnit.testCase "wherever a code block is cut, no part has an empty or unclosed one" do
            let content part block = Text.dropEnd 3 (Text.drop (3 + Text.length block.language) (Text.take (block.end - block.start) (Text.drop block.start part)))
                sound part = even (Text.count "```" part) && not (any (Text.null . Text.strip . content part) (codeBlocks part))
                around code before = splitMessage 80 (Text.replicate before "p" <> "\n" <> code <> "\nafter the block " <> Text.replicate 12 "word ")
            mapM_
                (\code -> [parts | before <- [1 .. 160], let { parts = around code before }, not (all sound parts) || any ((> 80) . discordLength) parts] @?= [])
                ["```js\nlet a = 1\nlet b = 2\nlet c = 3\n```", "```$ " <> Text.replicate 100 "x" <> "```"]
        , HUnit.testCase "a word longer than the limit is cut" do
            Text.length <$> splitMessage 100 (Text.replicate 250 "x") @?= [96, 96, 58]
        , HUnit.testCase "code keeps its indentation where it's cut" do
            let body = Text.intercalate "\n" [Text.pack ("    line(" <> show i <> ");") | i <- [0 .. 19 :: Int]]
                parts = splitMessage 100 ("```\n" <> body <> "\n```")
            HUnit.assertBool "more than one part" (length parts > 1)
            all ("```\n    line" `Text.isPrefixOf`) parts @?= True
        , HUnit.testCase "an opening line too long to repeat is reopened without its language" do
            mapM_
                ( \opening -> do
                    let parts = splitMessage 100 ("```" <> opening <> "\n" <> Text.replicate 100 "z " <> "\n```")
                    HUnit.assertBool "fewer than ten parts" (length parts < 10)
                    mapM_
                        ( \part -> do
                            HUnit.assertBool "the part fits" (discordLength part <= 100)
                            (\block -> (block.start, block.end)) <$> codeBlocks part @?= [(0, Text.length part)]
                            HUnit.assertBool "the part closes its block" ("```" `Text.isSuffixOf` part)
                        )
                        parts
                    HUnit.assertBool "the second reopens without the language" ("```\n" `Text.isPrefixOf` (parts !! 1))
                )
                [Text.replicate 250 "x", "js " <> Text.replicate 60 "y "]
        , HUnit.testCase "a code block on one line is closed already" do
            let text = "```js x()``` " <> Text.strip (Text.replicate 30 "word ")
                parts = splitMessage 100 text
            length parts @?= 2
            Text.intercalate " " parts @?= text
        , HUnit.testCase "code blocks run from ``` to the next ``` or the end, and spans are not blocks" do
            let text = "a ```js\nx\n``` b ```y``` `c` ```\nz"
            (\block -> (Text.take (block.end - block.start) (Text.drop block.start text), block.language)) <$> codeBlocks text
                @?= [("```js\nx\n```", "js"), ("```y```", ""), ("```\nz", "")]
        ]
