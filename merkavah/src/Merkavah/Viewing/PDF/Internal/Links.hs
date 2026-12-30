-- | A PDF's links to what is outside of it. They are annotations, of which @mutool trace@ says nothing.
module Merkavah.Viewing.PDF.Internal.Links (Link (..), script, links) where

import Data.ByteString.Lazy qualified as LazyByteString
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Read qualified as Read
import Merkavah.Viewing.PDF.Internal.Trace (Area (..))

data Link = Link {area :: Area, address :: Text}
    deriving stock (Show)

-- | What @mutool run@ prints the links of a PDF with: a line for each, with its page, its place from the page's lower left corner, and its address.
script :: Text
script =
    Text.unlines
        [ "var pdf = Document.openDocument(scriptArgs[0]);"
        , "for (var i = 0; i < pdf.countPages(); i++) {"
        , "  var page = pdf.loadPage(i), sides = page.getBounds();"
        , "  page.getLinks().forEach(function (link) {"
        , "    var b = link.getBounds(), address = link.getURI();"
        , -- a file is one of its author's
          "    if (link.isExternal() && !/^file:/.test(address)) print(i + 1, b[0], sides[3] - sides[1] - b[3], b[2], sides[3] - sides[1] - b[1], address);"
        , "  });"
        , "}"
        ]

-- | The links of each page, from what the script prints.
links :: LazyByteString.ByteString -> Map Int [Link]
links printed = Map.fromListWith (flip (<>)) [(page, [link]) | Just (page, link) <- map linkOf (Text.lines (Text.decodeUtf8Lenient (LazyByteString.toStrict printed)))]
  where
    linkOf line = case Text.splitOn " " line of
        page : left : bottom : right : top : address
            | Right (number, "") <- Read.decimal page
            , [Right (l, ""), Right (b, ""), Right (r, ""), Right (t, "")] <- map (Read.signed Read.double) [left, bottom, right, top] ->
                Just (number, Link{area = Area{left = l, bottom = b, right = r, top = t}, address = Text.unwords address})
        _ -> Nothing
