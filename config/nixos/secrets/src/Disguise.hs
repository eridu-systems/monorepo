{-# LANGUAGE CApiFFI #-}
{-# OPTIONS_GHC -optc-D_GNU_SOURCE #-}

-- | How a real value in an answer becomes the fake again.
module Disguise (Pair (..), replace, Disguise, disguise, whole, feed) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Char (toLower)
import Data.Function (on)
import Data.List (nubBy)
import Foreign (Ptr, minusPtr, nullPtr)
import Foreign.C (CChar, CSize (..))
import Network.HTTP.Types (urlEncode)
import System.IO.Unsafe (unsafePerformIO)

data Pair = Pair {real, fake :: ByteString}

-- | The first for the second, everywhere in the third.
replace :: ByteString -> ByteString -> ByteString -> ByteString
replace old new text = maybe text (ByteString.concat . pieces text) (find old text)
  where
    pieces rest at = ByteString.take at rest : new : maybe [after] (pieces after) (find old after)
      where
        after = ByteString.drop (at + ByteString.length old) rest

-- | Where the first begins in the second. An answer is searched for dozens of forms, for which breakSubstring is some thirty times too slow.
find :: ByteString -> ByteString -> Maybe Int
find sought text = unsafePerformIO $
    unsafeUseAsCStringLen sought \(needle, needleSize) -> unsafeUseAsCStringLen text \(start, size) -> do
        found <- memmem start (fromIntegral size) needle (fromIntegral needleSize)
        pure (if found == nullPtr then Nothing else Just (found `minusPtr` start))

foreign import capi unsafe "string.h memmem" memmem :: Ptr CChar -> CSize -> Ptr CChar -> CSize -> IO (Ptr CChar)

-- | The real values in each way that a site may write them, and what stands in for each, which is as long.
newtype Disguise = Disguise [(ByteString, ByteString)]

disguise :: [Pair] -> Disguise
disguise pairs = Disguise (nubBy ((==) `on` fst) (concatMap forms pairs))
  where
    forms Pair{real, fake} = zipWith standIn (written real) (written fake)
    standIn form other
        | ByteString.length form == ByteString.length other = (form, other)
        | otherwise = (form, Char8.map (const '*') form)

-- | In an order that is the same for every value. Of base64 there are three, by where in it the value begins, each without the characters that its neighbours have a part in.
written :: ByteString -> [ByteString]
written plain =
    forms
        <> percent
        <> map lowerEscapes percent
        <> [json, slashed json, script, slashed script, html "&#x27;", html "&#39;", escape markup plain]
  where
    forms = plain : encoded <> map (Char8.map forURL) encoded
    encoded = [base64 0 0, base64 1 2, base64 2 3]
    base64 before start =
        ByteString.drop start (ByteString.take ((before + ByteString.length plain) * 8 `div` 6) (Base64.encode (ByteString.replicate before 0 <> plain)))
    forURL = \case '+' -> '-'; '/' -> '_'; c -> c
    percent = urlEncode True <$> forms
    escape substitutes = Char8.concatMap \c -> maybe (Char8.singleton c) id (lookup c substitutes)
    json = escape quoted plain
    script = escape (quoted <> [('<', "\\u003c"), ('>', "\\u003e"), ('&', "\\u0026"), ('\'', "\\u0027")]) plain
    quoted = [('"', "\\\""), ('\\', "\\\\")]
    slashed = replace "/" "\\/"
    html apostrophe = escape (markup <> [('"', "&quot;"), ('\'', apostrophe)]) plain
    markup = [('&', "&amp;"), ('<', "&lt;"), ('>', "&gt;")]

lowerEscapes :: ByteString -> ByteString
lowerEscapes text = case Char8.break (== '%') text of
    (before, "") -> before
    (before, rest) -> before <> Char8.map toLower (ByteString.take 3 rest) <> lowerEscapes (ByteString.drop 3 rest)

whole :: Disguise -> ByteString -> ByteString
whole (Disguise forms) text = foldl' (\done (form, standIn) -> replace form standIn done) text forms

{- | From what is held back and the next chunk, or "" at the end, to what goes on and what is held back now.
The end of a chunk waits for the next if it has no space in it, whether or not a value begins so: if only a value's beginning waited, a site that echoes would tell who watches the clock how the value begins.
-}
feed :: Disguise -> ByteString -> ByteString -> (ByteString, ByteString)
feed _ held "" = (held, "")
feed (Disguise forms) held chunk = first (start <>) (Char8.spanEnd (`notElem` [' ', '\t', '\r', '\n']) end)
  where
    text = whole (Disguise forms) (held <> chunk)
    (start, end) = ByteString.splitAt (ByteString.length text - longest + 1) text
    longest = maximum (1 : map (ByteString.length . fst) forms)
