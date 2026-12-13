module Hasp.Error (
  SourcePos (..),
  ErrorItem (..),
  ParseError (..),
  computeSourcePos,
  makeParseError,
  prettyErrorItem,
  prettyParseError,
) where

import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (chr, isPrint)
import Data.List (intercalate)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Word (Word8)
import Numeric (showHex)

-- | 1-based source position within an input buffer.
data SourcePos = SourcePos
  { sourceName :: !String
  , sourceLine :: !Int
  , sourceColumn :: !Int
  }
  deriving (Show, Eq, Ord)

-- | An expected or unexpected item in a 'ParseError'.
data ErrorItem
  = EndOfInput
  | UnexpectedByte !Word8
  | UnexpectedSlice !ByteString
  | LabelItem !String
  | TokenItem !String
  deriving (Show, Eq, Ord)

-- | Structured parse error, following @megaparsec@ conventions.
-- Line and column numbers are computed cold on the error path from 'errOffset'.
data ParseError = ParseError
  { errOffset :: !Int
  , errPos :: !SourcePos
  , errUnexpected :: !(Maybe ErrorItem)
  , errExpected :: !(S.Set ErrorItem)
  }
  deriving (Show, Eq)

{- | Compute 1-based line and UTF-8 column position for a 0-based byte offset.
Counts newlines (@0x0A@) and treats UTF-8 continuation bytes (@0x80..0xBF@)
as part of the current column rather than advancing it.
-}
computeSourcePos :: String -> ByteString -> Int -> SourcePos
computeSourcePos name bs rawOffset = go 0 1 1
 where
  limit = max 0 (min rawOffset (BS.length bs))
  go !i !line !col
    | i >= limit = SourcePos name line col
    | otherwise =
        let !b = BS.index bs i
         in if b == 0x0A
              then go (i + 1) (line + 1) 1
              else
                if (b .&. 0xC0) == 0x80
                  then go (i + 1) line col
                  else go (i + 1) line (col + 1)

-- | Construct a 'ParseError' from a raw byte offset, computing 'SourcePos' cold.
makeParseError ::
  String ->
  ByteString ->
  Int ->
  Maybe ErrorItem ->
  [ErrorItem] ->
  ParseError
makeParseError name bs offset unexp exps =
  ParseError
    { errOffset = offset
    , errPos = computeSourcePos name bs offset
    , errUnexpected = unexp
    , errExpected = S.fromList exps
    }

-- | Render a single 'ErrorItem' for human-readable diagnostics.
prettyErrorItem :: ErrorItem -> String
prettyErrorItem = \case
  EndOfInput -> "end of input"
  UnexpectedByte b -> formatByte b
  UnexpectedSlice s -> show (T.unpack (TE.decodeUtf8With TEE.lenientDecode s))
  LabelItem lbl -> lbl
  TokenItem tok -> tok

formatByte :: Word8 -> String
formatByte b
  | b == 0x0A = "newline"
  | b == 0x0D = "carriage return"
  | b == 0x09 = "tab"
  | b == 0x20 = "space"
  | b < 0x80 && isPrint (chr (fromIntegral b)) = "'" <> [chr (fromIntegral b)] <> "'"
  | otherwise = "byte 0x" <> padHex (showHex b "")
 where
  padHex [h] = ['0', h]
  padHex hs = hs

{- | Render a 'ParseError' with a @megaparsec@-style source line snippet and caret:

> input.json:2:14:
>   |
> 2 |   "count": [1, }
>   |              ^
> unexpected '}'
> expecting value or ']'
-}
prettyParseError :: ByteString -> ParseError -> String
prettyParseError bs err =
  unlines (header : snippetLines <> detailLines)
 where
  pos = errPos err
  namePart = if null pos.sourceName then "<input>" else pos.sourceName
  header =
    namePart
      <> ":"
      <> show pos.sourceLine
      <> ":"
      <> show pos.sourceColumn
      <> ":"

  rawLineStr = extractLine bs pos.sourceLine
  lineNumStr = show pos.sourceLine
  gutterPad = replicate (length lineNumStr) ' '
  rawCaretCol = max 1 pos.sourceColumn
  (lineStr, caretCol) = windowLine 120 rawLineStr rawCaretCol
  caretPad =
    [ if c == '\t' then '\t' else ' '
    | c <- take (caretCol - 1) lineStr
    ]
      <> replicate (max 0 (caretCol - 1 - length lineStr)) ' '

  snippetLines =
    [ gutterPad <> " |"
    , lineNumStr <> " | " <> lineStr
    , gutterPad <> " | " <> caretPad <> "^"
    ]

  unexpLine = case errUnexpected err of
    Nothing -> []
    Just u -> ["unexpected " <> prettyErrorItem u]

  expLine = case S.toList (errExpected err) of
    [] -> []
    xs -> ["expecting " <> formatOrList (map prettyErrorItem xs)]

  detailLines = unexpLine <> expLine

extractLine :: ByteString -> Int -> String
extractLine bs targetLine =
  let rawLines = splitLines bs
   in case drop (max 0 (targetLine - 1)) rawLines of
        (l : _) -> stripCR (T.unpack (TE.decodeUtf8With TEE.lenientDecode l))
        [] -> ""
 where
  splitLines s
    | BS.null s = [BS.empty]
    | otherwise = BS.split 0x0A s
  stripCR s = case reverse s of
    '\r' : rest -> reverse rest
    _ -> s

windowLine :: Int -> String -> Int -> (String, Int)
windowLine maxWidth line col
  | len <= maxWidth = (line, col)
  | otherwise =
      let half = maxWidth `div` 2
          start0 = max 0 (min (len - maxWidth) (col - 1 - half))
          end0 = min len (start0 + maxWidth)
          prefix = if start0 > 0 then "..." else ""
          suffix = if end0 < len then "..." else ""
          sliced = take (end0 - start0) (drop start0 line)
       in (prefix <> sliced <> suffix, col - start0 + length prefix)
 where
  len = length line

formatOrList :: [String] -> String
formatOrList = \case
  [] -> ""
  [x] -> x
  [x, y] -> x <> " or " <> y
  xs -> intercalate ", " (init xs) <> ", or " <> last xs
