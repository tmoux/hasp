{-# LANGUAGE BangPatterns #-}

module Baselines.Parsec (
  dyckParsec,
  sexpParsec,
  jsonParsec,
  ppmParsec,
  csvParsec,
) where

import Data.ByteString (ByteString)
import Data.Char (isAlpha, isAlphaNum, isDigit, isHexDigit)
import Text.Parsec (
  anyChar,
  char,
  eof,
  option,
  parse,
  satisfy,
  skipMany,
  skipMany1,
  string,
  (<|>),
 )
import Text.Parsec.ByteString (Parser)

runParsec :: Parser a -> ByteString -> Either String a
runParsec p bs = case parse (p <* eof) "<input>" bs of
  Left err -> Left (show err)
  Right a -> Right a

-- ---------------------------------------------------------------------------
-- 1. Dyck
-- ---------------------------------------------------------------------------

dyckParsec :: ByteString -> Either String Int
dyckParsec = runParsec go
 where
  go :: Parser Int
  go =
    ( do
        _ <- char '('
        !inner <- go
        _ <- char ')'
        !rest <- go
        pure $! inner + rest + 1
    )
      <|> pure 0

-- ---------------------------------------------------------------------------
-- 2. S-Expressions
-- ---------------------------------------------------------------------------

sexpParsec :: ByteString -> Either String Int
sexpParsec = runParsec (skipWs *> sexp <* skipWs)
 where
  isWs c = c == ' ' || c == '\t' || c == '\n' || c == '\r'
  skipWs = skipMany (satisfy isWs)

  sexp :: Parser Int
  sexp = do
    skipWs
    (char '(' *> sexpList 0)
      <|> (satisfy isAlpha *> skipMany (satisfy isAlphaNum) *> pure 1)

  sexpList :: Int -> Parser Int
  sexpList !acc = do
    skipWs
    (char ')' *> pure acc)
      <|> do
        !n <- sexp
        sexpList (acc + n)

-- ---------------------------------------------------------------------------
-- 3. JSON
-- ---------------------------------------------------------------------------

jsonParsec :: ByteString -> Either String Int
jsonParsec = runParsec (go 0)
 where
  isWs c = c == ' ' || c == '\t' || c == '\n' || c == '\r'
  skipWs = skipMany (satisfy isWs)

  go :: Int -> Parser Int
  go !acc = do
    skipWs
    (jsonVal >>= \ !n -> go (acc + n)) <|> pure acc

  jsonVal :: Parser Int
  jsonVal = do
    skipWs
    (char '{' *> jsonObj)
      <|> (char '[' *> jsonArr)
      <|> (char '"' *> skipJsonStr *> pure 0)
      <|> (string "true" *> pure 0)
      <|> (string "false" *> pure 0)
      <|> (string "null" *> pure 0)
      <|> (skipJsonNum *> pure 0)

  jsonObj :: Parser Int
  jsonObj = do
    skipWs
    (char '}' *> pure 1)
      <|> (jsonKV >>= \ !n -> jsonObjRest (n + 1))

  jsonObjRest :: Int -> Parser Int
  jsonObjRest !acc = do
    skipWs
    (char ',' *> skipWs *> jsonKV >>= \ !n -> jsonObjRest (acc + n))
      <|> (char '}' *> pure acc)

  jsonKV :: Parser Int
  jsonKV = do
    _ <- char '"'
    skipJsonStr
    skipWs
    _ <- char ':'
    jsonVal

  jsonArr :: Parser Int
  jsonArr = do
    skipWs
    (char ']' *> pure 0)
      <|> (jsonVal >>= jsonArrRest)

  jsonArrRest :: Int -> Parser Int
  jsonArrRest !acc = do
    skipWs
    (char ',' *> jsonVal >>= \ !n -> jsonArrRest (acc + n))
      <|> (char ']' *> pure acc)

  skipJsonStr :: Parser ()
  skipJsonStr = do
    skipMany (satisfy (\c -> c /= '"' && c /= '\\'))
    c <- anyChar
    case c of
      '"' -> pure ()
      '\\' -> do
        e <- anyChar
        case e of
          '"' -> skipJsonStr
          '\\' -> skipJsonStr
          '/' -> skipJsonStr
          'b' -> skipJsonStr
          'f' -> skipJsonStr
          'n' -> skipJsonStr
          'r' -> skipJsonStr
          't' -> skipJsonStr
          'u' -> do
            _ <- satisfy isHexDigit
            _ <- satisfy isHexDigit
            _ <- satisfy isHexDigit
            _ <- satisfy isHexDigit
            skipJsonStr
          _ -> fail "invalid escape"
      _ -> fail "unexpected char"

  skipJsonNum :: Parser ()
  skipJsonNum = do
    _ <- option () (() <$ char '-')
    ( () <$ char '0'
        <|> (satisfy (\c -> c >= '1' && c <= '9') *> skipMany (satisfy isDigit))
      )
    _ <- option () (char '.' *> skipMany1 (satisfy isDigit))
    _ <-
      option
        ()
        ( satisfy (\c -> c == 'e' || c == 'E')
            *> option () (() <$ satisfy (\c -> c == '+' || c == '-'))
            *> skipMany1 (satisfy isDigit)
        )
    pure ()

-- ---------------------------------------------------------------------------
-- 4. PPM
-- ---------------------------------------------------------------------------

ppmParsec :: ByteString -> Either String Bool
ppmParsec = runParsec ppm
 where
  isWs c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

  skipWsComments :: Parser ()
  skipWsComments = do
    skipMany (satisfy isWs)
    (char '#' *> skipMany (satisfy (\c -> c /= '\n' && c /= '\r')) *> skipWsComments)
      <|> pure ()

  pInt :: Parser Int
  pInt = do
    d0 <- satisfy isDigit
    go (fromEnum d0 - 48)
   where
    go !acc =
      (satisfy isDigit >>= \d -> go (acc * 10 + (fromEnum d - 48)))
        <|> pure acc

  ppm :: Parser Bool
  ppm = do
    skipWsComments
    _ <- string "P3"
    skipWsComments
    !w <- pInt
    skipWsComments
    !h <- pInt
    skipWsComments
    !maxv <- pInt
    loopPixels w h maxv 0 0

  loopPixels :: Int -> Int -> Int -> Int -> Int -> Parser Bool
  loopPixels !w !h !maxv !cnt !maxSeen = do
    skipWsComments
    (pInt >>= \ !v -> loopPixels w h maxv (cnt + 1) (max maxSeen v))
      <|> pure (cnt == w * h * 3 && maxSeen <= maxv)

-- ---------------------------------------------------------------------------
-- 5. CSV
-- ---------------------------------------------------------------------------

csvParsec :: ByteString -> Either String Int
csvParsec = runParsec (goRows 0 0 True)
 where
  goRows :: Int -> Int -> Bool -> Parser Int
  goRows !rows !cols !ok =
    ( do
        !rowCols <- csvRow
        if rows == 0
          then goRows 1 rowCols True
          else goRows (rows + 1) cols (ok && rowCols == cols)
    )
      <|> pure (if ok then rows else -1)

  csvRow :: Parser Int
  csvRow = csvField *> goCols 1

  goCols :: Int -> Parser Int
  goCols !n =
    (char ',' *> csvField *> goCols (n + 1))
      <|> (string "\r\n" *> pure n)

  csvField :: Parser ()
  csvField =
    (char '"' *> skipQuoted)
      <|> skipMany1 (satisfy isPlain)

  isPlain c = c /= ',' && c /= '"' && c /= '\r' && c /= '\n'

  skipQuoted :: Parser ()
  skipQuoted = do
    skipMany (satisfy (/= '"'))
    _ <- char '"'
    (char '"' *> skipQuoted) <|> pure ()
