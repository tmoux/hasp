{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Baselines.Parsec (
  dyckParsec,
  sexpParsec,
  jsonParsec,
  ppmParsec,
  csvParsec,
  arithParsec,
  pgnParsec,
  httpParsec,
  tomlParsec,
  promParsec,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isAlpha, isAlphaNum, isDigit, isHexDigit, isLower)
import Grammars (ArithEnv, PgnTally (..), lookupVar)
import Text.Parsec (
  anyChar,
  char,
  eof,
  many,
  option,
  parse,
  satisfy,
  skipMany,
  skipMany1,
  string,
  try,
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

-- ---------------------------------------------------------------------------
-- 6. Arith / IntExp
-- ---------------------------------------------------------------------------

arithParsec :: ByteString -> Either String Int
arithParsec = runParsec ((\f -> f []) <$> (skipWs *> expr <* skipWs))
 where
  isWs c = c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\v' || c == '\f'
  skipWs = skipMany (satisfy isWs)

  identOrKw :: Parser ByteString
  identOrKw = do
    skipWs
    c0 <- satisfy isLower
    rest <- many (satisfy isAlphaNum)
    pure (BS8.pack (c0 : rest))

  expectKw :: ByteString -> Parser ()
  expectKw kw = try $ do
    w <- identOrKw
    if w == kw then pure () else fail "expected keyword"

  isKw w = w == "let" || w == "in" || w == "if" || w == "then" || w == "else"

  varName :: Parser ByteString
  varName = try $ do
    w <- identOrKw
    if isKw w then fail "unexpected keyword" else pure w

  pInt :: Parser Int
  pInt = do
    d0 <- satisfy isDigit
    go (fromEnum d0 - 48)
   where
    go !acc =
      (satisfy isDigit >>= \d -> go (acc * 10 + (fromEnum d - 48)))
        <|> pure acc

  expr :: Parser (ArithEnv -> Int)
  expr = do
    skipWs
    ifExpr <|> letExpr <|> cmpExpr

  ifExpr :: Parser (ArithEnv -> Int)
  ifExpr = do
    expectKw "if"
    c <- expr
    expectKw "then"
    t <- expr
    expectKw "else"
    e <- expr
    pure (\env -> if c env /= 0 then t env else e env)

  letExpr :: Parser (ArithEnv -> Int)
  letExpr = do
    expectKw "let"
    v <- varName
    skipWs
    _ <- char '='
    rhs <- expr
    expectKw "in"
    body <- expr
    pure (\env -> let !val = rhs env in body ((v, val) : env))

  cmpExpr :: Parser (ArithEnv -> Int)
  cmpExpr = addExpr >>= go
   where
    go lhs = do
      skipWs
      (char '=' *> addExpr >>= \rhs -> go (\env -> if lhs env == rhs env then 1 else 0))
        <|> pure lhs

  addExpr :: Parser (ArithEnv -> Int)
  addExpr = mulExpr >>= go
   where
    go lhs = do
      skipWs
      (char '+' *> mulExpr >>= \rhs -> go (\env -> lhs env + rhs env))
        <|> (char '-' *> mulExpr >>= \rhs -> go (\env -> lhs env - rhs env))
        <|> pure lhs

  mulExpr :: Parser (ArithEnv -> Int)
  mulExpr = atomExpr >>= go
   where
    go lhs = do
      skipWs
      (char '*' *> atomExpr >>= \rhs -> go (\env -> lhs env * rhs env))
        <|> pure lhs

  atomExpr :: Parser (ArithEnv -> Int)
  atomExpr = do
    skipWs
    (char '(' *> expr <* skipWs <* char ')')
      <|> ((\ !n _ -> n) <$> pInt)
      <|> ((\v env -> lookupVar v env) <$> varName)

-- ---------------------------------------------------------------------------
-- 7. PGN
-- ---------------------------------------------------------------------------

pgnParsec :: ByteString -> Either String PgnTally
pgnParsec = runParsec (goGames 0 0 0 0)
 where
  isWs c = c == ' ' || c == '\t' || c == '\n' || c == '\r'
  isSymRest c =
    isAlpha c
      || isDigit c
      || c == '-'
      || c == '+'
      || c == '#'
      || c == '='
      || c == '!'
      || c == '?'

  skipWs = skipMany (satisfy isWs)
  skipSym = satisfy isAlpha *> skipMany (satisfy isSymRest)

  skipStr :: Parser ()
  skipStr = do
    skipMany (satisfy (\c -> c /= '"' && c /= '\\'))
    c <- anyChar
    case c of
      '"' -> pure ()
      '\\' -> anyChar *> skipStr
      _ -> fail "invalid pgn string"

  goGames :: Int -> Int -> Int -> Int -> Parser PgnTally
  goGames !w !b !d !u = do
    skipWs
    (char '[' *> skipTagRest *> skipMoreTags *> goMoves w b d u)
      <|> pure (PgnTally w b d u)

  skipTagRest :: Parser ()
  skipTagRest = do
    skipWs
    skipSym
    skipWs
    _ <- char '"'
    skipStr
    skipWs
    _ <- char ']'
    pure ()

  skipMoreTags :: Parser ()
  skipMoreTags = do
    skipWs
    (char '[' *> skipTagRest *> skipMoreTags) <|> pure ()

  goMoves :: Int -> Int -> Int -> Int -> Parser PgnTally
  goMoves !w !b !d !u = do
    skipWs
    (try (string "1-0") *> goGames (w + 1) b d u)
      <|> (try (string "0-1") *> goGames w (b + 1) d u)
      <|> (try (string "1/2-1/2") *> goGames w b (d + 1) u)
      <|> (char '*' *> goGames w b d (u + 1))
      <|> do
        skipMany1 (satisfy isDigit)
        _ <- char '.'
        skipWs
        skipSym
        skipWs
        option () skipSym
        goMoves w b d u

-- ---------------------------------------------------------------------------
-- 8. HTTP/1.1
-- ---------------------------------------------------------------------------

httpParsec :: ByteString -> Either String Int
httpParsec = runParsec (goReqs 0)
 where
  isHdrChar c = isAlpha c || isDigit c || c == '-'

  goReqs :: Int -> Parser Int
  goReqs !acc =
    (httpReq >>= \ !n -> goReqs (acc + n)) <|> pure acc

  httpReq :: Parser Int
  httpReq = do
    _ <-
      try (string "GET ")
        <|> try (string "POST ")
        <|> try (string "PUT ")
        <|> try (string "DELETE ")
        <|> try (string "PATCH ")
        <|> try (string "HEAD ")
        <|> string "OPTIONS "
    _ <- char '/'
    skipMany (satisfy (\c -> c /= ' ' && c /= '\r' && c /= '\n'))
    _ <- char ' '
    _ <- try (string "HTTP/1.1\r\n") <|> string "HTTP/1.0\r\n"
    goHeaders 0

  goHeaders :: Int -> Parser Int
  goHeaders !n =
    (string "\r\n" *> pure n)
      <|> do
        _ <- satisfy isAlpha
        skipMany (satisfy isHdrChar)
        _ <- char ':'
        skipMany1 (satisfy (\c -> c == ' ' || c == '\t'))
        skipMany (satisfy (\c -> c /= '\r' && c /= '\n'))
        _ <- string "\r\n"
        goHeaders (n + 1)

-- ---------------------------------------------------------------------------
-- 9. TOML-subset
-- ---------------------------------------------------------------------------

tomlParsec :: ByteString -> Either String Int
tomlParsec = runParsec (goItems 0)
 where
  isWs c = c == ' ' || c == '\t' || c == '\r' || c == '\n'
  isIdentStart c = isAlpha c || c == '_'
  isIdentRest c = isIdentStart c || isDigit c || c == '-'

  skipWsComments :: Parser ()
  skipWsComments = do
    skipMany (satisfy isWs)
    (char '#' *> skipMany (satisfy (\c -> c /= '\r' && c /= '\n')) *> skipWsComments)
      <|> pure ()

  skipIdent = satisfy isIdentStart *> skipMany (satisfy isIdentRest)

  goItems :: Int -> Parser Int
  goItems !acc = do
    skipWsComments
    (char '[' *> skipSection *> goItems acc)
      <|> (skipIdent *> skipWsComments *> char '=' *> tomlVal *> goItems (acc + 1))
      <|> pure acc

  skipSection :: Parser ()
  skipSection = skipWsComments *> skipIdent *> goDot
   where
    goDot = do
      skipWsComments
      (char '.' *> skipWsComments *> skipIdent *> goDot)
        <|> (() <$ char ']')

  tomlVal :: Parser ()
  tomlVal = do
    skipWsComments
    (char '"' *> skipTomlStr)
      <|> (char '[' *> skipArr)
      <|> (() <$ try (string "true"))
      <|> (() <$ try (string "false"))
      <|> (option () (() <$ char '-') *> skipMany1 (satisfy isDigit))

  skipArr :: Parser ()
  skipArr = do
    skipWsComments
    (() <$ char ']') <|> (tomlVal *> goRest)
   where
    goRest = do
      skipWsComments
      (char ',' *> tomlVal *> goRest) <|> (() <$ char ']')

  skipTomlStr :: Parser ()
  skipTomlStr = do
    skipMany (satisfy (\c -> c /= '"' && c /= '\\' && c /= '\r' && c /= '\n'))
    c <- anyChar
    case c of
      '"' -> pure ()
      '\\' -> do
        e <- anyChar
        if e `elem` ("\"\\bfnrt" :: String)
          then skipTomlStr
          else fail "invalid toml escape"
      _ -> fail "unexpected char in toml string"

-- ---------------------------------------------------------------------------
-- 10. Prometheus Exposition Format
-- ---------------------------------------------------------------------------

promParsec :: ByteString -> Either String Int
promParsec = runParsec (goSamples 0)
 where
  isWs c = c == ' ' || c == '\t' || c == '\r' || c == '\n'
  isIdentStart c = isAlpha c || c == '_' || c == ':'
  isIdentRest c = isIdentStart c || isDigit c

  skipWsComments :: Parser ()
  skipWsComments = do
    skipMany (satisfy isWs)
    (char '#' *> skipMany (satisfy (\c -> c /= '\r' && c /= '\n')) *> skipWsComments)
      <|> pure ()

  skipIdent = satisfy isIdentStart *> skipMany (satisfy isIdentRest)

  skipNum :: Parser ()
  skipNum = do
    option () (() <$ char '-')
    skipMany1 (satisfy isDigit)
    option () (char '.' *> skipMany1 (satisfy isDigit))
    option
      ()
      ( satisfy (\c -> c == 'e' || c == 'E')
          *> option () (() <$ satisfy (\c -> c == '+' || c == '-'))
          *> skipMany1 (satisfy isDigit)
      )

  skipPromStr :: Parser ()
  skipPromStr = do
    skipMany (satisfy (\c -> c /= '"' && c /= '\\' && c /= '\n'))
    c <- anyChar
    case c of
      '"' -> pure ()
      '\\' -> do
        e <- anyChar
        if e == '"' || e == '\\' || e == 'n'
          then skipPromStr
          else fail "invalid prom escape"
      _ -> fail "unexpected char in prom string"

  goSamples :: Int -> Parser Int
  goSamples !acc = do
    skipWsComments
    (promSample >>= \ !n -> goSamples (acc + n)) <|> pure acc

  promSample :: Parser Int
  promSample = do
    skipIdent
    skipWsComments
    !nLabels <- (char '{' *> parseLabels) <|> pure 0
    skipWsComments
    skipNum
    skipWsComments
    option () skipNum
    pure $! nLabels + 1

  parseLabels :: Parser Int
  parseLabels = do
    skipWsComments
    (char '}' *> pure 0) <|> (skipLabelPair *> goMore 1)
   where
    goMore !n = do
      skipWsComments
      (char ',' *> skipWsComments *> skipLabelPair *> goMore (n + 1))
        <|> (char '}' *> pure n)

  skipLabelPair :: Parser ()
  skipLabelPair = skipIdent *> skipWsComments *> char '=' *> skipWsComments *> char '"' *> skipPromStr
