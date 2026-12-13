{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Baselines.Megaparsec (
  dyckMegaparsec,
  sexpMegaparsec,
  jsonMegaparsec,
  ppmMegaparsec,
  csvMegaparsec,
  arithMegaparsec,
  pgnMegaparsec,
  httpMegaparsec,
  tomlMegaparsec,
  promMegaparsec,
) where

import Data.ByteString (ByteString)
import Data.Void (Void)
import Data.Word (Word8)
import Grammars (ArithEnv, PgnTally (..), lookupVar)
import Text.Megaparsec (
  Parsec,
  anySingle,
  chunk,
  eof,
  errorBundlePretty,
  lookAhead,
  optional,
  parse,
  satisfy,
  single,
  takeWhile1P,
  takeWhileP,
  try,
  (<|>),
 )
import qualified Text.Megaparsec.Byte.Lexer as ML

type MParser = Parsec Void ByteString

runMP :: MParser a -> ByteString -> Either String a
runMP p bs = case parse (p <* eof) "<input>" bs of
  Left err -> Left (errorBundlePretty err)
  Right a -> Right a

skipWhileP :: (Word8 -> Bool) -> MParser ()
skipWhileP f = () <$ takeWhileP Nothing f

-- ---------------------------------------------------------------------------
-- 1. Dyck
-- ---------------------------------------------------------------------------

dyckMegaparsec :: ByteString -> Either String Int
dyckMegaparsec = runMP go
 where
  go :: MParser Int
  go =
    ( do
        _ <- single 40
        !inner <- go
        _ <- single 41
        !rest <- go
        pure $! inner + rest + 1
    )
      <|> pure 0

-- ---------------------------------------------------------------------------
-- 2. S-Expressions
-- ---------------------------------------------------------------------------

sexpMegaparsec :: ByteString -> Either String Int
sexpMegaparsec = runMP (skipWs *> sexp <* skipWs)
 where
  isWs w = w == 32 || w == 9 || w == 10 || w == 13
  isAlpha w = (w >= 65 && w <= 90) || (w >= 97 && w <= 122)
  isAlphaNum w = isAlpha w || (w >= 48 && w <= 57)

  skipWs = skipWhileP isWs

  sexp :: MParser Int
  sexp = do
    skipWs
    (single 40 *> sexpList 0)
      <|> (satisfy isAlpha *> skipWhileP isAlphaNum *> pure 1)

  sexpList :: Int -> MParser Int
  sexpList !acc = do
    skipWs
    (single 41 *> pure acc)
      <|> do
        !n <- sexp
        sexpList (acc + n)

-- ---------------------------------------------------------------------------
-- 3. JSON
-- ---------------------------------------------------------------------------

jsonMegaparsec :: ByteString -> Either String Int
jsonMegaparsec = runMP (go 0)
 where
  isWs w = w == 32 || w == 9 || w == 10 || w == 13
  isDigit w = w >= 48 && w <= 57
  isHex w = isDigit w || (w >= 65 && w <= 70) || (w >= 97 && w <= 102)

  skipWs = skipWhileP isWs

  go :: Int -> MParser Int
  go !acc = do
    skipWs
    (jsonVal >>= \ !n -> go (acc + n)) <|> pure acc

  jsonVal :: MParser Int
  jsonVal = do
    skipWs
    (single 123 *> jsonObj)
      <|> (single 91 *> jsonArr)
      <|> (single 34 *> skipJsonStr *> pure 0)
      <|> (chunk "true" *> pure 0)
      <|> (chunk "false" *> pure 0)
      <|> (chunk "null" *> pure 0)
      <|> (skipJsonNum *> pure 0)

  jsonObj :: MParser Int
  jsonObj = do
    skipWs
    (single 125 *> pure 1)
      <|> (jsonKV >>= \ !n -> jsonObjRest (n + 1))

  jsonObjRest :: Int -> MParser Int
  jsonObjRest !acc = do
    skipWs
    (single 44 *> skipWs *> jsonKV >>= \ !n -> jsonObjRest (acc + n))
      <|> (single 125 *> pure acc)

  jsonKV :: MParser Int
  jsonKV = do
    _ <- single 34
    skipJsonStr
    skipWs
    _ <- single 58
    jsonVal

  jsonArr :: MParser Int
  jsonArr = do
    skipWs
    (single 93 *> pure 0)
      <|> (jsonVal >>= jsonArrRest)

  jsonArrRest :: Int -> MParser Int
  jsonArrRest !acc = do
    skipWs
    (single 44 *> jsonVal >>= \ !n -> jsonArrRest (acc + n))
      <|> (single 93 *> pure acc)

  skipJsonStr :: MParser ()
  skipJsonStr = do
    skipWhileP (\w -> w /= 34 && w /= 92)
    w <- anySingle
    case w of
      34 -> pure ()
      92 -> do
        e <- anySingle
        case e of
          34 -> skipJsonStr
          92 -> skipJsonStr
          47 -> skipJsonStr
          98 -> skipJsonStr
          102 -> skipJsonStr
          110 -> skipJsonStr
          114 -> skipJsonStr
          116 -> skipJsonStr
          117 -> do
            _ <- satisfy isHex
            _ <- satisfy isHex
            _ <- satisfy isHex
            _ <- satisfy isHex
            skipJsonStr
          _ -> fail "invalid escape"
      _ -> fail "unexpected byte"

  skipJsonNum :: MParser ()
  skipJsonNum = do
    _ <- optional (single 45)
    ( () <$ single 48
        <|> (satisfy (\w -> w >= 49 && w <= 57) *> skipWhileP isDigit)
      )
    _ <- optional (single 46 *> satisfy isDigit *> skipWhileP isDigit)
    _ <-
      optional
        ( satisfy (\w -> w == 101 || w == 69)
            *> optional (satisfy (\w -> w == 43 || w == 45))
            *> satisfy isDigit
            *> skipWhileP isDigit
        )
    pure ()

-- ---------------------------------------------------------------------------
-- 4. PPM
-- ---------------------------------------------------------------------------

ppmMegaparsec :: ByteString -> Either String Bool
ppmMegaparsec = runMP ppm
 where
  isWs w = w == 32 || w == 9 || w == 10 || w == 13

  skipWsComments :: MParser ()
  skipWsComments = do
    skipWhileP isWs
    (single 35 *> skipWhileP (\w -> w /= 10 && w /= 13) *> skipWsComments)
      <|> pure ()

  ppm :: MParser Bool
  ppm = do
    skipWsComments
    _ <- chunk "P3"
    skipWsComments
    !w <- ML.decimal
    skipWsComments
    !h <- ML.decimal
    skipWsComments
    !maxv <- ML.decimal
    loopPixels w h maxv 0 0

  loopPixels :: Int -> Int -> Int -> Int -> Int -> MParser Bool
  loopPixels !w !h !maxv !cnt !maxSeen = do
    skipWsComments
    (ML.decimal >>= \ !v -> loopPixels w h maxv (cnt + 1) (max maxSeen v))
      <|> pure (cnt == w * h * 3 && maxSeen <= maxv)

-- ---------------------------------------------------------------------------
-- 5. CSV
-- ---------------------------------------------------------------------------

csvMegaparsec :: ByteString -> Either String Int
csvMegaparsec = runMP (goRows 0 0 True)
 where
  goRows :: Int -> Int -> Bool -> MParser Int
  goRows !rows !cols !ok =
    ( do
        !rowCols <- csvRow
        if rows == 0
          then goRows 1 rowCols True
          else goRows (rows + 1) cols (ok && rowCols == cols)
    )
      <|> pure (if ok then rows else -1)

  csvRow :: MParser Int
  csvRow = csvField *> goCols 1

  goCols :: Int -> MParser Int
  goCols !n =
    (single 44 *> csvField *> goCols (n + 1))
      <|> (chunk "\r\n" *> pure n)

  csvField :: MParser ()
  csvField =
    (single 34 *> skipQuoted)
      <|> (() <$ takeWhile1P Nothing isPlain)

  isPlain w = w /= 44 && w /= 34 && w /= 13 && w /= 10

  skipQuoted :: MParser ()
  skipQuoted = do
    skipWhileP (/= 34)
    _ <- single 34
    (single 34 *> skipQuoted) <|> pure ()

-- ---------------------------------------------------------------------------
-- 6. Arith / IntExp
-- ---------------------------------------------------------------------------

arithMegaparsec :: ByteString -> Either String Int
arithMegaparsec = runMP ((\f -> f []) <$> (skipWs *> expr <* skipWs))
 where
  isWs w = w == 32 || w == 9 || w == 10 || w == 13 || w == 11 || w == 12
  isLower w = w >= 97 && w <= 122
  isAlphaNum w = (w >= 97 && w <= 122) || (w >= 65 && w <= 90) || (w >= 48 && w <= 57)

  skipWs = skipWhileP isWs

  identOrKw :: MParser ByteString
  identOrKw = do
    skipWs
    _ <- lookAhead (satisfy isLower)
    takeWhile1P Nothing isAlphaNum

  expectKw :: ByteString -> MParser ()
  expectKw kw = try $ do
    w <- identOrKw
    if w == kw then pure () else fail "expected keyword"

  isKw w = w == "let" || w == "in" || w == "if" || w == "then" || w == "else"

  varName :: MParser ByteString
  varName = try $ do
    w <- identOrKw
    if isKw w then fail "unexpected keyword" else pure w

  expr :: MParser (ArithEnv -> Int)
  expr = do
    skipWs
    ifExpr <|> letExpr <|> cmpExpr

  ifExpr :: MParser (ArithEnv -> Int)
  ifExpr = do
    expectKw "if"
    c <- expr
    expectKw "then"
    t <- expr
    expectKw "else"
    e <- expr
    pure (\env -> if c env /= 0 then t env else e env)

  letExpr :: MParser (ArithEnv -> Int)
  letExpr = do
    expectKw "let"
    v <- varName
    skipWs
    _ <- single 61
    rhs <- expr
    expectKw "in"
    body <- expr
    pure (\env -> let !val = rhs env in body ((v, val) : env))

  cmpExpr :: MParser (ArithEnv -> Int)
  cmpExpr = addExpr >>= go
   where
    go lhs = do
      skipWs
      (single 61 *> addExpr >>= \rhs -> go (\env -> if lhs env == rhs env then 1 else 0))
        <|> pure lhs

  addExpr :: MParser (ArithEnv -> Int)
  addExpr = mulExpr >>= go
   where
    go lhs = do
      skipWs
      (single 43 *> mulExpr >>= \rhs -> go (\env -> lhs env + rhs env))
        <|> (single 45 *> mulExpr >>= \rhs -> go (\env -> lhs env - rhs env))
        <|> pure lhs

  mulExpr :: MParser (ArithEnv -> Int)
  mulExpr = atomExpr >>= go
   where
    go lhs = do
      skipWs
      (single 42 *> atomExpr >>= \rhs -> go (\env -> lhs env * rhs env))
        <|> pure lhs

  atomExpr :: MParser (ArithEnv -> Int)
  atomExpr = do
    skipWs
    (single 40 *> expr <* skipWs <* single 41)
      <|> ((\ !n _ -> n) <$> ML.decimal)
      <|> ((\v env -> lookupVar v env) <$> varName)

-- ---------------------------------------------------------------------------
-- 7. PGN
-- ---------------------------------------------------------------------------

pgnMegaparsec :: ByteString -> Either String PgnTally
pgnMegaparsec = runMP (goGames 0 0 0 0)
 where
  isWs w = w == 32 || w == 9 || w == 10 || w == 13
  isAlpha w = (w >= 65 && w <= 90) || (w >= 97 && w <= 122)
  isDigit w = w >= 48 && w <= 57
  isSymRest w =
    isAlpha w
      || isDigit w
      || w == 45
      || w == 43
      || w == 35
      || w == 61
      || w == 33
      || w == 63

  skipWs = skipWhileP isWs

  skipSym :: MParser ()
  skipSym = satisfy isAlpha *> skipWhileP isSymRest

  skipStr :: MParser ()
  skipStr = do
    skipWhileP (\w -> w /= 34 && w /= 92)
    w <- anySingle
    case w of
      34 -> pure ()
      92 -> anySingle *> skipStr
      _ -> fail "invalid pgn string"

  goGames :: Int -> Int -> Int -> Int -> MParser PgnTally
  goGames !w !b !d !u = do
    skipWs
    (single 91 *> skipTagRest *> skipMoreTags *> goMoves w b d u)
      <|> pure (PgnTally w b d u)

  skipTagRest :: MParser ()
  skipTagRest = do
    skipWs
    skipSym
    skipWs
    _ <- single 34
    skipStr
    skipWs
    _ <- single 93
    pure ()

  skipMoreTags :: MParser ()
  skipMoreTags = do
    skipWs
    (single 91 *> skipTagRest *> skipMoreTags) <|> pure ()

  goMoves :: Int -> Int -> Int -> Int -> MParser PgnTally
  goMoves !w !b !d !u = do
    skipWs
    (try (chunk "1-0") *> goGames (w + 1) b d u)
      <|> (try (chunk "0-1") *> goGames w (b + 1) d u)
      <|> (try (chunk "1/2-1/2") *> goGames w b (d + 1) u)
      <|> (single 42 *> goGames w b d (u + 1))
      <|> do
        _ <- satisfy isDigit
        skipWhileP isDigit
        _ <- single 46
        skipWs
        skipSym
        skipWs
        _ <- optional skipSym
        goMoves w b d u

-- ---------------------------------------------------------------------------
-- 8. HTTP/1.1
-- ---------------------------------------------------------------------------

httpMegaparsec :: ByteString -> Either String Int
httpMegaparsec = runMP (goReqs 0)
 where
  isAlpha w = (w >= 65 && w <= 90) || (w >= 97 && w <= 122)
  isHdrChar w = isAlpha w || (w >= 48 && w <= 57) || w == 45

  goReqs :: Int -> MParser Int
  goReqs !acc =
    (httpReq >>= \ !n -> goReqs (acc + n)) <|> pure acc

  httpReq :: MParser Int
  httpReq = do
    _ <-
      try (chunk "GET ")
        <|> try (chunk "POST ")
        <|> try (chunk "PUT ")
        <|> try (chunk "DELETE ")
        <|> try (chunk "PATCH ")
        <|> try (chunk "HEAD ")
        <|> chunk "OPTIONS "
    _ <- single 47
    skipWhileP (\w -> w /= 32 && w /= 13 && w /= 10)
    _ <- single 32
    _ <- try (chunk "HTTP/1.1\r\n") <|> chunk "HTTP/1.0\r\n"
    goHeaders 0

  goHeaders :: Int -> MParser Int
  goHeaders !n =
    (chunk "\r\n" *> pure n)
      <|> do
        _ <- satisfy isAlpha
        skipWhileP isHdrChar
        _ <- single 58
        _ <- satisfy (\w -> w == 32 || w == 9)
        skipWhileP (\w -> w == 32 || w == 9)
        skipWhileP (\w -> w /= 13 && w /= 10)
        _ <- chunk "\r\n"
        goHeaders (n + 1)

-- ---------------------------------------------------------------------------
-- 9. TOML-subset
-- ---------------------------------------------------------------------------

tomlMegaparsec :: ByteString -> Either String Int
tomlMegaparsec = runMP (goItems 0)
 where
  isWs w = w == 32 || w == 9 || w == 13 || w == 10
  isDigit w = w >= 48 && w <= 57
  isIdentStart w = (w >= 65 && w <= 90) || (w >= 97 && w <= 122) || w == 95
  isIdentRest w = isIdentStart w || isDigit w || w == 45

  skipWsComments :: MParser ()
  skipWsComments = do
    skipWhileP isWs
    (single 35 *> skipWhileP (\w -> w /= 13 && w /= 10) *> skipWsComments)
      <|> pure ()

  skipIdent = satisfy isIdentStart *> skipWhileP isIdentRest

  goItems :: Int -> MParser Int
  goItems !acc = do
    skipWsComments
    (single 91 *> skipSection *> goItems acc)
      <|> (skipIdent *> skipWsComments *> single 61 *> tomlVal *> goItems (acc + 1))
      <|> pure acc

  skipSection :: MParser ()
  skipSection = skipWsComments *> skipIdent *> goDot
   where
    goDot = do
      skipWsComments
      (single 46 *> skipWsComments *> skipIdent *> goDot)
        <|> (() <$ single 93)

  tomlVal :: MParser ()
  tomlVal = do
    skipWsComments
    (single 34 *> skipTomlStr)
      <|> (single 91 *> skipArr)
      <|> (() <$ chunk "true")
      <|> (() <$ chunk "false")
      <|> (optional (single 45) *> satisfy isDigit *> skipWhileP isDigit)

  skipArr :: MParser ()
  skipArr = do
    skipWsComments
    (() <$ single 93) <|> (tomlVal *> goRest)
   where
    goRest = do
      skipWsComments
      (single 44 *> tomlVal *> goRest) <|> (() <$ single 93)

  skipTomlStr :: MParser ()
  skipTomlStr = do
    skipWhileP (\w -> w /= 34 && w /= 92 && w /= 13 && w /= 10)
    w <- anySingle
    case w of
      34 -> pure ()
      92 -> do
        e <- anySingle
        case e of
          34 -> skipTomlStr
          92 -> skipTomlStr
          98 -> skipTomlStr
          102 -> skipTomlStr
          110 -> skipTomlStr
          114 -> skipTomlStr
          116 -> skipTomlStr
          _ -> fail "invalid toml escape"
      _ -> fail "unexpected byte in toml string"

-- ---------------------------------------------------------------------------
-- 10. Prometheus Exposition Format
-- ---------------------------------------------------------------------------

promMegaparsec :: ByteString -> Either String Int
promMegaparsec = runMP (goSamples 0)
 where
  isWs w = w == 32 || w == 9 || w == 13 || w == 10
  isDigit w = w >= 48 && w <= 57
  isIdentStart w = (w >= 65 && w <= 90) || (w >= 97 && w <= 122) || w == 95 || w == 58
  isIdentRest w = isIdentStart w || isDigit w

  skipWsComments :: MParser ()
  skipWsComments = do
    skipWhileP isWs
    (single 35 *> skipWhileP (\w -> w /= 13 && w /= 10) *> skipWsComments)
      <|> pure ()

  skipIdent = satisfy isIdentStart *> skipWhileP isIdentRest

  skipNum :: MParser ()
  skipNum = do
    _ <- optional (single 45)
    _ <- satisfy isDigit
    skipWhileP isDigit
    _ <- optional (single 46 *> satisfy isDigit *> skipWhileP isDigit)
    _ <-
      optional
        ( satisfy (\c -> c == 101 || c == 69)
            *> optional (satisfy (\c -> c == 43 || c == 45))
            *> satisfy isDigit
            *> skipWhileP isDigit
        )
    pure ()

  skipPromStr :: MParser ()
  skipPromStr = do
    skipWhileP (\w -> w /= 34 && w /= 92 && w /= 10)
    w <- anySingle
    case w of
      34 -> pure ()
      92 -> do
        e <- anySingle
        case e of
          34 -> skipPromStr
          92 -> skipPromStr
          110 -> skipPromStr
          _ -> fail "invalid prom escape"
      _ -> fail "unexpected byte in prom string"

  goSamples :: Int -> MParser Int
  goSamples !acc = do
    skipWsComments
    (promSample >>= \ !n -> goSamples (acc + n)) <|> pure acc

  promSample :: MParser Int
  promSample = do
    skipIdent
    skipWsComments
    !nLabels <- (single 123 *> parseLabels) <|> pure 0
    skipWsComments
    skipNum
    skipWsComments
    _ <- optional skipNum
    pure $! nLabels + 1

  parseLabels :: MParser Int
  parseLabels = do
    skipWsComments
    (single 125 *> pure 0) <|> (skipLabelPair *> goMore 1)
   where
    goMore !n = do
      skipWsComments
      (single 44 *> skipWsComments *> skipLabelPair *> goMore (n + 1))
        <|> (single 125 *> pure n)

  skipLabelPair :: MParser ()
  skipLabelPair = skipIdent *> skipWsComments *> single 61 *> skipWsComments *> single 34 *> skipPromStr
