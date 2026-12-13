{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Baselines.Attoparsec (
  dyckAttoparsec,
  sexpAttoparsec,
  jsonAttoparsec,
  ppmAttoparsec,
  csvAttoparsec,
  arithAttoparsec,
  pgnAttoparsec,
  httpAttoparsec,
  tomlAttoparsec,
  promAttoparsec,
) where

import Control.Applicative ((<|>))
import Data.Attoparsec.ByteString (
  Parser,
  anyWord8,
  endOfInput,
  option,
  parseOnly,
  peekWord8,
  satisfy,
  skipWhile,
  string,
  takeWhile,
  word8,
 )
import Data.Attoparsec.ByteString.Char8 (decimal)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Grammars (ArithEnv, PgnTally (..), lookupVar)
import Prelude hiding (takeWhile)

runAP :: Parser a -> ByteString -> Either String a
runAP p = parseOnly (p <* endOfInput)

-- ---------------------------------------------------------------------------
-- 1. Dyck
-- ---------------------------------------------------------------------------

dyckAttoparsec :: ByteString -> Either String Int
dyckAttoparsec = runAP go
 where
  go :: Parser Int
  go = do
    mw <- peekWord8
    case mw of
      Just 40 -> do
        _ <- anyWord8
        !inner <- go
        _ <- word8 41
        !rest <- go
        pure $! inner + rest + 1
      _ -> pure 0

-- ---------------------------------------------------------------------------
-- 2. S-Expressions
-- ---------------------------------------------------------------------------

sexpAttoparsec :: ByteString -> Either String Int
sexpAttoparsec = runAP (skipWs *> sexp <* skipWs)
 where
  isWs w = w == 32 || w == 9 || w == 10 || w == 13
  isAlpha w = (w >= 65 && w <= 90) || (w >= 97 && w <= 122)
  isAlphaNum w = isAlpha w || (w >= 48 && w <= 57)

  skipWs = skipWhile isWs

  sexp :: Parser Int
  sexp = do
    skipWs
    mw <- peekWord8
    case mw of
      Just 40 -> anyWord8 *> sexpList 0
      _ -> satisfy isAlpha *> skipWhile isAlphaNum *> pure 1

  sexpList :: Int -> Parser Int
  sexpList !acc = do
    skipWs
    mw <- peekWord8
    case mw of
      Just 41 -> anyWord8 *> pure acc
      _ -> do
        !n <- sexp
        sexpList (acc + n)

-- ---------------------------------------------------------------------------
-- 3. JSON
-- ---------------------------------------------------------------------------

jsonAttoparsec :: ByteString -> Either String Int
jsonAttoparsec = runAP (go 0)
 where
  isWs w = w == 32 || w == 9 || w == 10 || w == 13
  isDigit w = w >= 48 && w <= 57
  isHex w = isDigit w || (w >= 65 && w <= 70) || (w >= 97 && w <= 102)

  skipWs = skipWhile isWs

  go :: Int -> Parser Int
  go !acc = do
    skipWs
    mw <- peekWord8
    case mw of
      Nothing -> pure acc
      Just _ -> do
        !n <- jsonVal
        go (acc + n)

  jsonVal :: Parser Int
  jsonVal = do
    skipWs
    mw <- peekWord8
    case mw of
      Just 123 -> anyWord8 *> jsonObj
      Just 91 -> anyWord8 *> jsonArr
      Just 34 -> anyWord8 *> skipJsonStr *> pure 0
      Just 116 -> string "true" *> pure 0
      Just 102 -> string "false" *> pure 0
      Just 110 -> string "null" *> pure 0
      _ -> skipJsonNum *> pure 0

  jsonObj :: Parser Int
  jsonObj = do
    skipWs
    mw <- peekWord8
    case mw of
      Just 125 -> anyWord8 *> pure 1
      _ -> do
        !n <- jsonKV
        jsonObjRest (n + 1)

  jsonObjRest :: Int -> Parser Int
  jsonObjRest !acc = do
    skipWs
    w <- anyWord8
    case w of
      44 -> do
        skipWs
        !n <- jsonKV
        jsonObjRest (acc + n)
      125 -> pure acc
      _ -> fail "expected , or }"

  jsonKV :: Parser Int
  jsonKV = do
    _ <- word8 34
    skipJsonStr
    skipWs
    _ <- word8 58
    jsonVal

  jsonArr :: Parser Int
  jsonArr = do
    skipWs
    mw <- peekWord8
    case mw of
      Just 93 -> anyWord8 *> pure 0
      _ -> do
        !n <- jsonVal
        jsonArrRest n

  jsonArrRest :: Int -> Parser Int
  jsonArrRest !acc = do
    skipWs
    w <- anyWord8
    case w of
      44 -> do
        !n <- jsonVal
        jsonArrRest (acc + n)
      93 -> pure acc
      _ -> fail "expected , or ]"

  skipJsonStr :: Parser ()
  skipJsonStr = do
    skipWhile (\w -> w /= 34 && w /= 92)
    w <- anyWord8
    case w of
      34 -> pure ()
      92 -> do
        e <- anyWord8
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
      _ -> fail "unexpected byte in json string"

  skipJsonNum :: Parser ()
  skipJsonNum = do
    _ <- option () (word8 45 *> pure ())
    w <- anyWord8
    if w == 48
      then pure ()
      else
        if w >= 49 && w <= 57
          then skipWhile isDigit
          else fail "invalid json number"
    mw1 <- peekWord8
    case mw1 of
      Just 46 -> anyWord8 *> satisfy isDigit *> skipWhile isDigit
      _ -> pure ()
    mw2 <- peekWord8
    case mw2 of
      Just e | e == 101 || e == 69 -> do
        _ <- anyWord8
        _ <- option () (satisfy (\c -> c == 43 || c == 45) *> pure ())
        _ <- satisfy isDigit
        skipWhile isDigit
      _ -> pure ()

-- ---------------------------------------------------------------------------
-- 4. PPM
-- ---------------------------------------------------------------------------

ppmAttoparsec :: ByteString -> Either String Bool
ppmAttoparsec = runAP ppm
 where
  isWs w = w == 32 || w == 9 || w == 10 || w == 13

  skipWsComments :: Parser ()
  skipWsComments = do
    skipWhile isWs
    mw <- peekWord8
    case mw of
      Just 35 -> skipWhile (\w -> w /= 10 && w /= 13) *> skipWsComments
      _ -> pure ()

  ppm :: Parser Bool
  ppm = do
    skipWsComments
    _ <- string "P3"
    skipWsComments
    !w <- decimal
    skipWsComments
    !h <- decimal
    skipWsComments
    !maxv <- decimal
    loopPixels w h maxv 0 0

  loopPixels :: Int -> Int -> Int -> Int -> Int -> Parser Bool
  loopPixels !w !h !maxv !cnt !maxSeen = do
    skipWsComments
    mw <- peekWord8
    case mw of
      Nothing -> pure $! cnt == w * h * 3 && maxSeen <= maxv
      Just _ -> do
        !v <- decimal
        loopPixels w h maxv (cnt + 1) (max maxSeen v)

-- ---------------------------------------------------------------------------
-- 5. CSV
-- ---------------------------------------------------------------------------

csvAttoparsec :: ByteString -> Either String Int
csvAttoparsec = runAP (goRows 0 0 True)
 where
  goRows :: Int -> Int -> Bool -> Parser Int
  goRows !rows !cols !ok = do
    mw <- peekWord8
    case mw of
      Nothing -> pure $! if ok then rows else -1
      Just _ -> do
        !rowCols <- csvRow
        if rows == 0
          then goRows 1 rowCols True
          else goRows (rows + 1) cols (ok && rowCols == cols)

  csvRow :: Parser Int
  csvRow = csvField *> goCols 1

  goCols :: Int -> Parser Int
  goCols !n = do
    w <- anyWord8
    case w of
      44 -> csvField *> goCols (n + 1)
      13 -> word8 10 *> pure n
      _ -> fail "expected , or CRLF"

  csvField :: Parser ()
  csvField = do
    mw <- peekWord8
    case mw of
      Just 34 -> anyWord8 *> skipQuoted
      _ -> satisfy isPlain *> skipWhile isPlain

  isPlain w = w /= 44 && w /= 34 && w /= 13 && w /= 10

  skipQuoted :: Parser ()
  skipQuoted = do
    skipWhile (/= 34)
    _ <- word8 34
    mw <- peekWord8
    case mw of
      Just 34 -> anyWord8 *> skipQuoted
      _ -> pure ()

-- ---------------------------------------------------------------------------
-- 6. Arith / IntExp
-- ---------------------------------------------------------------------------

arithAttoparsec :: ByteString -> Either String Int
arithAttoparsec = runAP ((\f -> f []) <$> (skipWs *> expr <* skipWs))
 where
  isWs w = w == 32 || w == 9 || w == 10 || w == 13 || w == 11 || w == 12
  isLower w = w >= 97 && w <= 122
  isAlphaNum w = (w >= 97 && w <= 122) || (w >= 65 && w <= 90) || (w >= 48 && w <= 57)

  skipWs = skipWhile isWs

  identOrKw :: Parser ByteString
  identOrKw = do
    skipWs
    w <- satisfy isLower
    rest <- takeWhile isAlphaNum
    pure (BS.cons w rest)

  expectKw :: ByteString -> Parser ()
  expectKw kw = do
    w <- identOrKw
    if w == kw then pure () else fail "expected keyword"

  isKw w = w == "let" || w == "in" || w == "if" || w == "then" || w == "else"

  varName :: Parser ByteString
  varName = do
    w <- identOrKw
    if isKw w then fail "unexpected keyword" else pure w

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
    _ <- word8 61
    rhs <- expr
    expectKw "in"
    body <- expr
    pure (\env -> let !val = rhs env in body ((v, val) : env))

  cmpExpr :: Parser (ArithEnv -> Int)
  cmpExpr = addExpr >>= go
   where
    go lhs = do
      skipWs
      mw <- peekWord8
      case mw of
        Just 61 -> anyWord8 *> addExpr >>= \rhs -> go (\env -> if lhs env == rhs env then 1 else 0)
        _ -> pure lhs

  addExpr :: Parser (ArithEnv -> Int)
  addExpr = mulExpr >>= go
   where
    go lhs = do
      skipWs
      mw <- peekWord8
      case mw of
        Just 43 -> anyWord8 *> mulExpr >>= \rhs -> go (\env -> lhs env + rhs env)
        Just 45 -> anyWord8 *> mulExpr >>= \rhs -> go (\env -> lhs env - rhs env)
        _ -> pure lhs

  mulExpr :: Parser (ArithEnv -> Int)
  mulExpr = atomExpr >>= go
   where
    go lhs = do
      skipWs
      mw <- peekWord8
      case mw of
        Just 42 -> anyWord8 *> atomExpr >>= \rhs -> go (\env -> lhs env * rhs env)
        _ -> pure lhs

  atomExpr :: Parser (ArithEnv -> Int)
  atomExpr = do
    skipWs
    mw <- peekWord8
    case mw of
      Just 40 -> anyWord8 *> expr <* skipWs <* word8 41
      Just w | w >= 48 && w <= 57 -> (\ !n _ -> n) <$> decimal
      _ -> (\v env -> lookupVar v env) <$> varName

-- ---------------------------------------------------------------------------
-- 7. PGN
-- ---------------------------------------------------------------------------

pgnAttoparsec :: ByteString -> Either String PgnTally
pgnAttoparsec = runAP (goGames 0 0 0 0)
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

  skipWs = skipWhile isWs

  skipSym :: Parser ()
  skipSym = satisfy isAlpha *> skipWhile isSymRest

  skipStr :: Parser ()
  skipStr = do
    skipWhile (\w -> w /= 34 && w /= 92)
    w <- anyWord8
    case w of
      34 -> pure ()
      92 -> anyWord8 *> skipStr
      _ -> fail "invalid pgn string"

  goGames :: Int -> Int -> Int -> Int -> Parser PgnTally
  goGames !w !b !d !u = do
    skipWs
    mw <- peekWord8
    case mw of
      Just 91 -> anyWord8 *> skipTagRest *> skipMoreTags *> goMoves w b d u
      _ -> pure (PgnTally w b d u)

  skipTagRest :: Parser ()
  skipTagRest = do
    skipWs
    skipSym
    skipWs
    _ <- word8 34
    skipStr
    skipWs
    _ <- word8 93
    pure ()

  skipMoreTags :: Parser ()
  skipMoreTags = do
    skipWs
    mw <- peekWord8
    case mw of
      Just 91 -> anyWord8 *> skipTagRest *> skipMoreTags
      _ -> pure ()

  goMoves :: Int -> Int -> Int -> Int -> Parser PgnTally
  goMoves !w !b !d !u = do
    skipWs
    (string "1-0" *> goGames (w + 1) b d u)
      <|> (string "0-1" *> goGames w (b + 1) d u)
      <|> (string "1/2-1/2" *> goGames w b (d + 1) u)
      <|> (word8 42 *> goGames w b d (u + 1))
      <|> do
        _ <- satisfy isDigit
        skipWhile isDigit
        _ <- word8 46
        skipWs
        skipSym
        skipWs
        mw <- peekWord8
        case mw of
          Just c | isAlpha c -> skipSym
          _ -> pure ()
        goMoves w b d u

-- ---------------------------------------------------------------------------
-- 8. HTTP/1.1
-- ---------------------------------------------------------------------------

httpAttoparsec :: ByteString -> Either String Int
httpAttoparsec = runAP (goReqs 0)
 where
  isAlpha w = (w >= 65 && w <= 90) || (w >= 97 && w <= 122)
  isHdrChar w = isAlpha w || (w >= 48 && w <= 57) || w == 45

  goReqs :: Int -> Parser Int
  goReqs !acc = do
    mw <- peekWord8
    case mw of
      Nothing -> pure acc
      Just _ -> httpReq >>= \ !n -> goReqs (acc + n)

  httpReq :: Parser Int
  httpReq = do
    _ <-
      string "GET "
        <|> string "POST "
        <|> string "PUT "
        <|> string "DELETE "
        <|> string "PATCH "
        <|> string "HEAD "
        <|> string "OPTIONS "
    _ <- word8 47
    skipWhile (\w -> w /= 32 && w /= 13 && w /= 10)
    _ <- word8 32
    _ <- string "HTTP/1.1\r\n" <|> string "HTTP/1.0\r\n"
    goHeaders 0

  goHeaders :: Int -> Parser Int
  goHeaders !n = do
    mw <- peekWord8
    case mw of
      Just 13 -> string "\r\n" *> pure n
      _ -> do
        _ <- satisfy isAlpha
        skipWhile isHdrChar
        _ <- word8 58
        _ <- satisfy (\w -> w == 32 || w == 9)
        skipWhile (\w -> w == 32 || w == 9)
        skipWhile (\w -> w /= 13 && w /= 10)
        _ <- string "\r\n"
        goHeaders (n + 1)

-- ---------------------------------------------------------------------------
-- 9. TOML-subset
-- ---------------------------------------------------------------------------

tomlAttoparsec :: ByteString -> Either String Int
tomlAttoparsec = runAP (goItems 0)
 where
  isWs w = w == 32 || w == 9 || w == 13 || w == 10
  isDigit w = w >= 48 && w <= 57
  isIdentStart w = (w >= 65 && w <= 90) || (w >= 97 && w <= 122) || w == 95
  isIdentRest w = isIdentStart w || isDigit w || w == 45

  skipWsComments :: Parser ()
  skipWsComments = do
    skipWhile isWs
    mw <- peekWord8
    case mw of
      Just 35 -> skipWhile (\w -> w /= 13 && w /= 10) *> skipWsComments
      _ -> pure ()

  skipIdent = satisfy isIdentStart *> skipWhile isIdentRest

  goItems :: Int -> Parser Int
  goItems !acc = do
    skipWsComments
    mw <- peekWord8
    case mw of
      Nothing -> pure acc
      Just 91 -> anyWord8 *> skipSection *> goItems acc
      _ -> skipIdent *> skipWsComments *> word8 61 *> tomlVal *> goItems (acc + 1)

  skipSection :: Parser ()
  skipSection = skipWsComments *> skipIdent *> goDot
   where
    goDot = do
      skipWsComments
      w <- anyWord8
      case w of
        46 -> skipWsComments *> skipIdent *> goDot
        93 -> pure ()
        _ -> fail "expected . or ]"

  tomlVal :: Parser ()
  tomlVal = do
    skipWsComments
    mw <- peekWord8
    case mw of
      Just 34 -> anyWord8 *> skipTomlStr
      Just 91 -> anyWord8 *> skipArr
      Just 116 -> string "true" *> pure ()
      Just 102 -> string "false" *> pure ()
      Just 45 -> anyWord8 *> satisfy isDigit *> skipWhile isDigit
      _ -> satisfy isDigit *> skipWhile isDigit

  skipArr :: Parser ()
  skipArr = do
    skipWsComments
    mw <- peekWord8
    case mw of
      Just 93 -> anyWord8 *> pure ()
      _ -> tomlVal *> goRest
   where
    goRest = do
      skipWsComments
      w <- anyWord8
      case w of
        44 -> tomlVal *> goRest
        93 -> pure ()
        _ -> fail "expected , or ]"

  skipTomlStr :: Parser ()
  skipTomlStr = do
    skipWhile (\w -> w /= 34 && w /= 92 && w /= 13 && w /= 10)
    w <- anyWord8
    case w of
      34 -> pure ()
      92 -> do
        e <- anyWord8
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

promAttoparsec :: ByteString -> Either String Int
promAttoparsec = runAP (goSamples 0)
 where
  isWs w = w == 32 || w == 9 || w == 13 || w == 10
  isDigit w = w >= 48 && w <= 57
  isIdentStart w = (w >= 65 && w <= 90) || (w >= 97 && w <= 122) || w == 95 || w == 58
  isIdentRest w = isIdentStart w || isDigit w

  skipWsComments :: Parser ()
  skipWsComments = do
    skipWhile isWs
    mw <- peekWord8
    case mw of
      Just 35 -> skipWhile (\w -> w /= 13 && w /= 10) *> skipWsComments
      _ -> pure ()

  skipIdent = satisfy isIdentStart *> skipWhile isIdentRest

  skipNum :: Parser ()
  skipNum = do
    _ <- option () (() <$ word8 45)
    _ <- satisfy isDigit
    skipWhile isDigit
    mw1 <- peekWord8
    case mw1 of
      Just 46 -> anyWord8 *> satisfy isDigit *> skipWhile isDigit
      _ -> pure ()
    mw2 <- peekWord8
    case mw2 of
      Just e | e == 101 || e == 69 -> do
        _ <- anyWord8
        _ <- option () (() <$ satisfy (\c -> c == 43 || c == 45))
        _ <- satisfy isDigit
        skipWhile isDigit
      _ -> pure ()

  skipPromStr :: Parser ()
  skipPromStr = do
    skipWhile (\w -> w /= 34 && w /= 92 && w /= 10)
    w <- anyWord8
    case w of
      34 -> pure ()
      92 -> do
        e <- anyWord8
        case e of
          34 -> skipPromStr
          92 -> skipPromStr
          110 -> skipPromStr
          _ -> fail "invalid prom escape"
      _ -> fail "unexpected byte in prom string"

  goSamples :: Int -> Parser Int
  goSamples !acc = do
    skipWsComments
    mw <- peekWord8
    case mw of
      Nothing -> pure acc
      Just _ -> promSample >>= \ !n -> goSamples (acc + n)

  promSample :: Parser Int
  promSample = do
    skipIdent
    skipWsComments
    mw <- peekWord8
    !nLabels <- case mw of
      Just 123 -> anyWord8 *> parseLabels
      _ -> pure 0
    skipWsComments
    skipNum
    skipWsComments
    mw2 <- peekWord8
    case mw2 of
      Just w | w == 45 || isDigit w -> skipNum
      _ -> pure ()
    pure $! nLabels + 1

  parseLabels :: Parser Int
  parseLabels = do
    skipWsComments
    mw <- peekWord8
    case mw of
      Just 125 -> anyWord8 *> pure 0
      _ -> skipLabelPair *> goMore 1
   where
    goMore !n = do
      skipWsComments
      w <- anyWord8
      case w of
        44 -> skipWsComments *> skipLabelPair *> goMore (n + 1)
        125 -> pure n
        _ -> fail "expected , or }"

  skipLabelPair :: Parser ()
  skipLabelPair = skipIdent *> skipWsComments *> word8 61 *> skipWsComments *> word8 34 *> skipPromStr
