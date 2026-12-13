{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

module Baselines.Flatparse (
  dyckFlatparse,
  sexpFlatparse,
  jsonFlatparse,
  ppmFlatparse,
  csvFlatparse,
  arithFlatparse,
  pgnFlatparse,
  httpFlatparse,
  tomlFlatparse,
  promFlatparse,
) where

import Data.ByteString (ByteString)
import FlatParse.Basic (
  Parser,
  Result (..),
  anyAsciiDecimalInt,
  anyWord8,
  byteStringOf,
  empty,
  eof,
  runParser,
  satisfyAscii,
  skipSatisfy,
  skipSatisfyAscii,
  string,
  switch,
  withOption,
  (<|>),
 )
import Grammars (ArithEnv, PgnTally (..), lookupVar)

runFP :: Parser String a -> ByteString -> Either String a
runFP p bs = case runParser (p <* eof) bs of
  OK a _ -> Right a
  Fail -> Left "flatparse: parse failed"
  Err e -> Left e

-- ---------------------------------------------------------------------------
-- 1. Dyck
-- ---------------------------------------------------------------------------

dyckFlatparse :: ByteString -> Either String Int
dyckFlatparse = runFP go
 where
  go :: Parser String Int
  go =
    $( switch
         [|
           case _ of
             "(" -> do
               !inner <- go
               $(string ")")
               !rest <- go
               pure $! inner + rest + 1
             _ -> pure 0
           |]
     )

-- ---------------------------------------------------------------------------
-- 2. S-Expressions
-- ---------------------------------------------------------------------------

sexpFlatparse :: ByteString -> Either String Int
sexpFlatparse = runFP (skipWs *> sexp <* skipWs)
 where
  isWs :: Char -> Bool
  isWs c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

  isAlpha :: Char -> Bool
  isAlpha c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')

  isAlphaNum :: Char -> Bool
  isAlphaNum c = isAlpha c || (c >= '0' && c <= '9')

  skipWs :: Parser String ()
  skipWs = withOption (skipSatisfyAscii isWs) (\_ -> skipWs) (pure ())

  skipAlphaNum :: Parser String ()
  skipAlphaNum = withOption (skipSatisfyAscii isAlphaNum) (\_ -> skipAlphaNum) (pure ())

  sexp :: Parser String Int
  sexp = do
    skipWs
    $( switch
         [|
           case _ of
             "(" -> sexpList 0
             _ -> do
               skipSatisfyAscii isAlpha
               skipAlphaNum
               pure 1
           |]
     )

  sexpList :: Int -> Parser String Int
  sexpList !acc = do
    skipWs
    $( switch
         [|
           case _ of
             ")" -> pure acc
             _ -> do
               !n <- sexp
               sexpList (acc + n)
           |]
     )

-- ---------------------------------------------------------------------------
-- 3. JSON
-- ---------------------------------------------------------------------------

jsonFlatparse :: ByteString -> Either String Int
jsonFlatparse = runFP (go 0)
 where
  isWs :: Char -> Bool
  isWs c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

  isDigit :: Char -> Bool
  isDigit c = c >= '0' && c <= '9'

  isHex :: Char -> Bool
  isHex c = isDigit c || (c >= 'A' && c <= 'F') || (c >= 'a' && c <= 'f')

  skipWs :: Parser String ()
  skipWs = withOption (skipSatisfyAscii isWs) (\_ -> skipWs) (pure ())

  skipDigits :: Parser String ()
  skipDigits = withOption (skipSatisfyAscii isDigit) (\_ -> skipDigits) (pure ())

  go :: Int -> Parser String Int
  go !acc = do
    skipWs
    withOption jsonVal (\ !n -> go (acc + n)) (pure acc)

  jsonVal :: Parser String Int
  jsonVal = do
    skipWs
    $( switch
         [|
           case _ of
             "{" -> jsonObj
             "[" -> jsonArr
             "\"" -> skipJsonStr *> pure 0
             "true" -> pure 0
             "false" -> pure 0
             "null" -> pure 0
             _ -> skipJsonNum *> pure 0
           |]
     )

  jsonObj :: Parser String Int
  jsonObj = do
    skipWs
    $( switch
         [|
           case _ of
             "}" -> pure 1
             _ -> do
               !n <- jsonKV
               jsonObjRest (n + 1)
           |]
     )

  jsonObjRest :: Int -> Parser String Int
  jsonObjRest !acc = do
    skipWs
    $( switch
         [|
           case _ of
             "," -> do
               skipWs
               !n <- jsonKV
               jsonObjRest (acc + n)
             "}" -> pure acc
           |]
     )

  jsonKV :: Parser String Int
  jsonKV = do
    $(string "\"")
    skipJsonStr
    skipWs
    $(string ":")
    jsonVal

  jsonArr :: Parser String Int
  jsonArr = do
    skipWs
    $( switch
         [|
           case _ of
             "]" -> pure 0
             _ -> do
               !n <- jsonVal
               jsonArrRest n
           |]
     )

  jsonArrRest :: Int -> Parser String Int
  jsonArrRest !acc = do
    skipWs
    $( switch
         [|
           case _ of
             "," -> do
               !n <- jsonVal
               jsonArrRest (acc + n)
             "]" -> pure acc
           |]
     )

  skipJsonStr :: Parser String ()
  skipJsonStr =
    $( switch
         [|
           case _ of
             "\"" -> pure ()
             "\\" -> do
               $( switch
                    [|
                      case _ of
                        "\"" -> skipJsonStr
                        "\\" -> skipJsonStr
                        "/" -> skipJsonStr
                        "b" -> skipJsonStr
                        "f" -> skipJsonStr
                        "n" -> skipJsonStr
                        "r" -> skipJsonStr
                        "t" -> skipJsonStr
                        "u" -> do
                          skipSatisfyAscii isHex
                          skipSatisfyAscii isHex
                          skipSatisfyAscii isHex
                          skipSatisfyAscii isHex
                          skipJsonStr
                      |]
                )
             _ -> anyWord8 *> skipJsonStr
           |]
     )

  skipJsonNum :: Parser String ()
  skipJsonNum = do
    _ <- withOption $(string "-") (\_ -> pure ()) (pure ())
    $( switch
         [|
           case _ of
             "0" -> pure ()
             _ -> do
               skipSatisfyAscii (\c -> c >= '1' && c <= '9')
               skipDigits
           |]
     )
    withOption
      $(string ".")
      (\_ -> skipSatisfyAscii isDigit *> skipDigits)
      (pure ())
    withOption
      (skipSatisfyAscii (\c -> c == 'e' || c == 'E'))
      ( \_ -> do
          withOption (skipSatisfyAscii (\c -> c == '+' || c == '-')) (\_ -> pure ()) (pure ())
          skipSatisfyAscii isDigit
          skipDigits
      )
      (pure ())

-- ---------------------------------------------------------------------------
-- 4. PPM
-- ---------------------------------------------------------------------------

ppmFlatparse :: ByteString -> Either String Bool
ppmFlatparse = runFP ppm
 where
  isWs :: Char -> Bool
  isWs c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

  skipWsComments :: Parser String ()
  skipWsComments =
    withOption
      (skipSatisfyAscii isWs)
      (\_ -> skipWsComments)
      ( withOption
          $(string "#")
          (\_ -> skipLine *> skipWsComments)
          (pure ())
      )

  skipLine :: Parser String ()
  skipLine = withOption (skipSatisfy (\c -> c /= '\n' && c /= '\r')) (\_ -> skipLine) (pure ())

  ppm :: Parser String Bool
  ppm = do
    skipWsComments
    $(string "P3")
    skipWsComments
    !w <- anyAsciiDecimalInt
    skipWsComments
    !h <- anyAsciiDecimalInt
    skipWsComments
    !maxv <- anyAsciiDecimalInt
    loopPixels w h maxv 0 0

  loopPixels :: Int -> Int -> Int -> Int -> Int -> Parser String Bool
  loopPixels !w !h !maxv !cnt !maxSeen = do
    skipWsComments
    withOption
      anyAsciiDecimalInt
      (\ !v -> loopPixels w h maxv (cnt + 1) (max maxSeen v))
      (pure $! cnt == w * h * 3 && maxSeen <= maxv)

-- ---------------------------------------------------------------------------
-- 5. CSV
-- ---------------------------------------------------------------------------

csvFlatparse :: ByteString -> Either String Int
csvFlatparse = runFP (goRows 0 0 True)
 where
  goRows :: Int -> Int -> Bool -> Parser String Int
  goRows !rows !cols !ok =
    withOption
      csvRow
      ( \ !rowCols ->
          if rows == 0
            then goRows 1 rowCols True
            else goRows (rows + 1) cols (ok && rowCols == cols)
      )
      (pure $! if ok then rows else -1)

  csvRow :: Parser String Int
  csvRow = do
    csvField
    goCols 1

  goCols :: Int -> Parser String Int
  goCols !n =
    $( switch
         [|
           case _ of
             "," -> csvField *> goCols (n + 1)
             "\r\n" -> pure n
           |]
     )

  csvField :: Parser String ()
  csvField =
    $( switch
         [|
           case _ of
             "\"" -> skipQuoted
             _ -> skipSatisfy isPlain *> skipPlain
           |]
     )

  isPlain :: Char -> Bool
  isPlain c = c /= ',' && c /= '"' && c /= '\r' && c /= '\n'

  skipPlain :: Parser String ()
  skipPlain = withOption (skipSatisfy isPlain) (\_ -> skipPlain) (pure ())

  skipQuoted :: Parser String ()
  skipQuoted =
    $( switch
         [|
           case _ of
             "\"\"" -> skipQuoted
             "\"" -> pure ()
             _ -> anyWord8 *> skipQuoted
           |]
     )

-- ---------------------------------------------------------------------------
-- 6. Arith / IntExp
-- ---------------------------------------------------------------------------

arithFlatparse :: ByteString -> Either String Int
arithFlatparse = runFP ((\f -> f []) <$> (skipWs *> expr <* skipWs))
 where
  isWs :: Char -> Bool
  isWs c = c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\v' || c == '\f'

  isLower :: Char -> Bool
  isLower c = c >= 'a' && c <= 'z'

  isAlphaNum :: Char -> Bool
  isAlphaNum c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')

  skipWs :: Parser String ()
  skipWs = withOption (skipSatisfyAscii isWs) (\_ -> skipWs) (pure ())

  skipAlphaNum :: Parser String ()
  skipAlphaNum = withOption (skipSatisfyAscii isAlphaNum) (\_ -> skipAlphaNum) (pure ())

  identOrKw :: Parser String ByteString
  identOrKw = do
    skipWs
    byteStringOf (skipSatisfyAscii isLower *> skipAlphaNum)

  expectKw :: ByteString -> Parser String ()
  expectKw kw = do
    w <- identOrKw
    if w == kw then pure () else empty

  isKw :: ByteString -> Bool
  isKw w = w == "let" || w == "in" || w == "if" || w == "then" || w == "else"

  varName :: Parser String ByteString
  varName = do
    w <- identOrKw
    if isKw w then empty else pure w

  expr :: Parser String (ArithEnv -> Int)
  expr = do
    skipWs
    ifExpr <|> letExpr <|> cmpExpr

  ifExpr :: Parser String (ArithEnv -> Int)
  ifExpr = do
    expectKw "if"
    c <- expr
    expectKw "then"
    t <- expr
    expectKw "else"
    e <- expr
    pure (\env -> if c env /= 0 then t env else e env)

  letExpr :: Parser String (ArithEnv -> Int)
  letExpr = do
    expectKw "let"
    v <- varName
    skipWs
    $(string "=")
    rhs <- expr
    expectKw "in"
    body <- expr
    pure (\env -> let !val = rhs env in body ((v, val) : env))

  cmpExpr :: Parser String (ArithEnv -> Int)
  cmpExpr = addExpr >>= go
   where
    go lhs = do
      skipWs
      withOption
        $(string "=")
        (\_ -> addExpr >>= \rhs -> go (\env -> if lhs env == rhs env then 1 else 0))
        (pure lhs)

  addExpr :: Parser String (ArithEnv -> Int)
  addExpr = mulExpr >>= go
   where
    go lhs = do
      skipWs
      $( switch
           [|
             case _ of
               "+" -> mulExpr >>= \rhs -> go (\env -> lhs env + rhs env)
               "-" -> mulExpr >>= \rhs -> go (\env -> lhs env - rhs env)
               _ -> pure lhs
             |]
       )

  mulExpr :: Parser String (ArithEnv -> Int)
  mulExpr = atomExpr >>= go
   where
    go lhs = do
      skipWs
      withOption
        $(string "*")
        (\_ -> atomExpr >>= \rhs -> go (\env -> lhs env * rhs env))
        (pure lhs)

  atomExpr :: Parser String (ArithEnv -> Int)
  atomExpr = do
    skipWs
    $( switch
         [|
           case _ of
             "(" -> do
               e <- expr
               skipWs
               $(string ")")
               pure e
             _ ->
               ((\ !n _ -> n) <$> anyAsciiDecimalInt)
                 <|> ((\v env -> lookupVar v env) <$> varName)
           |]
     )

-- ---------------------------------------------------------------------------
-- 7. PGN
-- ---------------------------------------------------------------------------

pgnFlatparse :: ByteString -> Either String PgnTally
pgnFlatparse = runFP (goGames 0 0 0 0)
 where
  isWs :: Char -> Bool
  isWs c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

  isAlpha :: Char -> Bool
  isAlpha c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')

  isDigit :: Char -> Bool
  isDigit c = c >= '0' && c <= '9'

  isSymRest :: Char -> Bool
  isSymRest c =
    isAlpha c
      || isDigit c
      || c == '-'
      || c == '+'
      || c == '#'
      || c == '='
      || c == '!'
      || c == '?'

  skipWs :: Parser String ()
  skipWs = withOption (skipSatisfyAscii isWs) (\_ -> skipWs) (pure ())

  skipDigits :: Parser String ()
  skipDigits = withOption (skipSatisfyAscii isDigit) (\_ -> skipDigits) (pure ())

  skipSym :: Parser String ()
  skipSym = skipSatisfyAscii isAlpha *> go
   where
    go = withOption (skipSatisfyAscii isSymRest) (\_ -> go) (pure ())

  skipStr :: Parser String ()
  skipStr =
    $( switch
         [|
           case _ of
             "\"" -> pure ()
             "\\" -> anyWord8 *> skipStr
             _ -> anyWord8 *> skipStr
           |]
     )

  goGames :: Int -> Int -> Int -> Int -> Parser String PgnTally
  goGames !w !b !d !u = do
    skipWs
    $( switch
         [|
           case _ of
             "[" -> do
               skipTagRest
               skipMoreTags
               goMoves w b d u
             _ -> pure (PgnTally w b d u)
           |]
     )

  skipTagRest :: Parser String ()
  skipTagRest = do
    skipWs
    skipSym
    skipWs
    $(string "\"")
    skipStr
    skipWs
    $(string "]")

  skipMoreTags :: Parser String ()
  skipMoreTags = do
    skipWs
    $( switch
         [|
           case _ of
             "[" -> skipTagRest *> skipMoreTags
             _ -> pure ()
           |]
     )

  goMoves :: Int -> Int -> Int -> Int -> Parser String PgnTally
  goMoves !w !b !d !u = do
    skipWs
    $( switch
         [|
           case _ of
             "1-0" -> goGames (w + 1) b d u
             "0-1" -> goGames w (b + 1) d u
             "1/2-1/2" -> goGames w b (d + 1) u
             "*" -> goGames w b d (u + 1)
             _ -> do
               _ <- satisfyAscii isDigit
               skipDigits
               $(string ".")
               skipWs
               skipSym
               skipWs
               withOption skipSym (\_ -> pure ()) (pure ())
               goMoves w b d u
           |]
     )

-- ---------------------------------------------------------------------------
-- 8. HTTP/1.1
-- ---------------------------------------------------------------------------

httpFlatparse :: ByteString -> Either String Int
httpFlatparse = runFP (goReqs 0)
 where
  isAlpha c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
  isHdrChar c = isAlpha c || (c >= '0' && c <= '9') || c == '-'

  skipTarget = withOption (skipSatisfy (\c -> c /= ' ' && c /= '\r' && c /= '\n')) (\_ -> skipTarget) (pure ())
  skipHdrRest = withOption (skipSatisfyAscii isHdrChar) (\_ -> skipHdrRest) (pure ())
  skipOws = withOption (skipSatisfyAscii (\c -> c == ' ' || c == '\t')) (\_ -> skipOws) (pure ())
  skipVal = withOption (skipSatisfy (\c -> c /= '\r' && c /= '\n')) (\_ -> skipVal) (pure ())

  goReqs :: Int -> Parser String Int
  goReqs !acc =
    withOption
      httpReq
      (\ !n -> goReqs (acc + n))
      (pure acc)

  httpReq :: Parser String Int
  httpReq = do
    $( switch
         [|
           case _ of
             "GET " -> pure ()
             "POST " -> pure ()
             "PUT " -> pure ()
             "DELETE " -> pure ()
             "PATCH " -> pure ()
             "HEAD " -> pure ()
             "OPTIONS " -> pure ()
           |]
     )
    $(string "/")
    skipTarget
    $(string " ")
    $( switch
         [|
           case _ of
             "HTTP/1.1\r\n" -> pure ()
             "HTTP/1.0\r\n" -> pure ()
           |]
     )
    goHeaders 0

  goHeaders :: Int -> Parser String Int
  goHeaders !n =
    $( switch
         [|
           case _ of
             "\r\n" -> pure n
             _ -> do
               skipSatisfyAscii isAlpha
               skipHdrRest
               $(string ":")
               skipSatisfyAscii (\c -> c == ' ' || c == '\t')
               skipOws
               skipVal
               $(string "\r\n")
               goHeaders (n + 1)
           |]
     )

-- ---------------------------------------------------------------------------
-- 9. TOML-subset
-- ---------------------------------------------------------------------------

tomlFlatparse :: ByteString -> Either String Int
tomlFlatparse = runFP (goItems 0)
 where
  isWs c = c == ' ' || c == '\t' || c == '\r' || c == '\n'
  isDigit c = c >= '0' && c <= '9'
  isIdentStart c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || c == '_'
  isIdentRest c = isIdentStart c || isDigit c || c == '-'

  skipWsComments :: Parser String ()
  skipWsComments =
    withOption
      (skipSatisfyAscii isWs)
      (\_ -> skipWsComments)
      ( withOption
          $(string "#")
          (\_ -> skipLine *> skipWsComments)
          (pure ())
      )

  skipLine = withOption (skipSatisfy (\c -> c /= '\r' && c /= '\n')) (\_ -> skipLine) (pure ())
  skipDigits = withOption (skipSatisfyAscii isDigit) (\_ -> skipDigits) (pure ())
  skipIdentRest = withOption (skipSatisfyAscii isIdentRest) (\_ -> skipIdentRest) (pure ())
  skipIdent = skipSatisfyAscii isIdentStart *> skipIdentRest

  goItems :: Int -> Parser String Int
  goItems !acc = do
    skipWsComments
    $( switch
         [|
           case _ of
             "[" -> skipSection *> goItems acc
             _ ->
               withOption
                 (skipIdent *> skipWsComments *> $(string "=") *> tomlVal)
                 (\_ -> goItems (acc + 1))
                 (pure acc)
           |]
     )

  skipSection :: Parser String ()
  skipSection = do
    skipWsComments
    skipIdent
    goDot
   where
    goDot = do
      skipWsComments
      $( switch
           [|
             case _ of
               "." -> skipWsComments *> skipIdent *> goDot
               "]" -> pure ()
             |]
       )

  tomlVal :: Parser String ()
  tomlVal = do
    skipWsComments
    $( switch
         [|
           case _ of
             "\"" -> skipTomlStr
             "[" -> skipArr
             "true" -> pure ()
             "false" -> pure ()
             "-" -> skipSatisfyAscii isDigit *> skipDigits
             _ -> skipSatisfyAscii isDigit *> skipDigits
           |]
     )

  skipArr :: Parser String ()
  skipArr = do
    skipWsComments
    $( switch
         [|
           case _ of
             "]" -> pure ()
             _ -> tomlVal *> goRest
           |]
     )
   where
    goRest = do
      skipWsComments
      $( switch
           [|
             case _ of
               "," -> tomlVal *> goRest
               "]" -> pure ()
             |]
       )

  skipTomlStr :: Parser String ()
  skipTomlStr =
    $( switch
         [|
           case _ of
             "\"" -> pure ()
             "\\" ->
               $( switch
                    [|
                      case _ of
                        "\"" -> skipTomlStr
                        "\\" -> skipTomlStr
                        "b" -> skipTomlStr
                        "f" -> skipTomlStr
                        "n" -> skipTomlStr
                        "r" -> skipTomlStr
                        "t" -> skipTomlStr
                      |]
                )
             _ -> skipSatisfy (\c -> c /= '\r' && c /= '\n') *> skipTomlStr
           |]
     )

-- ---------------------------------------------------------------------------
-- 10. Prometheus Exposition Format
-- ---------------------------------------------------------------------------

promFlatparse :: ByteString -> Either String Int
promFlatparse = runFP (goSamples 0)
 where
  isWs c = c == ' ' || c == '\t' || c == '\r' || c == '\n'
  isDigit c = c >= '0' && c <= '9'
  isIdentStart c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || c == '_' || c == ':'
  isIdentRest c = isIdentStart c || isDigit c

  skipWsComments :: Parser String ()
  skipWsComments =
    withOption
      (skipSatisfyAscii isWs)
      (\_ -> skipWsComments)
      ( withOption
          $(string "#")
          (\_ -> skipLine *> skipWsComments)
          (pure ())
      )

  skipLine = withOption (skipSatisfy (\c -> c /= '\r' && c /= '\n')) (\_ -> skipLine) (pure ())
  skipDigits = withOption (skipSatisfyAscii isDigit) (\_ -> skipDigits) (pure ())
  skipIdentRest = withOption (skipSatisfyAscii isIdentRest) (\_ -> skipIdentRest) (pure ())
  skipIdent = skipSatisfyAscii isIdentStart *> skipIdentRest

  skipNum :: Parser String ()
  skipNum = do
    withOption $(string "-") (\_ -> pure ()) (pure ())
    skipSatisfyAscii isDigit
    skipDigits
    withOption $(string ".") (\_ -> skipSatisfyAscii isDigit *> skipDigits) (pure ())
    withOption
      (skipSatisfyAscii (\c -> c == 'e' || c == 'E'))
      ( \_ -> do
          withOption (skipSatisfyAscii (\c -> c == '+' || c == '-')) (\_ -> pure ()) (pure ())
          skipSatisfyAscii isDigit
          skipDigits
      )
      (pure ())

  skipPromStr :: Parser String ()
  skipPromStr =
    $( switch
         [|
           case _ of
             "\"" -> pure ()
             "\\" ->
               $( switch
                    [|
                      case _ of
                        "\"" -> skipPromStr
                        "\\" -> skipPromStr
                        "n" -> skipPromStr
                      |]
                )
             _ -> skipSatisfy (/= '\n') *> skipPromStr
           |]
     )

  goSamples :: Int -> Parser String Int
  goSamples !acc = do
    skipWsComments
    withOption
      promSample
      (\ !n -> goSamples (acc + n))
      (pure acc)

  promSample :: Parser String Int
  promSample = do
    skipIdent
    skipWsComments
    !nLabels <-
      $( switch
           [|
             case _ of
               "{" -> parseLabels
               _ -> pure 0
             |]
       )
    skipWsComments
    skipNum
    skipWsComments
    withOption skipNum (\_ -> pure ()) (pure ())
    pure $! nLabels + 1

  parseLabels :: Parser String Int
  parseLabels = do
    skipWsComments
    $( switch
         [|
           case _ of
             "}" -> pure 0
             _ -> skipLabelPair *> goMore 1
           |]
     )
   where
    goMore !n = do
      skipWsComments
      $( switch
           [|
             case _ of
               "," -> skipWsComments *> skipLabelPair *> goMore (n + 1)
               "}" -> pure n
             |]
       )

  skipLabelPair :: Parser String ()
  skipLabelPair = do
    skipIdent
    skipWsComments
    $(string "=")
    skipWsComments
    $(string "\"")
    skipPromStr
