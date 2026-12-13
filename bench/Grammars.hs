{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Grammars where

import Control.DeepSeq (NFData (..))
import Data.ByteString (ByteString)
import Hasp
import Hasp.Lexer (StagedLexer, emit, emitInt, emitSlice, lexer, skip)
import qualified Hasp.Lexer as L
import qualified Hasp.Regex as R
import Prelude hiding (seq)

-- ---------------------------------------------------------------------------
-- 1. Dyck (balanced parentheses pair counter)
-- ---------------------------------------------------------------------------

data DyckTok a where
  DLP :: DyckTok ()
  DRP :: DyckTok ()

$(deriveToken ''DyckTok)

dyckLexer :: StagedLexer ByteString DyckTok
dyckLexer =
  lexer
    [ R.char '(' L.==> emit DLP
    , R.char ')' L.==> emit DRP
    ]

dyckGrammar :: StagedGrammar DyckTok Int
dyckGrammar = fix $ \p ->
  epsL 0
    <|> ([||\x y -> x + y + 1||] <$$> between (tok DLP) (tok DRP) p <@@> p)

-- ---------------------------------------------------------------------------
-- 2. S-Expressions (atom counter, matching flap §6)
-- ---------------------------------------------------------------------------

data SexpTok a where
  SexpLP :: SexpTok ()
  SexpRP :: SexpTok ()
  SexpAtom :: SexpTok ()

$(deriveToken ''SexpTok)

sexpLexer :: StagedLexer ByteString SexpTok
sexpLexer =
  lexer
    [ R.plus R.space L.==> skip
    , R.char '(' L.==> emit SexpLP
    , R.char ')' L.==> emit SexpRP
    , R.alpha <> R.star R.alphaNum L.==> emit SexpAtom
    ]

sexpGrammar :: StagedGrammar SexpTok Int
sexpGrammar = fix $ \p ->
  between (tok SexpLP) (tok SexpRP) (manyFoldL [||(+)||] [||0||] p)
    <|> (tok SexpAtom $>> [||1||])

-- ---------------------------------------------------------------------------
-- 3. JSON (object counter on stream of JSON messages, matching flap §6)
-- ---------------------------------------------------------------------------

data JsonTok a where
  JLBrace :: JsonTok ()
  JRBrace :: JsonTok ()
  JLBracket :: JsonTok ()
  JRBracket :: JsonTok ()
  JColon :: JsonTok ()
  JComma :: JsonTok ()
  JBool :: JsonTok ()
  JNull :: JsonTok ()
  JNum :: JsonTok ()
  JStr :: JsonTok ()

$(deriveToken ''JsonTok)

jsonLexer :: StagedLexer ByteString JsonTok
jsonLexer =
  lexer
    [ R.plus (R.oneOf " \t\n\r") L.==> skip
    , R.char '{' L.==> emit JLBrace
    , R.char '}' L.==> emit JRBrace
    , R.char '[' L.==> emit JLBracket
    , R.char ']' L.==> emit JRBracket
    , R.char ':' L.==> emit JColon
    , R.char ',' L.==> emit JComma
    , R.string "true" L.==> emit JBool
    , R.string "false" L.==> emit JBool
    , R.string "null" L.==> emit JNull
    , jsonNum L.==> emit JNum
    , jsonStr L.==> emit JStr
    ]
 where
  jsonNum =
    R.opt (R.char '-')
      <> (R.char '0' R.<|> (R.charRange '1' '9' <> R.star R.digit))
      <> R.opt (R.char '.' <> R.plus R.digit)
      <> R.opt (R.oneOf "eE" <> R.opt (R.oneOf "+-") <> R.plus R.digit)
  jsonStr =
    R.char '"'
      <> R.star
        ( R.noneOf "\"\\"
            R.<|> (R.char '\\' <> (R.oneOf "\"\\/bfnrt" R.<|> (R.char 'u' <> R.rep 4 R.hexDigit)))
        )
      <> R.char '"'

jsonGrammar :: StagedGrammar JsonTok Int
jsonGrammar = manyFoldL [||(+)||] [||0||] jsonVal
 where
  jsonVal = fix $ \val ->
    let kv = tok JStr *>> tok JColon *>> val
        obj = [||(+ 1)||] <$$> between (tok JLBrace) (tok JRBrace) (sepByFoldL [||(+)||] [||0||] kv (tok JComma))
        arr = between (tok JLBracket) (tok JRBracket) (sepByFoldL [||(+)||] [||0||] val (tok JComma))
     in choice
          [ obj
          , arr
          , tok JStr $>> [||0||]
          , tok JNum $>> [||0||]
          , tok JBool $>> [||0||]
          , tok JNull $>> [||0||]
          ]

-- ---------------------------------------------------------------------------
-- 4. PPM (Netpbm P3 semantic validator: pixel count & color range, flap §6)
-- ---------------------------------------------------------------------------

data PpmTok a where
  PpmMagic :: PpmTok ()
  PpmInt :: PpmTok Int

$(deriveToken ''PpmTok)

data PpmAcc = PpmAcc !Int !Int
  deriving (Show, Eq)

ppmLexer :: StagedLexer ByteString PpmTok
ppmLexer =
  lexer
    [ (R.plus (R.oneOf " \t\n\r") R.<|> (R.char '#' <> R.star (R.noneOf "\n\r"))) L.==> skip
    , R.string "P3" L.==> emit PpmMagic
    , R.plus R.digit L.==> emitInt PpmInt
    ]

ppmGrammar :: StagedGrammar PpmTok Bool
ppmGrammar =
  [||\w h maxv (PpmAcc cnt maxSeen) -> cnt == w * h * 3 && maxSeen <= maxv||]
    <$$> (tok PpmMagic *>> tok PpmInt)
    <@@> tok PpmInt
    <@@> tok PpmInt
    <@@> manyFoldL [||\(PpmAcc c m) v -> PpmAcc (c + 1) (max m v)||] [||PpmAcc 0 0||] (tok PpmInt)

-- ---------------------------------------------------------------------------
-- 5. CSV (RFC 4180 with escaped "" quotes and mandatory CRLF, flap §6)
-- ---------------------------------------------------------------------------

data CsvTok a where
  CsvComma :: CsvTok ()
  CsvCRLF :: CsvTok ()
  CsvField :: CsvTok ()

$(deriveToken ''CsvTok)

data CsvAcc = CsvAcc !Int !Int !Bool
  deriving (Show, Eq)

csvLexer :: StagedLexer ByteString CsvTok
csvLexer =
  lexer
    [ R.string "\r\n" L.==> emit CsvCRLF
    , R.char ',' L.==> emit CsvComma
    , quotedField L.==> emit CsvField
    , plainField L.==> emit CsvField
    ]
 where
  quotedField = R.char '"' <> R.star (R.noneOf "\"" R.<|> R.string "\"\"") <> R.char '"'
  plainField = R.plus (R.noneOf ",\"\r\n")

csvGrammar :: StagedGrammar CsvTok Int
csvGrammar =
  [||\(CsvAcc rows _ ok) -> if ok then rows else -1||]
    <$$> manyFoldL
      [||
      \(CsvAcc rows cols ok) rowCols ->
        if rows == 0
          then CsvAcc 1 rowCols True
          else CsvAcc (rows + 1) cols (ok && rowCols == cols)
      ||]
      [||CsvAcc 0 0 True||]
      csvRow
 where
  csvRow =
    ([||(+ 1)||] <$$> (tok CsvField *>> countMany (tok CsvComma *>> tok CsvField)))
      <<* tok CsvCRLF

-- ---------------------------------------------------------------------------
-- 6. Arith / IntExp (arithmetic, comparison, let-binding, if-branching, flap §6)
-- ---------------------------------------------------------------------------

data ArithTok a where
  AKwLet :: ArithTok ()
  AKwIn :: ArithTok ()
  AKwIf :: ArithTok ()
  AKwThen :: ArithTok ()
  AKwElse :: ArithTok ()
  AInt :: ArithTok Int
  AVar :: ArithTok ByteString
  APlus :: ArithTok ()
  AMinus :: ArithTok ()
  AMul :: ArithTok ()
  AEq :: ArithTok ()
  ALP :: ArithTok ()
  ARP :: ArithTok ()

$(deriveToken ''ArithTok)

type ArithEnv = [(ByteString, Int)]

lookupVar :: ByteString -> ArithEnv -> Int
lookupVar k = go
 where
  go [] = 0
  go ((v, n) : rest)
    | v == k = n
    | otherwise = go rest

arithLexer :: StagedLexer ByteString ArithTok
arithLexer =
  lexer
    [ R.plus R.space L.==> skip
    , R.string "let" L.==> emit AKwLet
    , R.string "in" L.==> emit AKwIn
    , R.string "if" L.==> emit AKwIf
    , R.string "then" L.==> emit AKwThen
    , R.string "else" L.==> emit AKwElse
    , R.plus R.digit L.==> emitInt AInt
    , R.lower <> R.star R.alphaNum L.==> emitSlice AVar
    , R.char '+' L.==> emit APlus
    , R.char '-' L.==> emit AMinus
    , R.char '*' L.==> emit AMul
    , R.char '=' L.==> emit AEq
    , R.char '(' L.==> emit ALP
    , R.char ')' L.==> emit ARP
    ]

arithGrammar :: StagedGrammar ArithTok Int
arithGrammar =
  [||\f -> f []||] <$$> arithExpr
 where
  arithExpr :: StagedGrammar ArithTok (ArithEnv -> Int)
  arithExpr = fix $ \expr ->
    let ifExpr =
          [||\c t e env -> if c env /= 0 then t env else e env||]
            <$$> (tok AKwIf *>> expr)
            <@@> (tok AKwThen *>> expr)
            <@@> (tok AKwElse *>> expr)
        letExpr =
          [||\v rhs body env -> let !val = rhs env in body ((v, val) : env)||]
            <$$> (tok AKwLet *>> tok AVar)
            <@@> (tok AEq *>> expr)
            <@@> (tok AKwIn *>> expr)
        atom =
          choice
            [ [||\n _ -> n||] <$$> tok AInt
            , [||\v env -> lookupVar v env||] <$$> tok AVar
            , between (tok ALP) (tok ARP) expr
            ]
        mul = chainl1 atom (tok AMul $>> [||\f g env -> f env * g env||])
        addOp =
          (tok APlus $>> [||\f g env -> f env + g env||])
            <|> (tok AMinus $>> [||\f g env -> f env - g env||])
        add = chainl1 mul addOp
        cmp = chainl1 add (tok AEq $>> [||\f g env -> if f env == g env then 1 else 0||])
     in choice [ifExpr, letExpr, cmp]

-- ---------------------------------------------------------------------------
-- 7. PGN (Portable Game Notation chess corpus: result tally, flap §6)
-- ---------------------------------------------------------------------------

data PgnTok a where
  PgnLBrack :: PgnTok ()
  PgnRBrack :: PgnTok ()
  PgnStr :: PgnTok ()
  PgnMoveNum :: PgnTok ()
  PgnSym :: PgnTok ()
  PgnWhite :: PgnTok ()
  PgnBlack :: PgnTok ()
  PgnDraw :: PgnTok ()
  PgnStar :: PgnTok ()

$(deriveToken ''PgnTok)

data PgnTally = PgnTally !Int !Int !Int !Int
  deriving (Show, Eq)

instance NFData PgnTally where
  rnf (PgnTally _ _ _ _) = ()

addPgn :: PgnTally -> PgnTally -> PgnTally
addPgn (PgnTally w1 b1 d1 u1) (PgnTally w2 b2 d2 u2) =
  PgnTally (w1 + w2) (b1 + b2) (d1 + d2) (u1 + u2)

pgnLexer :: StagedLexer ByteString PgnTok
pgnLexer =
  lexer
    [ R.plus (R.oneOf " \t\r\n") L.==> skip
    , R.char '[' L.==> emit PgnLBrack
    , R.char ']' L.==> emit PgnRBrack
    , pgnStr L.==> emit PgnStr
    , R.string "1-0" L.==> emit PgnWhite
    , R.string "0-1" L.==> emit PgnBlack
    , R.string "1/2-1/2" L.==> emit PgnDraw
    , R.char '*' L.==> emit PgnStar
    , R.plus R.digit <> R.char '.' L.==> emit PgnMoveNum
    , R.alpha <> R.star (R.alphaNum R.<|> R.oneOf "-+#=!?") L.==> emit PgnSym
    ]
 where
  pgnStr = R.char '"' <> R.star (R.noneOf "\"\\" R.<|> (R.char '\\' <> R.anyByte)) <> R.char '"'

pgnGrammar :: StagedGrammar PgnTok PgnTally
pgnGrammar = manyFoldL [||addPgn||] [||PgnTally 0 0 0 0||] pgnGame
 where
  pgnTag = tok PgnLBrack *>> tok PgnSym *>> tok PgnStr *>> tok PgnRBrack
  pgnMove = tok PgnMoveNum *>> tok PgnSym *>> option (tok PgnSym)
  pgnResult =
    choice
      [ tok PgnWhite $>> [||PgnTally 1 0 0 0||]
      , tok PgnBlack $>> [||PgnTally 0 1 0 0||]
      , tok PgnDraw $>> [||PgnTally 0 0 1 0||]
      , tok PgnStar $>> [||PgnTally 0 0 0 1||]
      ]
  movesThenResult = fix $ \m -> (pgnMove *>> m) <|> pgnResult
  pgnGame = skipSome pgnTag *>> movesThenResult

-- ---------------------------------------------------------------------------
-- 8. HTTP/1.1 (pipelined requests & headers, RFC 9112)
-- ---------------------------------------------------------------------------

data HttpTok a where
  HttpCRLF :: HttpTok ()
  HttpVersion :: HttpTok ()
  HttpMethod :: HttpTok ()
  HttpTarget :: HttpTok ()
  HttpHeaderName :: HttpTok ()
  HttpHeaderVal :: HttpTok ()

$(deriveToken ''HttpTok)

httpLexer :: StagedLexer ByteString HttpTok
httpLexer =
  lexer
    [ R.string "\r\n" L.==> emit HttpCRLF
    , R.string "HTTP/1." <> R.oneOf "01" <> R.string "\r\n" L.==> emit HttpVersion
    , ( R.string "GET"
          R.<|> R.string "POST"
          R.<|> R.string "PUT"
          R.<|> R.string "DELETE"
          R.<|> R.string "HEAD"
          R.<|> R.string "PATCH"
          R.<|> R.string "OPTIONS"
      )
        <> R.char ' '
        L.==> emit HttpMethod
    , R.char '/' <> R.star (R.noneOf " \r\n") <> R.char ' ' L.==> emit HttpTarget
    , R.alpha <> R.star (R.alphaNum R.<|> R.char '-') <> R.char ':' L.==> emit HttpHeaderName
    , R.plus (R.oneOf " \t") <> R.star (R.noneOf "\r\n") <> R.string "\r\n" L.==> emit HttpHeaderVal
    ]

-- | Counts total headers across a stream of pipelined HTTP/1.1 requests.
httpGrammar :: StagedGrammar HttpTok Int
httpGrammar = manyFoldL [||(+)||] [||0||] httpReq
 where
  httpHeader = tok HttpHeaderName *>> tok HttpHeaderVal
  httpReq =
    (tok HttpMethod *>> tok HttpTarget *>> tok HttpVersion *>> countMany httpHeader)
      <<* tok HttpCRLF

-- ---------------------------------------------------------------------------
-- 9. TOML-subset configuration (sections, comments, typed values, nested arrays)
-- ---------------------------------------------------------------------------

data TomlTok a where
  TomlLBrack :: TomlTok ()
  TomlRBrack :: TomlTok ()
  TomlEq :: TomlTok ()
  TomlComma :: TomlTok ()
  TomlDot :: TomlTok ()
  TomlBool :: TomlTok ()
  TomlInt :: TomlTok ()
  TomlStr :: TomlTok ()
  TomlIdent :: TomlTok ()

$(deriveToken ''TomlTok)

tomlLexer :: StagedLexer ByteString TomlTok
tomlLexer =
  lexer
    [ (R.plus (R.oneOf " \t\r\n") R.<|> (R.char '#' <> R.star (R.noneOf "\r\n"))) L.==> skip
    , R.char '[' L.==> emit TomlLBrack
    , R.char ']' L.==> emit TomlRBrack
    , R.char '=' L.==> emit TomlEq
    , R.char ',' L.==> emit TomlComma
    , R.char '.' L.==> emit TomlDot
    , (R.string "true" R.<|> R.string "false") L.==> emit TomlBool
    , R.opt (R.char '-') <> R.plus R.digit L.==> emit TomlInt
    , tomlStr L.==> emit TomlStr
    , (R.alpha R.<|> R.char '_') <> R.star (R.alphaNum R.<|> R.oneOf "_-") L.==> emit TomlIdent
    ]
 where
  tomlStr =
    R.char '"'
      <> R.star (R.noneOf "\"\\\r\n" R.<|> (R.char '\\' <> R.oneOf "\"\\bfnrt"))
      <> R.char '"'

-- | Counts total key-value entries across all sections.
tomlGrammar :: StagedGrammar TomlTok Int
tomlGrammar = manyFoldL [||(+)||] [||0||] (tomlSection <|> tomlKV)
 where
  tomlSection =
    between (tok TomlLBrack) (tok TomlRBrack) (tok TomlIdent *>> skipMany (tok TomlDot *>> tok TomlIdent))
      $>> [||0||]
  tomlVal = fix $ \v ->
    choice
      [ tok TomlStr
      , tok TomlInt
      , tok TomlBool
      , between (tok TomlLBrack) (tok TomlRBrack) (sepByFoldL [||\() () -> ()||] [||()||] v (tok TomlComma))
      ]
  tomlKV = (tok TomlIdent *>> tok TomlEq *>> tomlVal) $>> [||1||]

-- ---------------------------------------------------------------------------
-- 10. Prometheus text exposition format (observability metrics & labels)
-- ---------------------------------------------------------------------------

data PromTok a where
  PromLBrace :: PromTok ()
  PromRBrace :: PromTok ()
  PromEq :: PromTok ()
  PromComma :: PromTok ()
  PromNum :: PromTok ()
  PromStr :: PromTok ()
  PromIdent :: PromTok ()

$(deriveToken ''PromTok)

promLexer :: StagedLexer ByteString PromTok
promLexer =
  lexer
    [ (R.plus (R.oneOf " \t\r\n") R.<|> (R.char '#' <> R.star (R.noneOf "\r\n"))) L.==> skip
    , R.char '{' L.==> emit PromLBrace
    , R.char '}' L.==> emit PromRBrace
    , R.char '=' L.==> emit PromEq
    , R.char ',' L.==> emit PromComma
    , promNum L.==> emit PromNum
    , promStr L.==> emit PromStr
    , (R.alpha R.<|> R.oneOf "_:") <> R.star (R.alphaNum R.<|> R.oneOf "_:") L.==> emit PromIdent
    ]
 where
  promNum =
    R.opt (R.char '-')
      <> R.plus R.digit
      <> R.opt (R.char '.' <> R.plus R.digit)
      <> R.opt (R.oneOf "eE" <> R.opt (R.oneOf "+-") <> R.plus R.digit)
  promStr =
    R.char '"'
      <> R.star (R.noneOf "\"\\\n" R.<|> (R.char '\\' <> R.oneOf "\"\\n"))
      <> R.char '"'

-- | Counts total samples + labels across a Prometheus exposition payload.
promGrammar :: StagedGrammar PromTok Int
promGrammar = manyFoldL [||(+)||] [||0||] promSample
 where
  labelPair = (tok PromIdent *>> tok PromEq *>> tok PromStr) $>> [||1||]
  labelSet =
    between (tok PromLBrace) (tok PromRBrace) (sepByFoldL [||(+)||] [||0||] labelPair (tok PromComma))
  optLabels = labelSet <|> epsL 0
  promSample =
    ([||(+ 1)||] <$$> (tok PromIdent *>> optLabels))
      <<* (tok PromNum *>> option (tok PromNum))
