{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Grammars where

import Control.DeepSeq (NFData (..))
import Data.ByteString (ByteString)
import Hasp
import Hasp.Lexer (StagedLexer, emit, emitEnum, emitInt, emitSlice, lexer, skip)
import qualified Hasp.Lexer as L
import qualified Hasp.Regex as R
import Prelude hiding (seq)

-- ---------------------------------------------------------------------------
-- 1. Dyck (balanced parentheses pair counter)
-- ---------------------------------------------------------------------------

data DyckTok = DLP | DRP
  deriving (Eq, Ord, Enum, Bounded, Show)

dyckLexer :: EnumLexer ByteString DyckTok
dyckLexer =
  lexer
    [ R.char '(' L.==> emitEnum DLP
    , R.char ')' L.==> emitEnum DRP
    ]

dyckGrammar :: EnumGrammar DyckTok Int
dyckGrammar = fix $ \p ->
  epsL 0
    <|> ([||\x y -> x + y + 1||] <$$> between (enumTok DLP) (enumTok DRP) p <@@> p)

-- ---------------------------------------------------------------------------
-- 2. S-Expressions (atom counter, matching flap §6)
-- ---------------------------------------------------------------------------

data SexpTok = SexpLP | SexpRP | SexpAtom
  deriving (Eq, Ord, Enum, Bounded, Show)

sexpLexer :: EnumLexer ByteString SexpTok
sexpLexer =
  lexer
    [ R.plus R.space L.==> skip
    , R.char '(' L.==> emitEnum SexpLP
    , R.char ')' L.==> emitEnum SexpRP
    , R.alpha <> R.star R.alphaNum L.==> emitEnum SexpAtom
    ]

sexpGrammar :: EnumGrammar SexpTok Int
sexpGrammar = fix $ \p ->
  between (enumTok SexpLP) (enumTok SexpRP) (manyFoldL [||(+)||] [||0||] p)
    <|> (enumTok SexpAtom $>> [||1||])

-- ---------------------------------------------------------------------------
-- 3. JSON (object counter on stream of JSON messages, matching flap §6)
-- ---------------------------------------------------------------------------

data JsonTok
  = JLBrace
  | JRBrace
  | JLBracket
  | JRBracket
  | JColon
  | JComma
  | JBool
  | JNull
  | JNum
  | JStr
  deriving (Eq, Ord, Enum, Bounded, Show)

jsonLexer :: EnumLexer ByteString JsonTok
jsonLexer =
  lexer
    [ R.plus (R.oneOf " \t\n\r") L.==> skip
    , R.char '{' L.==> emitEnum JLBrace
    , R.char '}' L.==> emitEnum JRBrace
    , R.char '[' L.==> emitEnum JLBracket
    , R.char ']' L.==> emitEnum JRBracket
    , R.char ':' L.==> emitEnum JColon
    , R.char ',' L.==> emitEnum JComma
    , R.string "true" L.==> emitEnum JBool
    , R.string "false" L.==> emitEnum JBool
    , R.string "null" L.==> emitEnum JNull
    , jsonNum L.==> emitEnum JNum
    , jsonStr L.==> emitEnum JStr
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

jsonGrammar :: EnumGrammar JsonTok Int
jsonGrammar = manyFoldL [||(+)||] [||0||] jsonVal
 where
  jsonVal = fix $ \val ->
    let kv = enumTok JStr *>> enumTok JColon *>> val
        obj = [||(+ 1)||] <$$> between (enumTok JLBrace) (enumTok JRBrace) (sepByFoldL [||(+)||] [||0||] kv (enumTok JComma))
        arr = between (enumTok JLBracket) (enumTok JRBracket) (sepByFoldL [||(+)||] [||0||] val (enumTok JComma))
     in choice
          [ obj
          , arr
          , enumTok JStr $>> [||0||]
          , enumTok JNum $>> [||0||]
          , enumTok JBool $>> [||0||]
          , enumTok JNull $>> [||0||]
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

data CsvTok = CsvComma | CsvCRLF | CsvField
  deriving (Eq, Ord, Enum, Bounded, Show)

data CsvAcc = CsvAcc !Int !Int !Bool
  deriving (Show, Eq)

csvLexer :: EnumLexer ByteString CsvTok
csvLexer =
  lexer
    [ R.string "\r\n" L.==> emitEnum CsvCRLF
    , R.char ',' L.==> emitEnum CsvComma
    , quotedField L.==> emitEnum CsvField
    , plainField L.==> emitEnum CsvField
    ]
 where
  quotedField = R.char '"' <> R.star (R.noneOf "\"" R.<|> R.string "\"\"") <> R.char '"'
  plainField = R.plus (R.noneOf ",\"\r\n")

csvGrammar :: EnumGrammar CsvTok Int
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
    ([||(+ 1)||] <$$> (enumTok CsvField *>> countMany (enumTok CsvComma *>> enumTok CsvField)))
      <<* enumTok CsvCRLF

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

data PgnTok
  = PgnLBrack
  | PgnRBrack
  | PgnStr
  | PgnMoveNum
  | PgnSym
  | PgnWhite
  | PgnBlack
  | PgnDraw
  | PgnStar
  deriving (Eq, Ord, Enum, Bounded, Show)

data PgnTally = PgnTally !Int !Int !Int !Int
  deriving (Show, Eq)

instance NFData PgnTally where
  rnf (PgnTally _ _ _ _) = ()

addPgn :: PgnTally -> PgnTally -> PgnTally
addPgn (PgnTally w1 b1 d1 u1) (PgnTally w2 b2 d2 u2) =
  PgnTally (w1 + w2) (b1 + b2) (d1 + d2) (u1 + u2)

pgnLexer :: EnumLexer ByteString PgnTok
pgnLexer =
  lexer
    [ R.plus (R.oneOf " \t\r\n") L.==> skip
    , R.char '[' L.==> emitEnum PgnLBrack
    , R.char ']' L.==> emitEnum PgnRBrack
    , pgnStr L.==> emitEnum PgnStr
    , R.string "1-0" L.==> emitEnum PgnWhite
    , R.string "0-1" L.==> emitEnum PgnBlack
    , R.string "1/2-1/2" L.==> emitEnum PgnDraw
    , R.char '*' L.==> emitEnum PgnStar
    , R.plus R.digit <> R.char '.' L.==> emitEnum PgnMoveNum
    , R.alpha <> R.star (R.alphaNum R.<|> R.oneOf "-+#=!?") L.==> emitEnum PgnSym
    ]
 where
  pgnStr = R.char '"' <> R.star (R.noneOf "\"\\" R.<|> (R.char '\\' <> R.anyByte)) <> R.char '"'

pgnGrammar :: EnumGrammar PgnTok PgnTally
pgnGrammar = manyFoldL [||addPgn||] [||PgnTally 0 0 0 0||] pgnGame
 where
  pgnTag = enumTok PgnLBrack *>> enumTok PgnSym *>> enumTok PgnStr *>> enumTok PgnRBrack
  pgnMove = enumTok PgnMoveNum *>> enumTok PgnSym *>> option (enumTok PgnSym)
  pgnResult =
    choice
      [ enumTok PgnWhite $>> [||PgnTally 1 0 0 0||]
      , enumTok PgnBlack $>> [||PgnTally 0 1 0 0||]
      , enumTok PgnDraw $>> [||PgnTally 0 0 1 0||]
      , enumTok PgnStar $>> [||PgnTally 0 0 0 1||]
      ]
  movesThenResult = fix $ \m -> (pgnMove *>> m) <|> pgnResult
  pgnGame = skipSome pgnTag *>> movesThenResult

-- ---------------------------------------------------------------------------
-- 8. HTTP/1.1 (pipelined requests & headers, RFC 9112)
-- ---------------------------------------------------------------------------

data HttpTok
  = HttpCRLF
  | HttpVersion
  | HttpMethod
  | HttpTarget
  | HttpHeaderName
  | HttpHeaderVal
  deriving (Eq, Ord, Enum, Bounded, Show)

httpLexer :: EnumLexer ByteString HttpTok
httpLexer =
  lexer
    [ R.string "\r\n" L.==> emitEnum HttpCRLF
    , R.string "HTTP/1." <> R.oneOf "01" <> R.string "\r\n" L.==> emitEnum HttpVersion
    , ( R.string "GET"
          R.<|> R.string "POST"
          R.<|> R.string "PUT"
          R.<|> R.string "DELETE"
          R.<|> R.string "HEAD"
          R.<|> R.string "PATCH"
          R.<|> R.string "OPTIONS"
      )
        <> R.char ' '
        L.==> emitEnum HttpMethod
    , R.char '/' <> R.star (R.noneOf " \r\n") <> R.char ' ' L.==> emitEnum HttpTarget
    , R.alpha <> R.star (R.alphaNum R.<|> R.char '-') <> R.char ':' L.==> emitEnum HttpHeaderName
    , R.plus (R.oneOf " \t") <> R.star (R.noneOf "\r\n") <> R.string "\r\n" L.==> emitEnum HttpHeaderVal
    ]

-- | Counts total headers across a stream of pipelined HTTP/1.1 requests.
httpGrammar :: EnumGrammar HttpTok Int
httpGrammar = manyFoldL [||(+)||] [||0||] httpReq
 where
  httpHeader = enumTok HttpHeaderName *>> enumTok HttpHeaderVal
  httpReq =
    (enumTok HttpMethod *>> enumTok HttpTarget *>> enumTok HttpVersion *>> countMany httpHeader)
      <<* enumTok HttpCRLF

-- ---------------------------------------------------------------------------
-- 9. TOML-subset configuration (sections, comments, typed values, nested arrays)
-- ---------------------------------------------------------------------------

data TomlTok
  = TomlLBrack
  | TomlRBrack
  | TomlEq
  | TomlComma
  | TomlDot
  | TomlBool
  | TomlInt
  | TomlStr
  | TomlIdent
  deriving (Eq, Ord, Enum, Bounded, Show)

tomlLexer :: EnumLexer ByteString TomlTok
tomlLexer =
  lexer
    [ (R.plus (R.oneOf " \t\r\n") R.<|> (R.char '#' <> R.star (R.noneOf "\r\n"))) L.==> skip
    , R.char '[' L.==> emitEnum TomlLBrack
    , R.char ']' L.==> emitEnum TomlRBrack
    , R.char '=' L.==> emitEnum TomlEq
    , R.char ',' L.==> emitEnum TomlComma
    , R.char '.' L.==> emitEnum TomlDot
    , (R.string "true" R.<|> R.string "false") L.==> emitEnum TomlBool
    , R.opt (R.char '-') <> R.plus R.digit L.==> emitEnum TomlInt
    , tomlStr L.==> emitEnum TomlStr
    , (R.alpha R.<|> R.char '_') <> R.star (R.alphaNum R.<|> R.oneOf "_-") L.==> emitEnum TomlIdent
    ]
 where
  tomlStr =
    R.char '"'
      <> R.star (R.noneOf "\"\\\r\n" R.<|> (R.char '\\' <> R.oneOf "\"\\bfnrt"))
      <> R.char '"'

-- | Counts total key-value entries across all sections.
tomlGrammar :: EnumGrammar TomlTok Int
tomlGrammar = manyFoldL [||(+)||] [||0||] (tomlSection <|> tomlKV)
 where
  tomlSection =
    between (enumTok TomlLBrack) (enumTok TomlRBrack) (enumTok TomlIdent *>> skipMany (enumTok TomlDot *>> enumTok TomlIdent))
      $>> [||0||]
  tomlVal = fix $ \v ->
    choice
      [ enumTok TomlStr
      , enumTok TomlInt
      , enumTok TomlBool
      , between (enumTok TomlLBrack) (enumTok TomlRBrack) (sepByFoldL [||\() () -> ()||] [||()||] v (enumTok TomlComma))
      ]
  tomlKV = (enumTok TomlIdent *>> enumTok TomlEq *>> tomlVal) $>> [||1||]

-- ---------------------------------------------------------------------------
-- 10. Prometheus text exposition format (observability metrics & labels)
-- ---------------------------------------------------------------------------

data PromTok
  = PromLBrace
  | PromRBrace
  | PromEq
  | PromComma
  | PromNum
  | PromStr
  | PromIdent
  deriving (Eq, Ord, Enum, Bounded, Show)

promLexer :: EnumLexer ByteString PromTok
promLexer =
  lexer
    [ (R.plus (R.oneOf " \t\r\n") R.<|> (R.char '#' <> R.star (R.noneOf "\r\n"))) L.==> skip
    , R.char '{' L.==> emitEnum PromLBrace
    , R.char '}' L.==> emitEnum PromRBrace
    , R.char '=' L.==> emitEnum PromEq
    , R.char ',' L.==> emitEnum PromComma
    , promNum L.==> emitEnum PromNum
    , promStr L.==> emitEnum PromStr
    , (R.alpha R.<|> R.oneOf "_:") <> R.star (R.alphaNum R.<|> R.oneOf "_:") L.==> emitEnum PromIdent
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
promGrammar :: EnumGrammar PromTok Int
promGrammar = manyFoldL [||(+)||] [||0||] promSample
 where
  labelPair = (enumTok PromIdent *>> enumTok PromEq *>> enumTok PromStr) $>> [||1||]
  labelSet =
    between (enumTok PromLBrace) (enumTok PromRBrace) (sepByFoldL [||(+)||] [||0||] labelPair (enumTok PromComma))
  optLabels = labelSet <|> epsL 0
  promSample =
    ([||(+ 1)||] <$$> (enumTok PromIdent *>> optLabels))
      <<* (enumTok PromNum *>> option (enumTok PromNum))
