{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

{- | Example Stage-1 token types, lexers, and grammars for the @hasp@ playground.

Because Template Haskell splices run in a separate module from the definitions
they compile, these grammars live here and are spliced into compiled parsers
in "Main".
-}
module ExampleGrammars (
  -- * 1. Balanced parentheses (Dyck)
  DyckTok (..),
  dyckLexer,
  dyckGrammar,

  -- * 2. S-expressions (full AST)
  Sexp (..),
  SexpTok (..),
  sexpLexer,
  sexpGrammar,

  -- * 3. Arithmetic evaluator (precedence, left-assoc, labels)
  ArithTok (..),
  arithLexer,
  arithTextLexer,
  arithGrammar,

  -- * 4. JSON (full AST)
  JsonVal (..),
  JsonTok (..),
  jsonLexer,
  jsonGrammar,

  -- * 5. CSV (RFC 4180 rows of fields)
  CsvTok (..),
  csvLexer,
  csvGrammar,
) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Hasp
import Hasp.Lexer (StagedLexer, emit, emitConst, emitInt, emitSlice, lexer, skip)
import qualified Hasp.Lexer as L
import qualified Hasp.Regex as R
import Prelude hiding (seq)

-- ---------------------------------------------------------------------------
-- 1. Dyck: balanced parentheses pair counter
-- ---------------------------------------------------------------------------

data DyckTok a where
  DLP :: DyckTok ()
  DRP :: DyckTok ()

$(deriveToken ''DyckTok)

dyckLexer :: StagedLexer ByteString DyckTok
dyckLexer =
  lexer
    [ R.plus R.space L.==> skip
    , R.char '(' L.==> emit DLP
    , R.char ')' L.==> emit DRP
    ]

dyckGrammar :: StagedGrammar DyckTok Int
dyckGrammar = fix $ \p ->
  epsL 0
    <|> ([||\x y -> x + y + 1||] <$$> between (tok DLP) (tok DRP) p <@@> p)

-- ---------------------------------------------------------------------------
-- 2. S-expressions: full AST
-- ---------------------------------------------------------------------------

data Sexp
  = Atom !ByteString
  | List ![Sexp]
  deriving (Eq, Show)

data SexpTok a where
  SexpLP :: SexpTok ()
  SexpRP :: SexpTok ()
  SexpAtom :: SexpTok ByteString

$(deriveToken ''SexpTok)

sexpLexer :: StagedLexer ByteString SexpTok
sexpLexer =
  lexer
    [ R.plus R.space L.==> skip
    , R.char '(' L.==> emit SexpLP
    , R.char ')' L.==> emit SexpRP
    , R.plus (R.alphaNum R.<|> R.oneOf "_-+*/=<>!?") L.==> emitSlice SexpAtom
    ]

sexpGrammar :: StagedGrammar SexpTok Sexp
sexpGrammar = fix $ \p ->
  let listElems =
        [||\xs -> List (reverse xs)||]
          <$$> manyFoldL [||\acc x -> x : acc||] [||[]||] p
   in (between (tok SexpLP) (tok SexpRP) listElems <|> ([||Atom||] <$$> tok SexpAtom))
        <?> "s-expression"

-- ---------------------------------------------------------------------------
-- 3. Arithmetic evaluator (+, -, *, parentheses)
-- ---------------------------------------------------------------------------

data ArithTok a where
  TInt :: ArithTok Int
  TPlus :: ArithTok ()
  TMinus :: ArithTok ()
  TMul :: ArithTok ()
  TLP :: ArithTok ()
  TRP :: ArithTok ()

$(deriveToken ''ArithTok)

arithLexer :: StagedLexer ByteString ArithTok
arithLexer =
  lexer
    [ R.plus R.space L.==> skip
    , R.plus R.digit L.==> emitInt TInt
    , R.char '+' L.==> emit TPlus
    , R.char '-' L.==> emit TMinus
    , R.char '*' L.==> emit TMul
    , R.char '(' L.==> emit TLP
    , R.char ')' L.==> emit TRP
    ]

arithTextLexer :: StagedLexer Text ArithTok
arithTextLexer =
  lexer
    [ R.plus R.space L.==> skip
    , R.plus R.digit L.==> emitInt TInt
    , R.char '+' L.==> emit TPlus
    , R.char '-' L.==> emit TMinus
    , R.char '*' L.==> emit TMul
    , R.char '(' L.==> emit TLP
    , R.char ')' L.==> emit TRP
    ]

arithGrammar :: StagedGrammar ArithTok Int
arithGrammar = fix $ \expr ->
  let atom =
        (tok TInt <|> between (tok TLP) (tok TRP) expr)
          <?> "integer or '('"
      term = chainl1 atom (tok TMul $>> [||(*)||])
      addOp = (tok TPlus $>> [||(+)||]) <|> (tok TMinus $>> [||(-)||])
   in chainl1 term addOp

-- ---------------------------------------------------------------------------
-- 4. JSON: full AST
-- ---------------------------------------------------------------------------

data JsonVal
  = JNullVal
  | JBoolVal !Bool
  | JNumVal !ByteString
  | JStrVal !ByteString
  | JArrVal ![JsonVal]
  | JObjVal ![(ByteString, JsonVal)]
  deriving (Eq, Show)

data JsonTok a where
  JLBrace :: JsonTok ()
  JRBrace :: JsonTok ()
  JLBracket :: JsonTok ()
  JRBracket :: JsonTok ()
  JColon :: JsonTok ()
  JComma :: JsonTok ()
  JBool :: JsonTok Bool
  JNull :: JsonTok ()
  JNum :: JsonTok ByteString
  JStr :: JsonTok ByteString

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
    , R.string "true" L.==> emitConst JBool [||True||]
    , R.string "false" L.==> emitConst JBool [||False||]
    , R.string "null" L.==> emit JNull
    , jsonNum L.==> emitSlice JNum
    , jsonStr L.==> emitSlice JStr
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

jsonGrammar :: StagedGrammar JsonTok JsonVal
jsonGrammar = fix $ \val ->
  let kv =
        [||\k v -> (k, v)||]
          <$$> tok JStr
          <@@> (tok JColon *>> val)
      obj =
        [||\xs -> JObjVal (reverse xs)||]
          <$$> between
            (tok JLBrace)
            (tok JRBrace)
            (sepByFoldL [||\acc x -> x : acc||] [||[]||] kv (tok JComma))
      arr =
        [||\xs -> JArrVal (reverse xs)||]
          <$$> between
            (tok JLBracket)
            (tok JRBracket)
            (sepByFoldL [||\acc x -> x : acc||] [||[]||] val (tok JComma))
   in choice
        [ obj
        , arr
        , [||JStrVal||] <$$> tok JStr
        , [||JNumVal||] <$$> tok JNum
        , [||JBoolVal||] <$$> tok JBool
        , tok JNull $>> [||JNullVal||]
        ]
        <?> "JSON value"

-- ---------------------------------------------------------------------------
-- 5. CSV: rows of fields (accepts LF or CRLF line endings)
-- ---------------------------------------------------------------------------

data CsvTok a where
  CsvComma :: CsvTok ()
  CsvEOL :: CsvTok ()
  CsvField :: CsvTok ByteString

$(deriveToken ''CsvTok)

csvLexer :: StagedLexer ByteString CsvTok
csvLexer =
  lexer
    [ (R.string "\r\n" R.<|> R.char '\n') L.==> emit CsvEOL
    , R.char ',' L.==> emit CsvComma
    , quotedField L.==> emitSlice CsvField
    , plainField L.==> emitSlice CsvField
    ]
 where
  quotedField = R.char '"' <> R.star (R.noneOf "\"" R.<|> R.string "\"\"") <> R.char '"'
  plainField = R.plus (R.noneOf ",\"\r\n")

csvGrammar :: StagedGrammar CsvTok [[ByteString]]
csvGrammar =
  [||reverse||]
    <$$> manyFoldL [||\rows r -> r : rows||] [||[]||] csvRow
 where
  csvRow =
    ([||\f rest -> f : reverse rest||] <$$> tok CsvField <@@> manyFoldL [||\xs x -> x : xs||] [||[]||] (tok CsvComma *>> tok CsvField))
      <<* tok CsvEOL
