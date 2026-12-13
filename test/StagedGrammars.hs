{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module StagedGrammars where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Hasp
import Hasp.Lexer (StagedLexer, emit, emitConst, emitEnum, emitInt, emitSlice, lexer, skip)
import qualified Hasp.Lexer as L
import qualified Hasp.Regex as R
import Prelude hiding (seq)

-- ---------------------------------------------------------------------------
-- 1. Dyck (polymorphic over slice type s!)
-- ---------------------------------------------------------------------------

data DyckTok a where
  DLP :: DyckTok ()
  DRP :: DyckTok ()

$(deriveToken ''DyckTok)

dyckLexer :: StagedLexer s DyckTok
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
-- 2. S-Expressions (atom counter + AST builder, polymorphic over slice type s!)
-- ---------------------------------------------------------------------------

data SexpTok s a where
  SexpLP :: SexpTok s ()
  SexpRP :: SexpTok s ()
  SexpAtom :: SexpTok s s

$(deriveToken ''SexpTok)

data SexpAST s
  = SAtomNode !s
  | SListNode ![SexpAST s]
  deriving (Show, Eq)

sexpLexer :: StagedLexer s (SexpTok s)
sexpLexer =
  lexer
    [ R.plus R.space L.==> skip
    , R.char '(' L.==> emit SexpLP
    , R.char ')' L.==> emit SexpRP
    , R.alpha <> R.star R.alphaNum L.==> emitSlice SexpAtom
    ]

sexpCountGrammar :: StagedGrammar (SexpTok s) Int
sexpCountGrammar = fix $ \p ->
  ( between (tok SexpLP) (tok SexpRP) (manyFoldL [||(+)||] [||0||] p)
      <|> (tok SexpAtom $>> [||1||])
  )
    <?> "s-expression"

sexpASTGrammar :: StagedGrammar (SexpTok s) (SexpAST s)
sexpASTGrammar = fix $ \p ->
  ( ([||SListNode||] <$$> between (tok SexpLP) (tok SexpRP) (many p))
      <|> ([||SAtomNode||] <$$> tok SexpAtom)
  )
    <?> "s-expression"

-- ---------------------------------------------------------------------------
-- 3. JSON object counter (matching flap §6)
-- ---------------------------------------------------------------------------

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

jsonObjCountGrammar :: StagedGrammar JsonTok Int
jsonObjCountGrammar =
  manyFoldL [||(+)||] [||0||] jsonVal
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
          <?> "JSON value"

-- ---------------------------------------------------------------------------
-- 4. Arithmetic evaluator using emitInt + FoldL1-backed chainl1
-- ---------------------------------------------------------------------------

data ArithTok a where
  ANum :: ArithTok Int
  APlus :: ArithTok ()
  AMinus :: ArithTok ()
  AMul :: ArithTok ()
  ALP :: ArithTok ()
  ARP :: ArithTok ()

$(deriveToken ''ArithTok)

arithLexer :: StagedLexer s ArithTok
arithLexer =
  lexer
    [ R.plus R.space L.==> skip
    , R.plus R.digit L.==> emitInt ANum
    , R.char '+' L.==> emit APlus
    , R.char '-' L.==> emit AMinus
    , R.char '*' L.==> emit AMul
    , R.char '(' L.==> emit ALP
    , R.char ')' L.==> emit ARP
    ]

arithGrammar :: StagedGrammar ArithTok Int
arithGrammar = fix $ \expr ->
  let factor = tok ANum <|> between (tok ALP) (tok ARP) expr <?> "integer or '('"
      term = chainl1 factor (tok AMul $>> [||(*)||])
      addOp = (tok APlus $>> [||(+)||]) <|> (tok AMinus $>> [||(-)||])
   in chainl1 term addOp

-- ---------------------------------------------------------------------------
-- 5. Non-prefix-free lexer ("if" vs "iffy", "=" vs "==")
-- ---------------------------------------------------------------------------

data KwTok a where
  KwIf :: KwTok ()
  KwEq :: KwTok ()
  KwEqEq :: KwTok ()
  KwIdent :: KwTok ByteString

$(deriveToken ''KwTok)

kwLexer :: StagedLexer ByteString KwTok
kwLexer =
  lexer
    [ R.plus R.space L.==> skip
    , R.string "if" L.==> emit KwIf
    , R.string "==" L.==> emit KwEqEq
    , R.char '=' L.==> emit KwEq
    , R.alpha <> R.star R.alphaNum L.==> emitSlice KwIdent
    ]

kwGrammar :: StagedGrammar KwTok (Bool, ByteString, Int)
kwGrammar =
  let headPart =
        (tok KwIf *>> ([||\i -> (True, i)||] <$$> tok KwIdent))
          <|> ([||\i -> (False, i)||] <$$> tok KwIdent)
      eqPart =
        (tok KwEqEq $>> [||2||])
          <|> (tok KwEq $>> [||1||])
          <|> epsL 0
   in [||\(hasIf, ident) eqKind -> (hasIf, ident, eqKind)||] <$$> headPart <@@> eqPart

-- ---------------------------------------------------------------------------
-- 6. Unicode UTF-8 lambda expression grammar (works on ByteString & Text!)
-- ---------------------------------------------------------------------------

data UTok s a where
  ULam :: UTok s ()
  UArrow :: UTok s ()
  UIdent :: UTok s s

$(deriveToken ''UTok)

unicodeLexer :: StagedLexer s (UTok s)
unicodeLexer =
  lexer
    [ R.plus R.space L.==> skip
    , R.char 'λ' L.==> emit ULam
    , R.string "→" L.==> emit UArrow
    , R.plus (R.charRange 'α' 'ω' R.<|> R.alpha) L.==> emitSlice UIdent
    ]

unicodeGrammar :: StagedGrammar (UTok s) (s, s)
unicodeGrammar =
  (tok ULam *>> tok UIdent <<* tok UArrow) >>> tok UIdent

-- Dummy mention of Text so callers can instantiate s ~ Text easily
type TextSexpAST = SexpAST Text

-- ---------------------------------------------------------------------------
-- 7. Plain Enum token grammar (zero GADT / zero deriveToken boilerplate!)
-- ---------------------------------------------------------------------------

data PlainBracketTok = PBOpen | PBClose | PBComma | PBItem
  deriving (Eq, Ord, Enum, Bounded, Show)

plainBracketLexer :: EnumLexer s PlainBracketTok
plainBracketLexer =
  lexer
    [ R.plus R.space L.==> skip
    , R.char '[' L.==> emitEnum PBOpen
    , R.char ']' L.==> emitEnum PBClose
    , R.char ',' L.==> emitEnum PBComma
    , R.plus R.alphaNum L.==> emitEnum PBItem
    ]

plainBracketGrammar :: EnumGrammar PlainBracketTok Int
plainBracketGrammar =
  between
    (enumTok PBOpen)
    (enumTok PBClose)
    (sepByFoldL [||(+)||] [||0||] (enumTok PBItem $>> [||1||]) (enumTok PBComma))
