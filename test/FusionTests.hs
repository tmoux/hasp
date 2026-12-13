{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module FusionTests where

import Control.Monad.Except (runExcept)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Set as S
import Hasp.DGNF (DGNF, interpDGNF, normalize, validateDGNF)
import Hasp.Error (ErrorItem (..), ParseError (..), SourcePos (..))
import Hasp.Fusion
import Hasp.Hoas (toTerm)
import Hasp.Lexer
import Hasp.Regex hiding ((<|>))
import qualified Hasp.Regex as R
import Hasp.Stream (SomeToks (..))
import Hasp.Token (GCompare, GShow, Some (..), deriveToken, mkSome)
import Hasp.Typecheck (prettyTypeError, typecheck)
import Hasp.Unstaged hiding (star)
import Test.QuickCheck hiding (Some, (.&.), (==>))
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)

-- ---------------------------------------------------------------------------
-- 1. flap running example: S-Expressions
-- ---------------------------------------------------------------------------

data SexpTok a where
  SLPar :: SexpTok ()
  SRPar :: SexpTok ()
  SAtom :: SexpTok BS.ByteString

$(deriveToken ''SexpTok)

sexpLexer :: UnstagedLexer BS.ByteString SexpTok
sexpLexer =
  lexer
    [ plus space ==> skip
    , char '(' ==> emit SLPar
    , char ')' ==> emit SRPar
    , alpha <> star alphaNum ==> emitSlice SAtom
    ]

sexpGrammar :: UnstagedGrammar SexpTok Int
sexpGrammar = fix $ \p ->
  (between (tok SLPar) (tok SRPar) (manyFoldLU (+) 0 p) <|> (1 <$ tok SAtom))
    <?> "s-expression"

-- ---------------------------------------------------------------------------
-- 2. JSON object counter (matching flap §6)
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
  JNum :: JsonTok BS.ByteString
  JStr :: JsonTok BS.ByteString

$(deriveToken ''JsonTok)

jsonLexer :: UnstagedLexer BS.ByteString JsonTok
jsonLexer =
  lexer
    [ plus (oneOf " \t\n\r") ==> skip
    , char '{' ==> emit JLBrace
    , char '}' ==> emit JRBrace
    , char '[' ==> emit JLBracket
    , char ']' ==> emit JRBracket
    , char ':' ==> emit JColon
    , char ',' ==> emit JComma
    , string "true" ==> emitConstU JBool True
    , string "false" ==> emitConstU JBool False
    , string "null" ==> emit JNull
    , jsonNum ==> emitSlice JNum
    , jsonStr ==> emitSlice JStr
    ]
 where
  jsonNum =
    opt (char '-')
      <> (char '0' R.<|> (charRange '1' '9' <> star digit))
      <> opt (char '.' <> plus digit)
      <> opt (oneOf "eE" <> opt (oneOf "+-") <> plus digit)
  jsonStr =
    char '"'
      <> star
        ( noneOf "\"\\"
            R.<|> (char '\\' <> (oneOf "\"\\/bfnrt" R.<|> (char 'u' <> rep 4 hexDigit)))
        )
      <> char '"'

jsonObjCount :: UnstagedGrammar JsonTok Int
jsonObjCount = fix $ \val ->
  let kv = tok JStr *> tok JColon *> val
      obj = (+ 1) <$> between (tok JLBrace) (tok JRBrace) (sepByFoldLU (+) 0 kv (tok JComma))
      arr = between (tok JLBracket) (tok JRBracket) (sepByFoldLU (+) 0 val (tok JComma))
   in choice
        [ obj
        , arr
        , 0 <$ tok JStr
        , 0 <$ tok JNum
        , 0 <$ tok JBool
        , 0 <$ tok JNull
        ]
        <?> "JSON value"

-- ---------------------------------------------------------------------------
-- 3. Non-prefix-free lexer test ("if" vs "iffy", "=" vs "==")
-- ---------------------------------------------------------------------------

data KwTok a where
  KwIf :: KwTok ()
  KwEq :: KwTok ()
  KwEqEq :: KwTok ()
  KwIdent :: KwTok BS.ByteString

$(deriveToken ''KwTok)

kwLexer :: UnstagedLexer BS.ByteString KwTok
kwLexer =
  lexer
    [ plus space ==> skip
    , string "if" ==> emit KwIf
    , string "==" ==> emit KwEqEq
    , char '=' ==> emit KwEq
    , alpha <> star alphaNum ==> emitSlice KwIdent
    ]

kwGrammar :: UnstagedGrammar KwTok (Maybe (), BS.ByteString, Maybe ())
kwGrammar =
  let headPart =
        (tok KwIf *> ((,) (Just ()) <$> tok KwIdent))
          <|> ((,) Nothing <$> tok KwIdent)
   in (\(mIf, ident) mEq -> (mIf, ident, mEq))
        <$> headPart
        <*> option (tok KwEqEq <|> tok KwEq)

-- ---------------------------------------------------------------------------
-- Reference separate lex + DGNF full-input runner
-- ---------------------------------------------------------------------------

runSeparateFull ::
  (GCompare t) =>
  UnstagedLexer BS.ByteString t ->
  DGNF (->) t a ->
  BS.ByteString ->
  Maybe a
runSeparateFull rawLex dgnf bs =
  case lexUnstaged rawLex bs of
    Left _ -> Nothing
    Right toks -> case interpDGNF dgnf (SomeToks toks) of
      Just (val, SomeToks []) -> Just val
      _ -> Nothing

compileFused ::
  (GShow t, GCompare t) =>
  UnstagedLexer BS.ByteString t ->
  UnstagedGrammar t a ->
  (DGNF (->) t a, FusedGrammar (->) BS.ByteString a)
compileFused rawLex g =
  let canon = either (error . prettyLexerError) id (canonicalizeLexer rawLex)
      typed = either (error . prettyTypeError) id (runExcept (typecheck (toTerm g)))
      dgnf = normalize typed
   in (dgnf, fuse canon dgnf)

-- ---------------------------------------------------------------------------
-- QuickCheck properties
-- ---------------------------------------------------------------------------

propSexpFusionEquiv :: Property
propSexpFusionEquiv =
  let (dgnf, fused) = compileFused sexpLexer sexpGrammar
   in forAll (BS8.pack <$> listOf (elements "()ab1 \n\t!")) $ \bs ->
        let fusedRes = either (const Nothing) Just (interpFusedFull fused bs)
            sepRes = runSeparateFull sexpLexer dgnf bs
         in fusedRes === sepRes

propKwNonPrefixFreeEquiv :: Property
propKwNonPrefixFreeEquiv =
  let (dgnf, fused) = compileFused kwLexer kwGrammar
      pieces = ["if", "iffy", "if1", "x", "=", "==", " ", "\n", "!"]
   in forAll (BS8.concat <$> listOf (elements pieces)) $ \bs ->
        let fusedRes = either (const Nothing) Just (interpFusedFull fused bs)
            sepRes = runSeparateFull kwLexer dgnf bs
         in fusedRes === sepRes

-- | Random lexer + random well-typed CFE differential test.
data FTok a where
  FA :: FTok ()
  FB :: FTok ()
  FC :: FTok ()

$(deriveToken ''FTok)

data GenF
  = FEps
  | FTokE (Some FTok)
  | FAlt GenF GenF
  | FSeq GenF GenF
  | FStar GenF
  deriving (Show)

instance Arbitrary GenF where
  arbitrary = sized $ \s -> go (min 3 (s `div` 4 + 1))
   where
    toks = [mkSome FA, mkSome FB, mkSome FC]
    go n
      | n <= 0 = frequency [(2, pure FEps), (6, FTokE <$> elements toks)]
      | otherwise =
          frequency
            [ (1, pure FEps)
            , (3, FTokE <$> elements toks)
            , (3, FAlt <$> go (n - 1) <*> go (n - 1))
            , (3, FSeq <$> go (n - 1) <*> go (n - 1))
            , (2, FStar <$> go (n - 1))
            ]

compileGenF :: GenF -> UnstagedGrammar FTok Int
compileGenF = \case
  FEps -> eps 0
  FTokE (Some t) -> 1 <$ tok t
  FAlt a b -> compileGenF a <|> compileGenF b
  FSeq a b -> (+) <$> compileGenF a <*> compileGenF b
  FStar a -> manyFoldLU (+) 0 (compileGenF a)

propRandomFusionEquiv :: GenF -> Property
propRandomFusionEquiv gf =
  let g = compileGenF gf
      -- Deliberately includes prefix-overlapping tokens ("a" vs "ab" vs "b" + skip " ")
      rawLex :: UnstagedLexer BS.ByteString FTok
      rawLex =
        lexer
          [ plus (char ' ') ==> skip
          , string "ab" ==> emit FA
          , char 'a' ==> emit FB
          , char 'b' ==> emit FC
          ]
   in case runExcept (typecheck (toTerm g)) of
        Left _ -> discard
        Right typed ->
          let canon = either (error . prettyLexerError) id (canonicalizeLexer rawLex)
              dgnf = normalize typed
              fused = fuse canon dgnf
           in forAll (vectorOf 12 (BS8.pack <$> listOf (elements "ab !"))) $ \inputs ->
                conjoin
                  [ either (const Nothing) Just (interpFusedFull fused bs)
                      === runSeparateFull rawLex dgnf bs
                  | bs <- inputs
                  ]

-- ---------------------------------------------------------------------------
-- Unit tests
-- ---------------------------------------------------------------------------

unitTests :: TestTree
unitTests =
  testGroup
    "Fusion unit tests"
    [ testCase "flap sexp grammar is prefix-free (0 conflict NTs) and parses accurately" $ do
        let (dgnf, fused) = compileFused sexpLexer sexpGrammar
        validateDGNF dgnf @?= []
        fstatPrefixConflictNTs (fusedStats fused) @?= 0
        interpFusedFull fused "(a b c)" @?= Right 3
        interpFusedFull fused "  ( a b (c1 d2) () e )  \n" @?= Right 5
        interpFusedFull fused "atom123" @?= Right 1
        case interpFusedFull fused "(a b" of
          Left err -> do
            errPos err @?= SourcePos "<input>" 1 5
            errUnexpected err @?= Just EndOfInput
          Right v -> assertFailure ("expected error, got: " <> show v)
        case interpFusedFull fused "(a) trailing" of
          Left err -> do
            errPos err @?= SourcePos "<input>" 1 5
            errExpected err @?= S.singleton EndOfInput
          Right v -> assertFailure ("expected trailing-input error, got: " <> show v)
    , testCase "JSON object counter is prefix-free and parses real corpus sample" $ do
        let (dgnf, fused) = compileFused jsonLexer (manyFoldLU (+) 0 jsonObjCount)
        validateDGNF dgnf @?= []
        fstatPrefixConflictNTs (fusedStats fused) @?= 0
        interpFusedFull fused "{\"a\": [1, true, null, {\"b\": \"hi\\n\"}], \"c\": {}}" @?= Right 3
        jsonSample <- BS.readFile "bench/data/json/collect_80.json"
        -- Verify fused agrees identically with separate lex + DGNF on real 80-message JSON corpus!
        let sepRes = runSeparateFull jsonLexer dgnf jsonSample
        case (interpFusedFull fused jsonSample, sepRes) of
          (Right n1, Just n2) -> do
            n1 @?= n2
            assertBool ("expected >= 80 objects in collect_80.json, got " <> show n1) (n1 >= 80)
          (r1, r2) -> assertFailure ("mismatch: fused=" <> show r1 <> " sep=" <> show r2)
    , testCase "JSON parse error reports accurate line, column, and label" $ do
        let (_, fused) = compileFused jsonLexer jsonObjCount
            badJson = "{\n  \"count\": }\n}"
        case interpFusedFull fused badJson of
          Left err -> do
            errPos err @?= SourcePos "<input>" 2 12
            errUnexpected err @?= Just (UnexpectedByte (fromIntegral (fromEnum '}')))
            assertBool
              ("expected JSON value label, got: " <> show (errExpected err))
              (S.member (LabelItem "JSON value") (errExpected err))
          Right v -> assertFailure ("expected error, got: " <> show v)
    , testCase "non-prefix-free lexer ('if' vs 'iffy', '=' vs '==') fuses soundly" $ do
        let (dgnf, fused) = compileFused kwLexer kwGrammar
        validateDGNF dgnf @?= []
        assertBool "should detect prefix conflict" (fstatPrefixConflictNTs (fusedStats fused) > 0)
        interpFusedFull fused "if x" @?= Right (Just (), "x", Nothing)
        interpFusedFull fused "iffy" @?= Right (Nothing, "iffy", Nothing)
        interpFusedFull fused "if iffy ==" @?= Right (Just (), "iffy", Just ())
        interpFusedFull fused "iffy =" @?= Right (Nothing, "iffy", Just ())
        interpFusedFull fused "if x ==" @?= Right (Just (), "x", Just ())
    , testCase "hasPrefixConflict distinguishes prefix-free vs conflicting regexes" $ do
        hasPrefixConflict (string "if") (alpha <> star alphaNum) @?= True
        hasPrefixConflict (char '(') (alpha <> star alphaNum) @?= False
        hasPrefixConflict (char '=') (string "==") @?= True
        hasPrefixConflict (string "==") (char '=') @?= False
    ]

test_fusion :: TestTree
test_fusion =
  testGroup
    "Lexer-Parser Fusion tests"
    [ unitTests
    , testProperty "fused sexp matches separate lex + DGNF on arbitrary strings" propSexpFusionEquiv
    , testProperty "fused non-prefix-free grammar matches separate lex + DGNF" propKwNonPrefixFreeEquiv
    , testProperty "random CFEs fused with overlapping lexer match separate lex + DGNF" propRandomFusionEquiv
    ]
