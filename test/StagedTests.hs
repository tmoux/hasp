{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}
{-# OPTIONS_GHC -O -fplugin Test.Inspection.Plugin #-}

module StagedTests where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.ByteString.Short (ShortByteString)
import qualified Data.ByteString.Short as SBS
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hasp
import Hasp.DGNF (DGNF)
import Hasp.Regex (Regex)
import Hasp.Stream (Token)
import StagedGrammars
import THHelpers (expectSpliceError)
import Test.Inspection (Result (..), hasNoType, inspectTest)
import Test.QuickCheck hiding (Result (..))
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)

-- ---------------------------------------------------------------------------
-- Spliced compiled parsers across all 4 InputBackends + fused vs unfused
-- ---------------------------------------------------------------------------

parseDyckBS :: ByteString -> Either ParseError Int
parseDyckBS = $$(compileParser dyckLexer dyckGrammar)

parseDyckText :: Text -> Either ParseError Int
parseDyckText = $$(compileParser dyckLexer dyckGrammar)

parseDyckSBS :: ShortByteString -> Either ParseError Int
parseDyckSBS = $$(compileParser dyckLexer dyckGrammar)

parseDyckString :: String -> Either ParseError Int
parseDyckString = $$(compileParser dyckLexer dyckGrammar)

parseSexpCountBS :: ByteString -> Either ParseError Int
parseSexpCountBS = $$(compileParser sexpLexer sexpCountGrammar)

parseSexpCountUnfusedBS :: ByteString -> Either ParseError Int
parseSexpCountUnfusedBS = $$(compileUnfused sexpLexer sexpCountGrammar)

parseSexpCountPrefixBS :: ByteString -> Either ParseError (Int, ByteString)
parseSexpCountPrefixBS = $$(compileParserPrefix sexpLexer sexpCountGrammar)

parseSexpASTBS :: ByteString -> Either ParseError (SexpAST ByteString)
parseSexpASTBS = $$(compileParser sexpLexer sexpASTGrammar)

parseSexpASTText :: Text -> Either ParseError (SexpAST Text)
parseSexpASTText = $$(compileParser sexpLexer sexpASTGrammar)

parseJsonFused :: ByteString -> Either ParseError Int
parseJsonFused = $$(compileParser jsonLexer jsonObjCountGrammar)

parseJsonUnfused :: ByteString -> Either ParseError Int
parseJsonUnfused = $$(compileUnfused jsonLexer jsonObjCountGrammar)

parseArithBS :: ByteString -> Either ParseError Int
parseArithBS = $$(compileParser arithLexer arithGrammar)

parseArithText :: Text -> Either ParseError Int
parseArithText = $$(compileParser arithLexer arithGrammar)

parseKwBS :: ByteString -> Either ParseError (Bool, ByteString, Int)
parseKwBS = $$(compileParser kwLexer kwGrammar)

parseKwUnfusedBS :: ByteString -> Either ParseError (Bool, ByteString, Int)
parseKwUnfusedBS = $$(compileUnfused kwLexer kwGrammar)

parseUnicodeBS :: ByteString -> Either ParseError (ByteString, ByteString)
parseUnicodeBS = $$(compileParser unicodeLexer unicodeGrammar)

parseUnicodeText :: Text -> Either ParseError (Text, Text)
parseUnicodeText = $$(compileParser unicodeLexer unicodeGrammar)

parsePlainBracketBS :: ByteString -> Either ParseError Int
parsePlainBracketBS = $$(compileParser plainBracketLexer plainBracketGrammar)

parsePlainBracketText :: Text -> Either ParseError Int
parsePlainBracketText = $$(compileParser plainBracketLexer plainBracketGrammar)

-- ---------------------------------------------------------------------------
-- GHC Core inspection checks (proving complete token & regex erasure!)
-- ---------------------------------------------------------------------------

inspectDyckNoToken :: Result
inspectDyckNoToken = $(inspectTest ('parseDyckBS `hasNoType` ''Token))

inspectDyckNoRegex :: Result
inspectDyckNoRegex = $(inspectTest ('parseDyckBS `hasNoType` ''Regex))

inspectSexpNoToken :: Result
inspectSexpNoToken = $(inspectTest ('parseSexpCountBS `hasNoType` ''Token))

inspectSexpNoRegex :: Result
inspectSexpNoRegex = $(inspectTest ('parseSexpCountBS `hasNoType` ''Regex))

inspectSexpNoDGNF :: Result
inspectSexpNoDGNF = $(inspectTest ('parseSexpCountBS `hasNoType` ''DGNF))

inspectJsonNoToken :: Result
inspectJsonNoToken = $(inspectTest ('parseJsonFused `hasNoType` ''Token))

inspectPlainEnumNoUnitTok :: Result
inspectPlainEnumNoUnitTok = $(inspectTest ('parsePlainBracketBS `hasNoType` ''UnitTok))

assertInspection :: String -> Result -> Assertion
assertInspection name = \case
  Success _ -> pure ()
  Failure msg -> assertFailure ("GHC Core inspection failed (" <> name <> "): " <> msg)

-- ---------------------------------------------------------------------------
-- QuickCheck differential properties
-- ---------------------------------------------------------------------------

propAllBackendsDyckAgree :: Property
propAllBackendsDyckAgree =
  forAll (listOf (elements "()x")) $ \str ->
    let txt = T.pack str
        bs = TE.encodeUtf8 txt
        sbs = SBS.toShort bs
        rBS = parseDyckBS bs
        rTxt = parseDyckText txt
        rSBS = parseDyckSBS sbs
        rStr = parseDyckString str
     in conjoin
          [ rBS === rTxt
          , rBS === rSBS
          , rBS === rStr
          ]

propFusedMatchesUnfusedSexp :: Property
propFusedMatchesUnfusedSexp =
  forAll (BS8.pack <$> listOf (elements "()ab1 \n\t!")) $ \bs ->
    let rFused = either (const Nothing) Just (parseSexpCountBS bs)
        rUnfused = either (const Nothing) Just (parseSexpCountUnfusedBS bs)
     in rFused === rUnfused

propFusedMatchesUnfusedKw :: Property
propFusedMatchesUnfusedKw =
  let pieces = ["if", "iffy", "if1", "x", "=", "==", " ", "\n", "!"]
   in forAll (BS8.concat <$> listOf (elements pieces)) $ \bs ->
        let rFused = either (const Nothing) Just (parseKwBS bs)
            rUnfused = either (const Nothing) Just (parseKwUnfusedBS bs)
         in rFused === rUnfused

propArithBSAndTextAgree :: Property
propArithBSAndTextAgree =
  forAll (listOf (elements "0123+-*() ")) $ \str ->
    let txt = T.pack str
        bs = TE.encodeUtf8 txt
     in parseArithBS bs === parseArithText txt

-- | Generate random valid arithmetic expressions and verify compiled evaluator!
data ArithExpr
  = Lit Int
  | Add ArithExpr ArithExpr
  | Sub ArithExpr ArithExpr
  | Mul ArithExpr ArithExpr
  deriving (Show)

evalArith :: ArithExpr -> Int
evalArith = \case
  Lit n -> n
  Add a b -> evalArith a + evalArith b
  Sub a b -> evalArith a - evalArith b
  Mul a b -> evalArith a * evalArith b

renderArith :: ArithExpr -> String
renderArith = \case
  Lit n -> show n
  Add a b -> "(" <> renderArith a <> " + " <> renderArith b <> ")"
  Sub a b -> "(" <> renderArith a <> " - " <> renderArith b <> ")"
  Mul a b -> "(" <> renderArith a <> " * " <> renderArith b <> ")"

genArithExpr :: Int -> Gen ArithExpr
genArithExpr n
  | n <= 0 = Lit <$> chooseInt (0, 999)
  | otherwise =
      frequency
        [ (2, Lit <$> chooseInt (0, 999))
        , (3, Add <$> genArithExpr (n - 1) <*> genArithExpr (n - 1))
        , (3, Sub <$> genArithExpr (n - 1) <*> genArithExpr (n - 1))
        , (3, Mul <$> genArithExpr (n - 1) <*> genArithExpr (n - 1))
        ]

propArithEvalCorrect :: Property
propArithEvalCorrect =
  forAll (sized $ \s -> genArithExpr (min 4 (s `div` 4 + 1))) $ \e ->
    let src = BS8.pack (renderArith e)
     in parseArithBS src === Right (evalArith e)

-- ---------------------------------------------------------------------------
-- Unit tests
-- ---------------------------------------------------------------------------

unitTests :: TestTree
unitTests =
  testGroup
    "Staged fused & unfused codegen unit tests"
    [ testCase "Dyck works identically across ByteString, Text, ShortByteString, String" $ do
        parseDyckBS "()((()))(()())" @?= Right 7
        parseDyckText "()((()))(()())" @?= Right 7
        parseDyckSBS "()((()))(()())" @?= Right 7
        parseDyckString "()((()))(()())" @?= Right 7
        parseDyckBS "" @?= Right 0
        case parseDyckBS "((()" of
          Left err -> errPos err @?= SourcePos "<input>" 1 5
          Right v -> assertFailure ("expected error, got: " <> show v)
    , testCase "Sexp AST & atom counter work on ByteString and zero-copy Text" $ do
        parseSexpCountBS " ( a b ( c1 d2 ) () e ) \n" @?= Right 5
        parseSexpCountUnfusedBS " ( a b ( c1 d2 ) () e ) \n" @?= Right 5
        parseSexpASTBS "(a (b c))" @?= Right (SListNode [SAtomNode "a", SListNode [SAtomNode "b", SAtomNode "c"]])
        parseSexpASTText "(a (b c))" @?= Right (SListNode [SAtomNode "a", SListNode [SAtomNode "b", SAtomNode "c"]])
    , testCase "Prefix mode returns remaining slice" $ do
        parseSexpCountPrefixBS "(a b) trailing" @?= Right (2, " trailing")
    , testCase "Fused & unfused JSON parsers agree on collect_80.json corpus" $ do
        jsonData <- BS.readFile "bench/data/json/collect_80.json"
        let rF = parseJsonFused jsonData
            rU = parseJsonUnfused jsonData
        rF @?= rU
        case rF of
          Right n -> assertBool ("expected >= 80 objects, got " <> show n) (n >= 80)
          Left err -> assertFailure (prettyParseError jsonData err)
    , testCase "SWAR string scanning & multi-byte literals handle all lengths 0..25 and EOF boundaries" $ do
        -- Test string lengths across 8-byte SWAR chunk boundaries (0..25) with & without escapes
        mapM_
          ( \n -> do
              let s = BS.replicate n (fromIntegral (fromEnum 'a'))
                  doc = "{\"k\":\"" <> s <> "\",\"b\":true,\"f\":false,\"n\":null}"
              parseJsonFused doc @?= Right 1
              parseJsonFused doc @?= parseJsonUnfused doc
              let escDoc = "{\"k\":\"" <> s <> "\\\"x\\\\y\"}"
              parseJsonFused escDoc @?= Right 1
              parseJsonFused escDoc @?= parseJsonUnfused escDoc
          )
          [0 .. 25]
        -- Truncated multi-byte literals at EOF must fail cleanly without out-of-bounds reads
        mapM_
          ( \bad -> do
              case parseJsonFused bad of
                Left _ -> pure ()
                Right v -> assertFailure ("expected parse error for " <> show bad <> ", got " <> show v)
          )
          ["{\"a\":t}", "{\"a\":tr}", "{\"a\":tru}", "{\"a\":f}", "{\"a\":fals}", "{\"a\":nul}", "{\"a\":\"abc"]
    , testCase "Fused JSON parse error has accurate line, column, and label" $ do
        let badJson = "{\n  \"count\": }\n}"
        case parseJsonFused badJson of
          Left err -> do
            errPos err @?= SourcePos "<input>" 2 12
            errUnexpected err @?= Just (UnexpectedByte (fromIntegral (fromEnum '}')))
            assertBool
              ("expected JSON value label, got: " <> show (errExpected err))
              (S.member (LabelItem "JSON value") (errExpected err))
          Right v -> assertFailure ("expected error, got: " <> show v)
    , testCase "Arithmetic evaluator respects precedence & left associativity" $ do
        parseArithBS "1 + 2 * 3 + (4 + 5) * 2" @?= Right 25
        parseArithBS "10 - 3 - 2" @?= Right 5
        parseArithText "10 - 3 - 2" @?= Right 5
    , testCase "Non-prefix-free keyword grammar works identically in fused & unfused modes" $ do
        parseKwBS "if x" @?= Right (True, "x", 0)
        parseKwBS "iffy" @?= Right (False, "iffy", 0)
        parseKwBS "if iffy ==" @?= Right (True, "iffy", 2)
        parseKwBS "iffy =" @?= Right (False, "iffy", 1)
        parseKwUnfusedBS "iffy" @?= Right (False, "iffy", 0)
        parseKwUnfusedBS "if iffy ==" @?= Right (True, "iffy", 2)
    , testCase "Unicode UTF-8 lexer/parser works on both ByteString and zero-copy Text" $ do
        let txt = T.pack "λ αβ → γδ"
            bs = TE.encodeUtf8 txt
        parseUnicodeText txt @?= Right ("αβ", "γδ")
        parseUnicodeBS bs @?= Right (TE.encodeUtf8 "αβ", TE.encodeUtf8 "γδ")
    , testCase "Plain Enum tokens work without GADT/deriveToken boilerplate and erase UnitTok" $ do
        parsePlainBracketBS "[a, b1, c2]" @?= Right 3
        parsePlainBracketBS "[]" @?= Right 0
        parsePlainBracketText "[foo, bar]" @?= Right 2
        case parsePlainBracketBS "[a, b" of
          Left err -> do
            assertBool
              ("expected PBClose in error, got: " <> show (errExpected err))
              (S.member (TokenItem "PBClose") (errExpected err))
          Right v -> assertFailure ("expected error, got: " <> show v)
    , testCase "compileParser rejects invalid grammar at compile time" $ do
        $$(expectSpliceError (compileParserWith byteStringBackend dyckLexer (tok DLP <|> tok DLP))) @?= True
    , testCase "GHC Core inspection proves zero Token/Regex/DGNF types in fused parsers" $ do
        assertInspection "parseDyckBS hasNoType Token" inspectDyckNoToken
        assertInspection "parseDyckBS hasNoType Regex" inspectDyckNoRegex
        assertInspection "parseSexpCountBS hasNoType Token" inspectSexpNoToken
        assertInspection "parseSexpCountBS hasNoType Regex" inspectSexpNoRegex
        assertInspection "parseSexpCountBS hasNoType DGNF" inspectSexpNoDGNF
        assertInspection "parseJsonFused hasNoType Token" inspectJsonNoToken
        assertInspection "parsePlainBracketBS hasNoType UnitTok" inspectPlainEnumNoUnitTok
    ]

test_staged :: TestTree
test_staged =
  testGroup
    "Staged codegen tests"
    [ unitTests
    , testProperty "all 4 InputBackends agree on Dyck" propAllBackendsDyckAgree
    , testProperty "fused matches unfused on arbitrary Sexp inputs" propFusedMatchesUnfusedSexp
    , testProperty "fused matches unfused on non-prefix-free keyword inputs" propFusedMatchesUnfusedKw
    , testProperty "ByteString and Text backends agree on arbitrary Arith inputs" propArithBSAndTextAgree
    , testProperty "compiled Arith evaluator matches reference semantics" propArithEvalCorrect
    ]
