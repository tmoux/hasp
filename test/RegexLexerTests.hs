{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module RegexLexerTests where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (chr, ord)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import Hasp.Error (ParseError (..))
import Hasp.Lexer
import Hasp.Regex
import Hasp.Regex.ByteSet (ByteSet)
import qualified Hasp.Regex.ByteSet as BSet
import Hasp.Stream (Token (..))
import Hasp.Token (Some (..), deriveToken, withSome)
import Test.QuickCheck hiding (Some, (.&.), (==>))
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)

-- ---------------------------------------------------------------------------
-- Test token GADT for lexer tests
-- ---------------------------------------------------------------------------

data LexTok a where
  TBool :: LexTok Bool
  TInt :: LexTok Int
  TFloat :: LexTok BS.ByteString
  TIdent :: LexTok BS.ByteString
  TPlus :: LexTok ()
  TComma :: LexTok ()
  TField :: LexTok BS.ByteString
  TCRLF :: LexTok ()
  TLam :: LexTok ()
  TArrow :: LexTok ()

$(deriveToken ''LexTok)

-- | Render a lexed token list to comparable strings for assertions.
showLexed :: [Some (Token LexTok)] -> [String]
showLexed = map $ \st -> withSome st $ \case
  Token TBool b -> "Bool(" <> show b <> ")"
  Token TInt n -> "Int(" <> show n <> ")"
  Token TFloat s -> "Float(" <> BS8.unpack s <> ")"
  Token TIdent s -> "Ident(" <> BS8.unpack s <> ")"
  Token TPlus () -> "Plus"
  Token TComma () -> "Comma"
  Token TField s -> "Field(" <> BS8.unpack s <> ")"
  Token TCRLF () -> "CRLF"
  Token TLam () -> "Lam"
  Token TArrow () -> "Arrow"

-- ---------------------------------------------------------------------------
-- Generators
-- ---------------------------------------------------------------------------

newtype ArbByteSet = ArbByteSet ByteSet
  deriving (Show)

instance Arbitrary ArbByteSet where
  arbitrary =
    frequency
      [ (1, pure (ArbByteSet BSet.empty))
      , (1, pure (ArbByteSet BSet.full))
      , (3, ArbByteSet <$> (BSet.range <$> arbitrary <*> arbitrary))
      , (5, ArbByteSet . BSet.fromList <$> arbitrary)
      ]

-- | Small alphabet [0x61..0x64] ('a'..'d') so random regexes and strings overlap heavily.
smallBytes :: [Word8]
smallBytes = [0x61, 0x62, 0x63, 0x64]

genSmallByteSet :: Gen ByteSet
genSmallByteSet = BSet.fromList <$> sublistOf smallBytes

genSmallString :: Gen BS.ByteString
genSmallString = do
  n <- chooseInt (0, 8)
  BS.pack <$> vectorOf n (elements smallBytes)

newtype SmallRegex = SmallRegex Regex
  deriving (Show)

instance Arbitrary SmallRegex where
  arbitrary = SmallRegex <$> sized (\s -> go (min 3 (s `div` 4 + 1)))
   where
    go :: Int -> Gen Regex
    go n
      | n <= 0 =
          frequency
            [ (1, pure rBot)
            , (2, pure rEps)
            , (6, rSet <$> genSmallByteSet)
            ]
      | otherwise =
          frequency
            [ (1, pure rBot)
            , (1, pure rEps)
            , (3, rSet <$> genSmallByteSet)
            , (3, rSeq <$> go (n - 1) <*> go (n - 1))
            , (3, rAlt <$> go (n - 1) <*> go (n - 1))
            , (2, rAnd <$> go (n - 1) <*> go (n - 1))
            , (2, rStar <$> go (n - 1))
            , (2, rNot <$> go (n - 1))
            ]

-- | Valid Unicode scalar (avoiding surrogates 0xD800..0xDFFF).
genUnicodeScalar :: Gen Char
genUnicodeScalar =
  frequency
    [ (3, chr <$> chooseInt (0x00, 0x7F))
    , (3, chr <$> chooseInt (0x80, 0x7FF))
    , (2, chr <$> chooseInt (0x800, 0xD7FF))
    , (1, chr <$> chooseInt (0xE000, 0xFFFF))
    , (2, chr <$> chooseInt (0x10000, 0x10FFFF))
    ]

-- ---------------------------------------------------------------------------
-- ByteSet properties
-- ---------------------------------------------------------------------------

propByteSetAlgebra :: ArbByteSet -> ArbByteSet -> Word8 -> Property
propByteSetAlgebra (ArbByteSet a) (ArbByteSet b) w =
  conjoin
    [ BSet.complement (BSet.complement a) === a
    , BSet.complement (BSet.union a b) === BSet.intersection (BSet.complement a) (BSet.complement b)
    , BSet.complement (BSet.intersection a b) === BSet.union (BSet.complement a) (BSet.complement b)
    , BSet.difference a b === BSet.intersection a (BSet.complement b)
    , BSet.member w (BSet.union a b) === (BSet.member w a || BSet.member w b)
    , BSet.member w (BSet.intersection a b) === (BSet.member w a && BSet.member w b)
    , BSet.member w (BSet.complement a) === not (BSet.member w a)
    , BSet.size a === length (BSet.toList a)
    , BSet.fromList (BSet.toList a) === a
    , BSet.firstByte a === case BSet.toList a of [] -> Nothing; (x : _) -> Just x
    ]

propByteSetRanges :: ArbByteSet -> Property
propByteSetRanges (ArbByteSet a) =
  let rs = BSet.toRanges a
      rebuilt = foldl' (\acc (lo, hi) -> BSet.union acc (BSet.range lo hi)) BSet.empty rs
      ordered = and $ zipWith (\(_, hi1) (lo2, _) -> hi1 + 1 < lo2) rs (drop 1 rs)
      validPairs = all (uncurry (<=)) rs
   in conjoin
        [ rebuilt === a
        , property ordered
        , property validPairs
        ]

propPartitionClasses :: [ArbByteSet] -> Property
propPartitionClasses raw =
  let sets = map (\(ArbByteSet s) -> s) (take 8 raw)
      classes = BSet.partitionClasses sets
      nonEmpty = all (not . BSet.isEmpty) classes
      coversAll = foldl' BSet.union BSet.empty classes == BSet.full
      totalSize = sum (map BSet.size classes)
   in conjoin
        [ property nonEmpty
        , property coversAll
        , totalSize === 256
        ]

-- ---------------------------------------------------------------------------
-- Regex properties
-- ---------------------------------------------------------------------------

propDerivSound :: SmallRegex -> Property
propDerivSound (SmallRegex r) =
  forAll (elements smallBytes) $ \b ->
    forAll genSmallString $ \bs ->
      matches (deriv b r) bs === matches r (BS.cons b bs)

propCharClassesSound :: SmallRegex -> Property
propCharClassesSound (SmallRegex r) =
  let classes = charClasses r
      checkClass c =
        case BSet.toList c of
          [] -> False
          (b0 : bs) ->
            let d0 = deriv b0 r
             in all (\b -> deriv b r == d0) bs
   in conjoin
        [ foldl' BSet.union BSet.empty classes === BSet.full
        , property (all checkClass classes)
        ]

propRegexBoolOps :: SmallRegex -> SmallRegex -> Property
propRegexBoolOps (SmallRegex r1) (SmallRegex r2) =
  forAll genSmallString $ \bs ->
    conjoin
      [ matches (r1 <|> r2) bs === (matches r1 bs || matches r2 bs)
      , matches (r1 .&. r2) bs === (matches r1 bs && matches r2 bs)
      , matches (complement r1) bs === not (matches r1 bs)
      , matches (diff r1 r2) bs === (matches r1 bs && not (matches r2 bs))
      ]

propUtf8CharRange :: Property
propUtf8CharRange =
  forAll genUnicodeScalar $ \c1 ->
    forAll genUnicodeScalar $ \c2 ->
      forAll genUnicodeScalar $ \probe ->
        let lo = min c1 c2
            hi = max c1 c2
            r = charRange lo hi
            encoded = TE.encodeUtf8 (T.singleton probe)
         in matches r encoded === (lo <= probe && probe <= hi)

-- ---------------------------------------------------------------------------
-- Lexer canonicalization properties
-- ---------------------------------------------------------------------------

propCanonicalLexerEquiv :: Property
propCanonicalLexerEquiv =
  forAll (vectorOf 4 (arbitrary :: Gen SmallRegex)) $ \rawRs ->
    forAll genSmallString $ \bs ->
      let nonNullRs = [r | SmallRegex r <- rawRs, r /= RBot, not (nullable r)]
       in if null nonNullRs
            then discard
            else
              let rules =
                    zipWith
                      ( \idx r ->
                          if idx == (0 :: Int)
                            then r ==> skip
                            else r ==> emitSlice TIdent
                      )
                      [0 ..]
                      nonNullRs
                  rawLex = lexer rules
               in case canonicalizeLexer rawLex of
                    Left err -> counterexample ("unexpected lexer error: " <> show err) False
                    Right canon ->
                      let allCanonRs =
                            [canonSkip canon | canonSkip canon /= RBot]
                              <> map ruleRegex (canonTokenRules canon)
                          matchCount = length (filter (`matches` bs) allCanonRs)
                          rawRes = fmap showLexed (lexUnstaged rawLex bs)
                          canonRes = fmap showLexed (lexCanonical canon bs)
                          -- On errors, compare offset equality; on success, exact token equality.
                          sameOutcome = case (rawRes, canonRes) of
                            (Right ts1, Right ts2) -> ts1 == ts2
                            (Left e1, Left e2) -> errOffset e1 == errOffset e2
                            _ -> False
                       in conjoin
                            [ counterexample ("canonical rules overlapped on " <> show bs) (matchCount <= 1)
                            , counterexample
                                ("raw=" <> show rawRes <> " vs canon=" <> show canonRes)
                                sameOutcome
                            ]

-- ---------------------------------------------------------------------------
-- Unit tests (keywords, rollback, CSV, Unicode, validation errors)
-- ---------------------------------------------------------------------------

unitTests :: TestTree
unitTests =
  testGroup
    "Lexer & Regex unit tests"
    [ testCase "keywords win over identifiers on equal length, longest match wins on longer" $ do
        let l :: UnstagedLexer BS.ByteString LexTok
            l =
              lexer
                [ plus space ==> skip
                , string "true" ==> emitConstU TBool True
                , string "false" ==> emitConstU TBool False
                , alpha <> star alphaNum ==> emitSlice TIdent
                ]
        canon <- either (assertFailure . prettyLexerError) pure (canonicalizeLexer l)
        let input = "true true1 false falsehood"
            expected = ["Bool(True)", "Ident(true1)", "Bool(False)", "Ident(falsehood)"]
        fmap showLexed (lexUnstaged l input) @?= Right expected
        fmap showLexed (lexCanonical canon input) @?= Right expected
    , testCase "longest-match rollback (123e+4 rolls back to Int 123, Ident e, Plus, Int 4)" $ do
        let intRe = plus digit
            floatRe = plus digit <> char '.' <> plus digit <> opt (oneOf "eE" <> opt (oneOf "+-") <> plus digit)
              <|> plus digit <> oneOf "eE" <> opt (oneOf "+-") <> plus digit
            l :: UnstagedLexer BS.ByteString LexTok
            l =
              lexer
                [ plus space ==> skip
                , floatRe ==> emitSlice TFloat
                , intRe ==> emitInt TInt
                , char '+' ==> emit TPlus
                , plus alpha ==> emitSlice TIdent
                ]
        canon <- either (assertFailure . prettyLexerError) pure (canonicalizeLexer l)
        let input = "123e+4 123e+ 42"
            expected = ["Float(123e+4)", "Int(123)", "Ident(e)", "Plus", "Int(42)"]
        fmap showLexed (lexUnstaged l input) @?= Right expected
        fmap showLexed (lexCanonical canon input) @?= Right expected
    , testCase "CSV lexer distinguishes escaped double quotes \"\" from closing \"" $ do
        let quotedField = char '"' <> star (noneOf "\"" <|> string "\"\"") <> char '"'
            plainField = plus (noneOf ",\"\r\n")
            l :: UnstagedLexer BS.ByteString LexTok
            l =
              lexer
                [ string "\r\n" ==> emit TCRLF
                , char ',' ==> emit TComma
                , quotedField ==> emitSlice TField
                , plainField ==> emitSlice TField
                ]
        canon <- either (assertFailure . prettyLexerError) pure (canonicalizeLexer l)
        let input = "\"a\"\"b\",plain,\"x,y\"\r\n"
            expected = ["Field(\"a\"\"b\")", "Comma", "Field(plain)", "Comma", "Field(\"x,y\")", "CRLF"]
        fmap showLexed (lexUnstaged l input) @?= Right expected
        fmap showLexed (lexCanonical canon input) @?= Right expected
    , testCase "Unicode UTF-8 lexer tokens (λ, →, Greek range)" $ do
        let greekId = plus (charRange 'α' 'ω' <|> alpha)
            l :: UnstagedLexer BS.ByteString LexTok
            l =
              lexer
                [ plus space ==> skip
                , char 'λ' ==> emit TLam
                , string "→" ==> emit TArrow
                , greekId ==> emitSlice TIdent
                ]
        canon <- either (assertFailure . prettyLexerError) pure (canonicalizeLexer l)
        let input = TE.encodeUtf8 (T.pack "λ αβ → αβ")
            expected = ["Lam", "Ident(\206\177\206\178)", "Arrow", "Ident(\206\177\206\178)"]
        fmap showLexed (lexUnstaged l input) @?= Right expected
        fmap showLexed (lexCanonical canon input) @?= Right expected
    , testCase "rejects nullable lexer rules" $ do
        let bad :: UnstagedLexer BS.ByteString LexTok
            bad = lexer [star space ==> skip]
        case canonicalizeLexer bad of
          Left (NullableRule 0 _) -> pure ()
          other -> assertFailure ("expected NullableRule 0, got: " <> show (fmap (const ()) other))
    , testCase "rejects empty lexer" $ do
        let emptyL :: UnstagedLexer BS.ByteString LexTok
            emptyL = lexer []
        case canonicalizeLexer emptyL of
          Left EmptyLexer -> pure ()
          other -> assertFailure ("expected EmptyLexer, got: " <> show (fmap (const ()) other))
    , testCase "parseAsciiInt handles signed and unsigned ints" $ do
        parseAsciiInt "0" @?= 0
        parseAsciiInt "42" @?= 42
        parseAsciiInt "-17" @?= -17
        parseAsciiInt "+99" @?= 99
    , testCase "UTF-8 charRange matches exact Greek and emoji boundaries" $ do
        let greek = charRange 'α' 'ω'
            emoji = charRange '😀' '🙏'
        matches greek (TE.encodeUtf8 (T.singleton 'α')) @?= True
        matches greek (TE.encodeUtf8 (T.singleton 'λ')) @?= True
        matches greek (TE.encodeUtf8 (T.singleton 'ω')) @?= True
        matches greek (TE.encodeUtf8 (T.singleton 'a')) @?= False
        matches emoji (TE.encodeUtf8 (T.singleton '😀')) @?= True
        matches emoji (TE.encodeUtf8 (T.singleton '🙏')) @?= True
        matches emoji (TE.encodeUtf8 (T.singleton 'A')) @?= False
        ord 'α' < ord 'ω' @?= True
    ]

test_regexLexer :: TestTree
test_regexLexer =
  testGroup
    "Regex & Lexer tests"
    [ unitTests
    , testProperty "ByteSet boolean algebra & conversions" propByteSetAlgebra
    , testProperty "ByteSet toRanges round-trip & minimality" propByteSetRanges
    , testProperty "ByteSet partitionClasses covers 0..255 disjointly" propPartitionClasses
    , testProperty "Brzozowski derivative soundness" propDerivSound
    , testProperty "Character-class partitioning soundness (Owens et al.)" propCharClassesSound
    , testProperty "Extended regex boolean ops (<|>, .&., complement, diff)" propRegexBoolOps
    , testProperty "UTF-8 charRange soundness across all Unicode planes" propUtf8CharRange
    , testProperty "Lexer canonicalization preserves longest-match & ensures disjointness" propCanonicalLexerEquiv
    ]
