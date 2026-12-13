{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module RegexLexerTests where

import qualified Data.Bits as Bits
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (chr)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import GHC.Exts (Int (..))
import Hasp.Error (ParseError (..))
import Hasp.Lexer
import Hasp.Regex
import Hasp.Regex.ByteSet (ByteSet, ByteSetPred (..), asciiNibbleLo16, evalByteSetPred, synthesizeByteSetPred)
import qualified Hasp.Regex.ByteSet as BSet
import Hasp.Runtime (
  scanUntil1Addr#,
  scanUntil2Addr#,
  scanUntil3Addr#,
  scanUntil4Addr#,
  scanWhileAsciiLutAddr#,
  withBSBuf,
 )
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
-- ByteSetPred synthesizer & AVX2 SIMD scanner soundness properties
-- ---------------------------------------------------------------------------

-- | Every synthesized ByteSetPred agrees with BSet.member on all 256 byte values.
propByteSetPredSound :: ArbByteSet -> Property
propByteSetPredSound (ArbByteSet bs) =
  let p = synthesizeByteSetPred bs
   in counterexample ("pred = " <> show p) $
        all (\w -> evalByteSetPred p w == BSet.member w bs) [0 .. 255]

-- | Narrow-span ByteSets (span < 64) synthesize exact PredOrRange / PredBitmask64 predicates.
propByteSetPredSmallWindowSound :: Word8 -> [Word8] -> Property
propByteSetPredSmallWindowSound base offsets =
  let ws = [base + (o `mod` 64) | o <- offsets, fromIntegral base + fromIntegral (o `mod` 64) <= (255 :: Int)]
      bs = BSet.fromList ws
      p = synthesizeByteSetPred bs
   in counterexample ("pred = " <> show p) $
        all (\w -> evalByteSetPred p w == BSet.member w bs) [0 .. 255]

-- | asciiNibbleLo16 encodes any ASCII ByteSet (subset of 0..127) with 100% precision over 0..255,
-- and the AVX2/SSE2 C scanner agrees with a pure reference scan across unaligned offsets and lengths.
propAsciiNibbleSimdSound :: [Word8] -> [Word8] -> Property
propAsciiNibbleSimdSound setBytes inputBytes =
  let asciiBs = BSet.fromList [b Bits..&. 0x7F | b <- setBytes]
      lo16 = asciiNibbleLo16 asciiBs
      lo16Bs = BS.pack lo16
      inp = BS.pack inputBytes
      tableExact =
        all
          ( \w ->
              let viaTbl = w < 128 && Bits.testBit (lo16 !! fromIntegral (w Bits..&. 0x0F)) (fromIntegral (w `Bits.shiftR` 4))
               in viaTbl == BSet.member w asciiBs
          )
          [0 .. 255]
      refScan off =
        let go i
              | i >= BS.length inp = i
              | BSet.member (BS.index inp i) asciiBs = go (i + 1)
              | otherwise = i
         in go off
      simdScan off =
        withBSBuf inp $ \buf# _ end# ->
          withBSBuf lo16Bs $ \lut# _ _ ->
            case off of
              I# off# -> I# (scanWhileAsciiLutAddr# buf# off# end# lut#)
      offsets = [0 .. min 35 (BS.length inp)]
   in conjoin
        [ counterexample "16-byte nibble table mismatch" tableExact
        , counterexample "SIMD nibble scan mismatch" $
            all (\o -> simdScan o == refScan o) offsets
        ]

-- | Hybrid SWAR + AVX2 scanUntil{1..4} agrees with exact reference scans across lengths 0..120.
propScanUntilSimdSound :: [Word8] -> Word8 -> Word8 -> Word8 -> Word8 -> Property
propScanUntilSimdSound inputBytes c1 c2 c3 c4 =
  let inp = BS.pack inputBytes
      ref stops off =
        let go i
              | i >= BS.length inp = i
              | BS.index inp i `elem` stops = i
              | otherwise = go (i + 1)
         in go off
      run1 off = withBSBuf inp $ \buf# _ end# ->
        case (off, fromIntegral c1 :: Int) of
          (I# o#, I# w1#) -> I# (scanUntil1Addr# buf# o# end# w1#)
      run2 off = withBSBuf inp $ \buf# _ end# ->
        case (off, fromIntegral c1 :: Int, fromIntegral c2 :: Int) of
          (I# o#, I# w1#, I# w2#) -> I# (scanUntil2Addr# buf# o# end# w1# w2#)
      run3 off = withBSBuf inp $ \buf# _ end# ->
        case (off, fromIntegral c1 :: Int, fromIntegral c2 :: Int, fromIntegral c3 :: Int) of
          (I# o#, I# w1#, I# w2#, I# w3#) -> I# (scanUntil3Addr# buf# o# end# w1# w2# w3#)
      run4 off = withBSBuf inp $ \buf# _ end# ->
        case (off, fromIntegral c1 :: Int, fromIntegral c2 :: Int, fromIntegral c3 :: Int, fromIntegral c4 :: Int) of
          (I# o#, I# w1#, I# w2#, I# w3#, I# w4#) -> I# (scanUntil4Addr# buf# o# end# w1# w2# w3# w4#)
      offsets = [0 .. min 35 (BS.length inp)]
   in conjoin
        [ all (\o -> run1 o == ref [c1] o) offsets
        , all (\o -> run2 o == ref [c1, c2] o) offsets
        , all (\o -> run3 o == ref [c1, c2, c3] o) offsets
        , all (\o -> run4 o == ref [c1, c2, c3, c4] o) offsets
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
    , testCase "ByteSetPred synthesizer selects expected optimal forms" $ do
        let alphaSet = BSet.union (BSet.range 65 90) (BSet.range 97 122)
            hexAlpha = BSet.union (BSet.range 65 70) (BSet.range 97 102)
            expSet = BSet.fromList [69, 101] -- 'E', 'e'
            wsSet = BSet.fromList [9, 10, 13, 32]
            wideMulti = foldr BSet.union BSet.empty [BSet.range 48 57, BSet.range 65 90, BSet.range 97 122, BSet.fromList [45, 95]]
        synthesizeByteSetPred BSet.empty @?= PredEmpty
        synthesizeByteSetPred BSet.full @?= PredFull
        synthesizeByteSetPred (BSet.singleton 42) @?= PredSingle 42
        synthesizeByteSetPred (BSet.range 48 57) @?= PredRange 48 57
        synthesizeByteSetPred alphaSet @?= PredOrRange 32 97 122
        synthesizeByteSetPred hexAlpha @?= PredOrRange 32 97 102
        synthesizeByteSetPred expSet @?= PredOrRange 32 101 101
        case synthesizeByteSetPred wsSet of
          PredBitmask64 9 _ -> pure ()
          other -> assertFailure ("expected PredBitmask64 for whitespace, got: " <> show other)
        case synthesizeByteSetPred wideMulti of
          PredLut _ -> pure ()
          other -> assertFailure ("expected PredLut for wide identifier set, got: " <> show other)
    , testCase "AVX2/SSE2 scanners handle lengths 0..100 and high bytes >= 0x80" $ do
        let identSet = foldr BSet.union BSet.empty [BSet.range 65 90, BSet.range 97 122, BSet.range 48 57, BSet.fromList [45, 95]]
            lo16Bs = BS.pack (asciiNibbleLo16 identSet)
        mapM_
          ( \n -> do
              let bs = BS.replicate n 65 <> BS.singleton 0xFF <> BS.replicate 40 65
                  gotLut = withBSBuf bs $ \buf# _ end# ->
                    withBSBuf lo16Bs $ \lut# _ _ ->
                      I# (scanWhileAsciiLutAddr# buf# 0# end# lut#)
                  gotStop = withBSBuf bs $ \buf# _ end# ->
                    I# (scanUntil1Addr# buf# 0# end# 255#)
              gotLut @?= n
              gotStop @?= n
          )
          [0 .. 100]
    ]

test_regexLexer :: TestTree
test_regexLexer =
  testGroup
    "Regex & Lexer tests"
    [ unitTests
    , testProperty "ByteSet boolean algebra & conversions" propByteSetAlgebra
    , testProperty "ByteSet toRanges round-trip & minimality" propByteSetRanges
    , testProperty "ByteSet partitionClasses covers 0..255 disjointly" propPartitionClasses
    , testProperty "ByteSetPred synthesizer soundness (all 256 bytes)" propByteSetPredSound
    , testProperty "ByteSetPred narrow-window soundness (bitmask/OR-range)" propByteSetPredSmallWindowSound
    , testProperty "ASCII 16-byte nibble-LUT & SIMD scanner soundness" propAsciiNibbleSimdSound
    , testProperty "Hybrid SWAR + AVX2 scanUntil{1..4} soundness" propScanUntilSimdSound
    , testProperty "Brzozowski derivative soundness" propDerivSound
    , testProperty "Character-class partitioning soundness (Owens et al.)" propCharClassesSound
    , testProperty "Extended regex boolean ops (<|>, .&., complement, diff)" propRegexBoolOps
    , testProperty "UTF-8 charRange soundness across all Unicode planes" propUtf8CharRange
    , testProperty "Lexer canonicalization preserves longest-match & ensures disjointness" propCanonicalLexerEquiv
    ]
