{-# LANGUAGE TemplateHaskell #-}

module DGNFTests where

import Control.Monad.Except (runExcept)
import Data.Bifunctor (second)
import Hasp.Char (CharTag, char, digit, paren)
import Hasp.DGNF
import Hasp.Examples.Parsers
import Hasp.Examples.Sexp (parseSexp, parseTokens)
import Hasp.Hoas (foldL1A, toTerm)
import Hasp.Parser (toParser)
import Hasp.Stream (SomeToks (..), Stream, Token (..), getTag)
import Hasp.Token (GCompare, GShow, Some (..), deriveToken, mkSome)
import Hasp.Typecheck (prettyTypeError, typecheck)
import Hasp.Unstaged
import Test.QuickCheck hiding (Some)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (testProperty)

-- ---------------------------------------------------------------------------
-- Helper: typecheck, normalize, validate, and compare with CFE interpreter
-- ---------------------------------------------------------------------------

checkEquiv ::
  (Stream s t, Show s, Eq s, Show a, Eq a, GShow t, GCompare t) =>
  UnstagedGrammar t a ->
  [s] ->
  Assertion
checkEquiv g inputs =
  case runExcept (typecheck (toTerm g)) of
    Left err -> assertFailure ("typecheck failed: " <> prettyTypeError err)
    Right typed -> do
      let dgnf = normalize typed
          violations = validateDGNF dgnf
      violations @?= []
      let refP = toParser typed
      mapM_
        ( \inp ->
            interpDGNF dgnf inp @?= parse refP inp
        )
        inputs

-- ---------------------------------------------------------------------------
-- Random CFE generator (including Fix, Fix2, FoldL, FoldL1, Share)
-- ---------------------------------------------------------------------------

data DTok a where
  DA :: DTok ()
  DB :: DTok ()
  DC :: DTok ()
  DD :: DTok ()

$(deriveToken ''DTok)

allDToks :: [Some DTok]
allDToks = [mkSome DA, mkSome DB, mkSome DC, mkSome DD]

data GenDGNF
  = DEps
  | DBot
  | DTokE (Some DTok)
  | DAlt GenDGNF GenDGNF
  | DSeq GenDGNF GenDGNF
  | DFoldL GenDGNF
  | DFoldL1 GenDGNF GenDGNF
  | DShare GenDGNF
  | DFixA GenDGNF -- μx. ε | A · x | ...
  | DFix2AB -- mutually recursive even-length A/B with optional C payload
  deriving (Show)

genDGNF :: Int -> Gen GenDGNF
genDGNF n
  | n <= 0 =
      frequency
        [ (2, pure DEps)
        , (1, pure DBot)
        , (6, DTokE <$> elements allDToks)
        ]
  | otherwise =
      frequency
        [ (1, pure DEps)
        , (1, pure DBot)
        , (3, DTokE <$> elements allDToks)
        , (3, DAlt <$> genDGNF (n - 1) <*> genDGNF (n - 1))
        , (3, DSeq <$> genDGNF (n - 1) <*> genDGNF (n - 1))
        , (2, DFoldL <$> genDGNF (n - 1))
        , (2, DFoldL1 <$> genDGNF (n - 1) <*> genDGNF (n - 1))
        , (1, DShare <$> genDGNF (n - 1))
        , (2, DFixA <$> genDGNF (n - 1))
        , (1, pure DFix2AB)
        ]

instance Arbitrary GenDGNF where
  arbitrary = sized $ \s -> genDGNF (min 3 (s `div` 4 + 1))

-- | Compile a 'GenDGNF' into an 'UnstagedGrammar' returning the matched tokens.
compileGen :: GenDGNF -> UnstagedGrammar DTok [Some DTok]
compileGen = \case
  DEps -> eps []
  DBot -> bot
  DTokE (Some t) -> [mkSome t] <$ tok t
  DAlt g1 g2 -> compileGen g1 <|> compileGen g2
  DSeq g1 g2 -> (<>) <$> compileGen g1 <*> compileGen g2
  DFoldL g -> manyFoldLU (<>) [] (compileGen g)
  DFoldL1 g1 g2 -> foldL1A (uncurry (<>)) (compileGen g1) (compileGen g2)
  DShare g -> share (compileGen g) (\g' -> (<>) <$> g' <*> g')
  DFixA g ->
    fix $ \p ->
      eps []
        <|> ((\xs ys -> mkSome DA : xs <> ys) <$> (tok DA *> compileGen g) <*> p)
  DFix2AB ->
    fst $
      fix2 $ \evenP oddP ->
        ( eps [] <|> ((mkSome DA :) <$> (tok DA *> oddP))
        , (mkSome DB :) <$> (tok DB *> evenP)
        )

toDStream :: [Some DTok] -> SomeToks DTok
toDStream = SomeToks . map mkTok
 where
  mkTok :: Some DTok -> Some (Token DTok)
  mkTok (Some DA) = mkSome (Token DA ())
  mkTok (Some DB) = mkSome (Token DB ())
  mkTok (Some DC) = mkSome (Token DC ())
  mkTok (Some DD) = mkSome (Token DD ())

genDList :: Gen [Some DTok]
genDList = do
  n <- chooseInt (0, 12)
  vectorOf n (elements allDToks)

-- | Theorem 3.7 + Theorem 3.8 of flap:
-- Every well-typed CFE normalizes to a valid DGNF grammar, and interpDGNF
-- agrees identically with the CFE interpreter on arbitrary token streams.
propDGNFValidAndSound :: GenDGNF -> Property
propDGNFValidAndSound gd =
  let g = compileGen gd
   in case runExcept (typecheck (toTerm g)) of
        Left _ -> discard
        Right typed ->
          let dgnf = normalize typed
              refP = toParser typed
              normRes = fmap (second (map getTag . unSomeToks))
           in forAll (vectorOf 10 genDList) $ \tokLists ->
                conjoin
                  [ validateDGNF dgnf === []
                  , conjoin
                      [ normRes (interpDGNF dgnf (toDStream ts)) === normRes (parse refP (toDStream ts))
                      | ts <- tokLists
                      ]
                  ]

-- | Differential test of DGNF vs CFE on arbitrary parenthesized strings for Dyck.
propDyckDGNFEquiv :: Property
propDyckDGNFEquiv =
  forAll (listOf (elements "()a")) $ \s ->
    case runExcept (typecheck (toTerm hDyck)) of
      Left err -> counterexample (prettyTypeError err) False
      Right typed ->
        interpDGNF (normalize typed) s === parse (toParser typed) s

-- | Differential test of DGNF vs CFE on parenthesized arithmetic (FoldL1 on left of Seq).
propParenArithDGNFEquiv :: Property
propParenArithDGNFEquiv =
  let parenArith :: UnstagedGrammar CharTag E
      parenArith = fix $ \e ->
        chainl1 (C <$> digit <|> paren e) ((:+:) <$ char '+')
   in forAll (listOf (elements "012+()x")) $ \s ->
        case runExcept (typecheck (toTerm parenArith)) of
          Left err -> counterexample (prettyTypeError err) False
          Right typed ->
            let dgnf = normalize typed
             in conjoin
                  [ validateDGNF dgnf === []
                  , interpDGNF dgnf s === parse (toParser typed) s
                  ]

-- ---------------------------------------------------------------------------
-- Unit tests
-- ---------------------------------------------------------------------------

unitTests :: TestTree
unitTests =
  testGroup
    "DGNF unit tests"
    [ testCase "existing example grammars normalize validly and match CFE interpreter" $ do
        checkEquiv hEps ["", "abc"]
        checkEquiv hParens ["(c)", "(d)", "", "(c)x"]
        checkEquiv word ["", "abc", "abc 123", "123"]
        checkEquiv hAlt ["c", "d", "e", "cd"]
        checkEquiv hStarParen ["", "(c)", "(c)(c)[]", "(d)"]
        checkEquiv sexp ["a", "(abc)", "(a(b(f)c))", "((a)", ""]
        checkEquiv hSexpChar ["(abc)deef", "ab", "(a)"]
        checkEquiv hMultiSexp ["", "(abc)()(c)d", "((a)"]
        checkEquiv hDyck ["", "()", "()((()))(()())", "(((())))()()()()", "((()"]
        checkEquiv hAddsR ["3", "3+5+9", "3+", ""]
        checkEquiv hAddsL ["3", "3+5+9", "3+", ""]
        checkEquiv hMutualEvenOdd ["", "ab", "ababab!", "aba", "b"]
        checkEquiv hSharedSome ["(a)", "(a)(b)(c)!", "", "(1)"]
        checkEquiv hCountLetters ["", "hello123", "123"]
        checkEquiv hSumDigits ["", "12345!", "abc"]
    , testCase "parenthesized chainl1 (FoldL1 on left of Seq)" $ do
        let parenArith :: UnstagedGrammar CharTag E
            parenArith = fix $ \e ->
              chainl1 (C <$> digit <|> paren e) ((:+:) <$ char '+')
        checkEquiv parenArith ["1+2+3", "(1+2)+3", "1+(2+3+4)", "((1+2)+3)+4", "(1+2"]
    , testCase "fix3 mutually recursive grammar normalizes validly and matches CFE" $ do
        let (pA, _, _) =
              fix3 $ \a b c ->
                ( eps (0 :: Int) <|> ((+ 1) <$ char 'a' <*> b)
                , (+ 1) <$ char 'b' <*> c
                , (+ 1) <$ char 'c' <*> a
                )
        checkEquiv pA ["", "abc", "abcabc!", "ab", "a"]
    , testCase "flap s-expression grammar (parseSexp) normalizes validly and matches CFE" $ do
        let inputs = map parseTokens ["(a b c)", "((a)", "(a b c (de fg hij klm) zz e)", "a12345", "()"]
        typed <- either (assertFailure . prettyTypeError) pure (runExcept (typecheck (toTerm parseSexp)))
        let dgnf = normalize typed
            refP = toParser typed
            normRes = fmap (second (map getTag . unSomeToks))
        validateDGNF dgnf @?= []
        mapM_ (\inp -> normRes (interpDGNF dgnf inp) @?= normRes (parse refP inp)) inputs
    , testCase "staged grammars normalize cleanly and pass validateDGNF" $ do
        case runExcept (typecheck (toTerm stagedDyck)) of
          Left err -> assertFailure (prettyTypeError err)
          Right typed -> do
            let dgnf = normalize typed
            validateDGNF dgnf @?= []
            assertBool "at least 1 NT" (statNTCount (dgnfStats dgnf) >= 1)
        case runExcept (typecheck (toTerm stagedDyckMonoidal)) of
          Left err -> assertFailure (prettyTypeError err)
          Right typed -> validateDGNF (normalize typed) @?= []
    , testCase "share reduces nonterminal count compared to inlining" $ do
        let sub :: UnstagedGrammar CharTag String
            sub = (\a b c -> [a, b, c]) <$> char 'x' <*> char 'y' <*> char 'z'
            shared = share sub (\s -> (char 'a' *> s) <|> (char 'b' *> s) <|> (char 'c' *> s))
            inlined = (char 'a' *> sub) <|> (char 'b' *> sub) <|> (char 'c' *> sub)
        tShared <- either (assertFailure . prettyTypeError) pure (runExcept (typecheck (toTerm shared)))
        tInlined <- either (assertFailure . prettyTypeError) pure (runExcept (typecheck (toTerm inlined)))
        let sShared = dgnfStats (normalize tShared)
            sInlined = dgnfStats (normalize tInlined)
        assertBool
          ("expected shared NT count (" <> show sShared <> ") < inlined (" <> show sInlined <> ")")
          (statNTCount sShared < statNTCount sInlined)
        checkEquiv shared ["axyz", "bxyz", "cxyz", "ax"]
    ]

test_dgnf :: TestTree
test_dgnf =
  testGroup
    "DGNF normalization tests"
    [ unitTests
    , testProperty "normalization produces valid DGNF and preserves semantics on random CFEs" propDGNFValidAndSound
    , testProperty "DGNF matches CFE on arbitrary Dyck inputs" propDyckDGNFEquiv
    , testProperty "DGNF matches CFE on arbitrary parenthesized chainl1 inputs" propParenArithDGNFEquiv
    ]
