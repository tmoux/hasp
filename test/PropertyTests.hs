{-# LANGUAGE TemplateHaskell #-}

module PropertyTests where

import Control.Monad.Except (runExcept)
import qualified Data.ByteString as BS
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hasp.Char (CharTag, char, digit)
import Hasp.Error (SourcePos (..), computeSourcePos)
import Hasp.Examples.Parsers (E (..), hAddsL)
import Hasp.Hoas (toTerm)
import Hasp.Parser (toParser)
import Hasp.Stream (SomeToks (..), Token (..), getTag)
import Hasp.Token (Some (..), deriveToken, mkSome)
import Hasp.Typecheck (typecheck)
import Hasp.Types (Tp (..))
import Hasp.Unstaged
import Test.QuickCheck hiding (Some)
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)
import Prelude hiding (null)
import qualified Prelude

-- | Small 4-token alphabet for property testing CFE typing & parsing.
data SmallTok a where
  TA :: SmallTok ()
  TB :: SmallTok ()
  TC :: SmallTok ()
  TD :: SmallTok ()

$(deriveToken ''SmallTok)

allSmallToks :: [Some SmallTok]
allSmallToks = [mkSome TA, mkSome TB, mkSome TC, mkSome TD]

-- | Simple untyped CFE AST used to generate random grammars and sample accepted words.
data GenCFE
  = GEps
  | GBot
  | GTok (Some SmallTok)
  | GAlt GenCFE GenCFE
  | GSeq GenCFE GenCFE
  | GStar GenCFE
  | GShare GenCFE
  deriving (Show)

genSmallTok :: Gen (Some SmallTok)
genSmallTok = elements allSmallToks

genCFE :: Int -> Gen GenCFE
genCFE n
  | n <= 0 =
      frequency
        [ (2, pure GEps)
        , (1, pure GBot)
        , (6, GTok <$> genSmallTok)
        ]
  | otherwise =
      frequency
        [ (1, pure GEps)
        , (1, pure GBot)
        , (3, GTok <$> genSmallTok)
        , (3, GAlt <$> genCFE (n - 1) <*> genCFE (n - 1))
        , (3, GSeq <$> genCFE (n - 1) <*> genCFE (n - 1))
        , (2, GStar <$> genCFE (n - 1))
        , (1, GShare <$> genCFE (n - 1))
        ]

instance Arbitrary GenCFE where
  arbitrary = sized $ \s -> genCFE (min 3 (s `div` 4 + 1))

-- | Compile a 'GenCFE' into an 'UnstagedGrammar' that returns the matched token sequence.
compileGenCFE :: GenCFE -> UnstagedGrammar SmallTok [Some SmallTok]
compileGenCFE = \case
  GEps -> eps []
  GBot -> bot
  GTok (Some t) -> [mkSome t] <$ tok t
  GAlt g1 g2 -> compileGenCFE g1 <|> compileGenCFE g2
  GSeq g1 g2 -> (<>) <$> compileGenCFE g1 <*> compileGenCFE g2
  GStar g -> manyFoldLU (<>) [] (compileGenCFE g)
  GShare g -> share (compileGenCFE g) (\g' -> (<>) <$> g' <*> g')

-- | Sample up to @k@ bounded words in the denotational language of a 'GenCFE'.
sampleWords :: Int -> GenCFE -> [[Some SmallTok]]
sampleWords bound = take 12 . go bound
 where
  go :: Int -> GenCFE -> [[Some SmallTok]]
  go _ GEps = [[]]
  go _ GBot = []
  go _ (GTok t) = [[t]]
  go b (GAlt g1 g2) = interleave (go b g1) (go b g2)
  go b (GSeq g1 g2) =
    [ w1 <> w2
    | w1 <- take 4 (go b g1)
    , w2 <- take 4 (go b g2)
    ]
  go b (GStar g)
    | b <= 0 = [[]]
    | otherwise =
        []
          : [ w1 <> ws
            | w1 <- take 3 (go (b - 1) g)
            , not (Prelude.null w1)
            , ws <- take 3 (go (b - 1) (GStar g))
            ]
  go b (GShare g) =
    let ws = take 4 (go b g)
     in [w1 <> w2 | w1 <- ws, w2 <- ws]

  interleave [] ys = ys
  interleave xs [] = xs
  interleave (x : xs) (y : ys) = x : y : interleave xs ys

toStream :: [Some SmallTok] -> SomeToks SmallTok
toStream = SomeToks . map mkTok
 where
  mkTok :: Some SmallTok -> Some (Token SmallTok)
  mkTok (Some TA) = mkSome (Token TA ())
  mkTok (Some TB) = mkSome (Token TB ())
  mkTok (Some TC) = mkSome (Token TC ())
  mkTok (Some TD) = mkSome (Token TD ())

-- | Soundness & Completeness of typechecking and parsing (asp Theorems 4.3, 4.6, 4.7):
-- For any well-typed random CFE g with inferred type tp and any word w in [[g]]:
--   1. w == [] ==> tp.null
--   2. w == c:_ ==> c ∈ tp.first
--   3. For every valid delimiter d (d ∉ tp.flast, and d ∉ tp.first if tp.null),
--      parsing (w ++ [d]) consumes exactly w and stops at [d].
typeSoundAndComplete :: GenCFE -> Property
typeSoundAndComplete gcfe =
  let g = compileGenCFE gcfe
   in case runExcept (typecheck (toTerm g)) of
        Left _ -> discard
        Right typed@(_, tp) ->
          let p = toParser typed
              wordsInLang = sampleWords 3 gcfe
              validDelims =
                [ d
                | d <- allSmallToks
                , not (S.member d tp.flast)
                , not tp.null || not (S.member d tp.first)
                ]
              checkWord w =
                let nullOk = not (Prelude.null w) || tp.null
                    firstOk = case w of
                      [] -> True
                      (c : _) -> S.member c tp.first
                    parseOk =
                      all
                        ( \d -> case parse p (toStream (w <> [d])) of
                            Just (matched, SomeToks remToks) ->
                              matched == w && map getTag remToks == [d]
                            Nothing -> False
                        )
                        validDelims
                 in nullOk && firstOk && parseOk
           in property (all checkWord wordsInLang)

-- | Explicit 'share' must be semantically identical to inlining the subgrammar.
shareEquivalence :: String -> Property
shareEquivalence s =
  let sub :: UnstagedGrammar CharTag Char
      sub = char 'a' <|> char 'b'
      shared = share sub (\x -> (:) <$> x <*> star x)
      inlined = (:) <$> sub <*> star sub
   in parse (makeParser shared) s === parse (makeParser inlined) s

-- | Strict left-folding Kleene star ('manyFoldLU') matches 'foldl'' over 'many'.
manyFoldLEquivalence :: String -> Property
manyFoldLEquivalence s =
  let folded = manyFoldLU (\acc d -> acc * 10 + d) (0 :: Integer) (fromIntegral <$> digit)
      listed = foldl' (\acc d -> acc * 10 + d) (0 :: Integer) <$> many (fromIntegral <$> digit)
   in parse (makeParser folded) s === parse (makeParser listed) s

-- | FoldL1-backed 'chainl1' matches reference left-associative evaluation.
chainl1Equivalence :: NonEmptyList (NonNegative Int) -> Property
chainl1Equivalence (NonEmpty rawDigits) =
  let ds = map (\(NonNegative n) -> n `mod` 10) rawDigits
      input = foldr1 (\a b -> a <> "+" <> b) (map show ds)
      expectedTree = foldl1 (:+:) (map C ds)
   in parse (makeParser hAddsL) input === Just (expectedTree, "")

-- | 'computeSourcePos' is 1-based and monotonically non-decreasing in (line, col)
-- as byte offset increases on arbitrary UTF-8 strings.
sourcePosMonotonic :: String -> Property
sourcePosMonotonic txt =
  let bs = TE.encodeUtf8 (T.pack txt)
      n = BS.length bs
      positions = [computeSourcePos "prop" bs i | i <- [0 .. n]]
      inRange = all (\p -> sourceLine p >= 1 && sourceColumn p >= 1) positions
      mono = and $ zipWith (\p1 p2 -> (sourceLine p1, sourceColumn p1) <= (sourceLine p2, sourceColumn p2)) positions (drop 1 positions)
   in property (inRange && mono)

test_properties :: TestTree
test_properties =
  testGroup
    "Property tests"
    [ testProperty "type soundness & parser completeness on random CFEs" typeSoundAndComplete
    , testProperty "share is semantically equivalent to inlining" shareEquivalence
    , testProperty "manyFoldLU matches foldl' over many" manyFoldLEquivalence
    , testProperty "FoldL1-backed chainl1 left-associates" chainl1Equivalence
    , testProperty "computeSourcePos is 1-based and monotonic on UTF-8" sourcePosMonotonic
    ]
