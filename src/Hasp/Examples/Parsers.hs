{-# LANGUAGE TemplateHaskellQuotes #-}

module Hasp.Examples.Parsers (
  Sexp (..),
  E (..),
  letter,
  word,
  sexp,
  hEps,
  hParens,
  hAlt,
  hStarParen,
  hSexpChar,
  hMultiSexp,
  hBadFixpoint,
  hBadFixBot,
  hBadDisj,
  hBadSeqNullable,
  hBadStarNullable,
  hDyck,
  hAddsR,
  hAddsL,
  hMutualEvenOdd,
  hSharedSome,
  hCountLetters,
  hSumDigits,
  -- * Staged example grammars (for compile-time TH checks)
  stagedDyck,
  stagedDyckMonoidal,
  stagedBadFixpoint,
  stagedBadStar,
  makeParser,
) where

import Hasp.Char
import Hasp.Hoas (
  StagedGrammar,
  epsL,
  manyFoldL,
  map2,
  (*>>),
  (<<*),
  (<$$>),
  (<@@>),
  (==>),
 )
import qualified Hasp.Hoas as H
import Hasp.Unstaged

data Sexp = Sym Char | SSeq [Sexp]
  deriving (Show, Eq)

letter :: UnstagedGrammar CharTag Char
letter = charset $ range 'a' 'z'

word :: UnstagedGrammar CharTag [Char]
word = star letter

sexp :: UnstagedGrammar CharTag Sexp
sexp = fix $ \p -> Sym <$> letter <|> SSeq <$> paren (star p)

hEps :: UnstagedGrammar CharTag ()
hEps = eps ()

hParens :: UnstagedGrammar CharTag Char
hParens = paren (char 'c')

hAlt :: UnstagedGrammar CharTag Char
hAlt = char 'c' <|> char 'd'

hStarParen :: UnstagedGrammar CharTag [Char]
hStarParen = star $ paren $ char 'c'

hSexpChar :: UnstagedGrammar CharTag (Sexp, Char)
hSexpChar = (,) <$> sexp <*> letter

hMultiSexp :: UnstagedGrammar CharTag [Sexp]
hMultiSexp = star sexp

hBadFixpoint :: UnstagedGrammar CharTag Char
hBadFixpoint = fix (\p -> eps 'c' <|> p *> char 'c')

-- Regression test for left-recursive fix with bot on the right of Seq.
hBadFixBot :: UnstagedGrammar CharTag Char
hBadFixBot = fix (\p -> p *> bot)

hBadDisj :: UnstagedGrammar CharTag Char
hBadDisj = char 'c' <|> char 'c'

hBadSeqNullable :: UnstagedGrammar CharTag (Maybe Char, Maybe Char)
hBadSeqNullable = (,) <$> option (char 'a') <*> option (char 'a')

hBadStarNullable :: UnstagedGrammar CharTag Int
hBadStarNullable = countMany (option (char 'a'))

hDyck :: UnstagedGrammar CharTag Int
hDyck = fix $ \p -> eps 0 <|> (\a b -> a + b + 1) <$> paren p <*> p

data E
  = C Int
  | (:+:) E E
  deriving (Show, Eq)

infixl 9 :+:

hAddsR :: UnstagedGrammar CharTag E
hAddsR = chainr1 (C <$> digit) ((:+:) <$ char '+')

hAddsL :: UnstagedGrammar CharTag E
hAddsL = chainl1 (C <$> digit) ((:+:) <$ char '+')

-- | Mutually recursive grammar accepting alternating 'a'/'b' strings of even length,
-- returning the total character count.
hMutualEvenOdd :: UnstagedGrammar CharTag Int
hMutualEvenOdd = fst $ fix2 $ \evenP oddP ->
  ( eps 0 <|> ((+ 1) <$ char 'a' <*> oddP)
  , (+ 1) <$ char 'b' <*> evenP
  )

-- | Uses explicit sharing via 'share' (and 'some').
hSharedSome :: UnstagedGrammar CharTag String
hSharedSome = share (paren letter) some

-- | Zero-allocation FoldL-backed counter.
hCountLetters :: UnstagedGrammar CharTag Int
hCountLetters = countMany letter

-- | Strict left-fold summing digit values.
hSumDigits :: UnstagedGrammar CharTag Int
hSumDigits = manyFoldLU (+) 0 digit

-- ---------------------------------------------------------------------------
-- Staged ('Code Q') grammar examples exercising both operator styles
-- ---------------------------------------------------------------------------

stagedDyck :: StagedGrammar CharTag Int
stagedDyck = fix $ \p ->
  epsL 0
    <|> [||\x y -> x + y + 1||] <$$> (char '(' *>> p <<* char ')') <@@> p

stagedDyckMonoidal :: StagedGrammar CharTag Int
stagedDyckMonoidal = fix $ \p ->
  H.eps [||0||]
    <|> ((char '(' *>> p <<* char ')') >>> p) ==> [||\(x, y) -> x + y + 1||]

stagedBadFixpoint :: StagedGrammar CharTag Int
stagedBadFixpoint = fix $ \p ->
  epsL 0 <|> map2 [||\(x :: Int) (_ :: Char) -> x + 1||] p (char 'c')

stagedBadStar :: StagedGrammar CharTag Int
stagedBadStar = manyFoldL [||\(acc :: Int) _ -> acc + 1||] [||0||] (option (char 'a'))
