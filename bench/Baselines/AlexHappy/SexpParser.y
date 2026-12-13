{
{-# OPTIONS_GHC -w #-}
{-# LANGUAGE BangPatterns #-}
module Baselines.AlexHappy.SexpParser (
  sexpAlexHappy,
) where

import Baselines.AlexHappy.SexpLexer (SexpATok (..), lexSexp)
import Data.ByteString (ByteString)
}

%name parseSexpTokens
%tokentype { SexpATok }
%error { parseError }

%token
  '('  { SxLP }
  ')'  { SxRP }
  atom { SxAtom }

%%

Sexp :: { Int }
  : '(' SexpList ')' { $2 }
  | atom             { 1 }

SexpList :: { Int }
  :                  { 0 }
  | SexpList Sexp    { let !s = $1 + $2 in s }

{
parseError :: [SexpATok] -> a
parseError toks = error ("happy sexp parse error near: " <> show (take 5 toks))

sexpAlexHappy :: ByteString -> Either String Int
sexpAlexHappy bs = Right $! parseSexpTokens (lexSexp bs)
}
