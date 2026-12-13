{
{-# OPTIONS_GHC -w #-}
{-# LANGUAGE BangPatterns #-}
module Baselines.AlexHappy.PromParser (
  promAlexHappy,
) where

import Baselines.AlexHappy.PromLexer (PromATok (..), lexProm)
import Data.ByteString (ByteString)
}

%name parsePromTokens
%tokentype { PromATok }
%error { parseError }

%token
  '{'   { PrmLC }
  '}'   { PrmRC }
  '='   { PrmEq }
  ','   { PrmComma }
  num   { PrmNum }
  str   { PrmStr }
  ident { PrmIdent }

%%

Samples :: { Int }
  :                { 0 }
  | Samples Sample { let !s = $1 + $2 in s }

Sample :: { Int }
  : ident OptLabels num OptNum { let !s = $2 + 1 in s }

OptLabels :: { Int }
  :                { 0 }
  | '{' '}'        { 0 }
  | '{' Labels '}' { $2 }

Labels :: { Int }
  : LabelPair            { 1 }
  | Labels ',' LabelPair { let !n = $1 + 1 in n }

LabelPair :: { () }
  : ident '=' str { () }

OptNum :: { () }
  :     { () }
  | num { () }

{
parseError :: [PromATok] -> a
parseError toks = error ("happy prom parse error near: " <> show (take 5 toks))

promAlexHappy :: ByteString -> Either String Int
promAlexHappy bs = Right $! parsePromTokens (lexProm bs)
}
