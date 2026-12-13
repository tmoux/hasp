{
{-# OPTIONS_GHC -w #-}
{-# LANGUAGE BangPatterns #-}
module Baselines.AlexHappy.DyckParser (
  dyckAlexHappy,
) where

import Baselines.AlexHappy.DyckLexer (DyckATok (..), lexDyck)
import Data.ByteString (ByteString)
}

%name parseDyckTokens
%tokentype { DyckATok }
%error { parseError }

%token
  '(' { DkLP }
  ')' { DkRP }

%%

Dyck :: { Int }
  :                   { 0 }
  | Dyck '(' Dyck ')' { let !s = $1 + $3 + 1 in s }

{
parseError :: [DyckATok] -> a
parseError toks = error ("happy dyck parse error near: " <> show (take 5 toks))

dyckAlexHappy :: ByteString -> Either String Int
dyckAlexHappy bs = Right $! parseDyckTokens (lexDyck bs)
}
