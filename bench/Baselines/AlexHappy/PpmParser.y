{
{-# OPTIONS_GHC -w #-}
{-# LANGUAGE BangPatterns #-}
module Baselines.AlexHappy.PpmParser (
  ppmAlexHappy,
) where

import Baselines.AlexHappy.PpmLexer (PpmATok (..), lexPpm)
import Data.ByteString (ByteString)
import Grammars (PpmAcc (..))
}

%name parsePpmTokens
%tokentype { PpmATok }
%error { parseError }

%token
  magic { PpmAMagic }
  int   { PpmAInt $$ }

%%

Ppm :: { Bool }
  : magic int int int Pixels
    { case $5 of PpmAcc cnt maxSeen -> cnt == $2 * $3 * 3 && maxSeen <= $4 }

Pixels :: { PpmAcc }
  :            { PpmAcc 0 0 }
  | Pixels int { case $1 of PpmAcc c m -> let !c' = c + 1; !m' = max m $2 in PpmAcc c' m' }

{
parseError :: [PpmATok] -> a
parseError toks = error ("happy ppm parse error near: " <> show (take 5 toks))

ppmAlexHappy :: ByteString -> Either String Bool
ppmAlexHappy bs = Right $! parsePpmTokens (lexPpm bs)
}
