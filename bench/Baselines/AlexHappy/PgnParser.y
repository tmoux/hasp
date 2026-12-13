{
{-# OPTIONS_GHC -w #-}
{-# LANGUAGE BangPatterns #-}
module Baselines.AlexHappy.PgnParser (
  pgnAlexHappy,
) where

import Baselines.AlexHappy.PgnLexer (PgnATok (..), lexPgn)
import Data.ByteString (ByteString)
import Grammars (PgnTally (..), addPgn)
}

%name parsePgnTokens
%tokentype { PgnATok }
%error { parseError }

%token
  '['     { PgnLB }
  ']'     { PgnRB }
  resW    { PgnW }
  resB    { PgnB }
  resD    { PgnD }
  resU    { PgnU }
  movenum { PgnMoveNum }
  str     { PgnStr }
  sym     { PgnSym }

%%

Games :: { PgnTally }
  :            { PgnTally 0 0 0 0 }
  | Games Game { let !t = addPgn $1 $2 in t }

Game :: { PgnTally }
  : Tags Moves Result { $3 }

Tags :: { () }
  : Tag      { () }
  | Tags Tag { () }

Tag :: { () }
  : '[' sym str ']' { () }

Moves :: { () }
  :            { () }
  | Moves Move { () }

Move :: { () }
  : movenum sym     { () }
  | movenum sym sym { () }

Result :: { PgnTally }
  : resW { PgnTally 1 0 0 0 }
  | resB { PgnTally 0 1 0 0 }
  | resD { PgnTally 0 0 1 0 }
  | resU { PgnTally 0 0 0 1 }

{
parseError :: [PgnATok] -> a
parseError toks = error ("happy pgn parse error near: " <> show (take 5 toks))

pgnAlexHappy :: ByteString -> Either String PgnTally
pgnAlexHappy bs = Right $! parsePgnTokens (lexPgn bs)
}
