{
{-# OPTIONS_GHC -w #-}
{-# LANGUAGE BangPatterns #-}
module Baselines.AlexHappy.JsonParser (
  jsonAlexHappy,
) where

import Baselines.AlexHappy.JsonLexer (JsonATok (..), lexJson)
import Data.ByteString (ByteString)
}

%name parseJsonTokens
%tokentype { JsonATok }
%error { parseError }

%token
  '{'   { JTLC }
  '}'   { JTRC }
  '['   { JTLB }
  ']'   { JTRB }
  ':'   { JTColon }
  ','   { JTComma }
  bool  { JTBool }
  null  { JTNull }
  num   { JTNum }
  str   { JTStr }

%%

Stream :: { Int }
  :               { 0 }
  | Stream Val    { let !s = $1 + $2 in s }

Val :: { Int }
  : '{' '}'             { 1 }
  | '{' Members '}'     { let !s = $2 + 1 in s }
  | '[' ']'             { 0 }
  | '[' Elements ']'    { $2 }
  | str                 { 0 }
  | num                 { 0 }
  | bool                { 0 }
  | null                { 0 }

Members :: { Int }
  : Pair                { $1 }
  | Members ',' Pair    { let !s = $1 + $3 in s }

Pair :: { Int }
  : str ':' Val         { $3 }

Elements :: { Int }
  : Val                 { $1 }
  | Elements ',' Val    { let !s = $1 + $3 in s }

{
parseError :: [JsonATok] -> a
parseError toks = error ("happy json parse error near: " <> show (take 5 toks))

jsonAlexHappy :: ByteString -> Either String Int
jsonAlexHappy bs = Right $! parseJsonTokens (lexJson bs)
}
