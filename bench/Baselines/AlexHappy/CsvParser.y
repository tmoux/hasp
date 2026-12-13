{
{-# OPTIONS_GHC -w #-}
{-# LANGUAGE BangPatterns #-}
module Baselines.AlexHappy.CsvParser (
  csvAlexHappy,
) where

import Baselines.AlexHappy.CsvLexer (CsvATok (..), lexCsv)
import Data.ByteString (ByteString)
import Grammars (CsvAcc (..))
}

%name parseCsvTokens
%tokentype { CsvATok }
%error { parseError }

%token
  crlf  { CsvACRLF }
  ','   { CsvAComma }
  field { CsvAField }

%%

File :: { Int }
  : Rows { case $1 of CsvAcc rows _ ok -> if ok then rows else -1 }

Rows :: { CsvAcc }
  :          { CsvAcc 0 0 True }
  | Rows Row { case $1 of
                 CsvAcc rows cols ok ->
                   if rows == 0
                     then CsvAcc 1 $2 True
                     else let !r' = rows + 1; !ok' = ok && $2 == cols in CsvAcc r' cols ok' }

Row :: { Int }
  : Fields crlf { $1 }

Fields :: { Int }
  : field            { 1 }
  | Fields ',' field { let !n = $1 + 1 in n }

{
parseError :: [CsvATok] -> a
parseError toks = error ("happy csv parse error near: " <> show (take 5 toks))

csvAlexHappy :: ByteString -> Either String Int
csvAlexHappy bs = Right $! parseCsvTokens (lexCsv bs)
}
