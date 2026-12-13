{
{-# OPTIONS_GHC -w #-}
module Baselines.AlexHappy.CsvLexer (
  CsvATok (..),
  lexCsv,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
}

%wrapper "basic-bytestring"

$plain = [^ \, \" \r \n]

tokens :-
  \r \n                        { \_ -> CsvACRLF }
  ","                          { \_ -> CsvAComma }
  \" ([^ \"] | \" \")* \"      { \_ -> CsvAField }
  $plain+                      { \_ -> CsvAField }

{
data CsvATok
  = CsvACRLF
  | CsvAComma
  | CsvAField
  deriving (Eq, Show)

lexCsv :: ByteString -> [CsvATok]
lexCsv = alexScanTokens . BL.fromStrict
}
