{
{-# OPTIONS_GHC -w #-}
module Baselines.AlexHappy.JsonLexer (
  JsonATok (..),
  lexJson,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
}

%wrapper "basic-bytestring"

$ws = [\ \t\n\r]
$digit = [0-9]
$nonzero = [1-9]
$hex = [0-9a-fA-F]
$strchar = [^ \" \\]

tokens :-
  $ws+       ;
  "{"        { \_ -> JTLC }
  "}"        { \_ -> JTRC }
  "["        { \_ -> JTLB }
  "]"        { \_ -> JTRB }
  ":"        { \_ -> JTColon }
  ","        { \_ -> JTComma }
  "true"     { \_ -> JTBool }
  "false"    { \_ -> JTBool }
  "null"     { \_ -> JTNull }
  \-? (0 | $nonzero $digit*) (\. $digit+)? ([eE] [\+\-]? $digit+)?  { \_ -> JTNum }
  \" ($strchar | \\ ([\" \\ \/ b f n r t] | u $hex $hex $hex $hex))* \"  { \_ -> JTStr }

{
data JsonATok
  = JTLC
  | JTRC
  | JTLB
  | JTRB
  | JTColon
  | JTComma
  | JTBool
  | JTNull
  | JTNum
  | JTStr
  deriving (Eq, Show)

lexJson :: ByteString -> [JsonATok]
lexJson = alexScanTokens . BL.fromStrict
}
