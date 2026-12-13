{
{-# OPTIONS_GHC -w #-}
module Baselines.AlexHappy.PromLexer (
  PromATok (..),
  lexProm,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
}

%wrapper "basic-bytestring"

$ws = [\ \t\r\n]
$digit = [0-9]
$idstart = [a-zA-Z\_\:]
$idrest = [a-zA-Z0-9\_\:]

tokens :-
  $ws+                                                             ;
  \# [^\r\n]*                                                      ;
  "{"                                                              { \_ -> PrmLC }
  "}"                                                              { \_ -> PrmRC }
  "="                                                              { \_ -> PrmEq }
  ","                                                              { \_ -> PrmComma }
  \-? $digit+ (\. $digit+)? ([eE] [\+\-]? $digit+)?                { \_ -> PrmNum }
  \" ([^ \" \\ \n] | \\ [\" \\ n])* \"                             { \_ -> PrmStr }
  $idstart $idrest*                                                { \_ -> PrmIdent }

{
data PromATok
  = PrmLC
  | PrmRC
  | PrmEq
  | PrmComma
  | PrmNum
  | PrmStr
  | PrmIdent
  deriving (Eq, Show)

lexProm :: ByteString -> [PromATok]
lexProm = alexScanTokens . BL.fromStrict
}
