{
{-# OPTIONS_GHC -w #-}
module Baselines.AlexHappy.TomlLexer (
  TomlATok (..),
  lexToml,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
}

%wrapper "basic-bytestring"

$ws = [\ \t\r\n]
$digit = [0-9]
$idstart = [a-zA-Z\_]
$idrest = [a-zA-Z0-9\_\-]

tokens :-
  $ws+                                          ;
  \# [^\r\n]*                                   ;
  "["                                           { \_ -> TmlLB }
  "]"                                           { \_ -> TmlRB }
  "="                                           { \_ -> TmlEq }
  ","                                           { \_ -> TmlComma }
  "."                                           { \_ -> TmlDot }
  "true"                                        { \_ -> TmlBool }
  "false"                                       { \_ -> TmlBool }
  \-? $digit+                                   { \_ -> TmlInt }
  \" ([^ \" \\ \r \n] | \\ [\" \\ b f n r t])* \" { \_ -> TmlStr }
  $idstart $idrest*                             { \_ -> TmlIdent }

{
data TomlATok
  = TmlLB
  | TmlRB
  | TmlEq
  | TmlComma
  | TmlDot
  | TmlBool
  | TmlInt
  | TmlStr
  | TmlIdent
  deriving (Eq, Show)

lexToml :: ByteString -> [TomlATok]
lexToml = alexScanTokens . BL.fromStrict
}
