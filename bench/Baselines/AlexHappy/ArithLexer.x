{
{-# OPTIONS_GHC -w #-}
{-# LANGUAGE BangPatterns #-}
module Baselines.AlexHappy.ArithLexer (
  ArithATok (..),
  lexArith,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
}

%wrapper "basic-bytestring"

$ws = [\ \t\n\r\v\f]
$digit = [0-9]
$lower = [a-z]
$alnum = [a-zA-Z0-9]

tokens :-
  $ws+              ;
  "let"             { \_ -> ArLet }
  "in"              { \_ -> ArIn }
  "if"              { \_ -> ArIf }
  "then"            { \_ -> ArThen }
  "else"            { \_ -> ArElse }
  $digit+           { \s -> ArInt (parseBLInt s) }
  $lower $alnum*    { \s -> ArVar (BL.toStrict s) }
  "+"               { \_ -> ArPlus }
  "-"               { \_ -> ArMinus }
  "*"               { \_ -> ArMul }
  "="               { \_ -> ArEq }
  "("               { \_ -> ArLP }
  ")"               { \_ -> ArRP }

{
data ArithATok
  = ArLet
  | ArIn
  | ArIf
  | ArThen
  | ArElse
  | ArInt !Int
  | ArVar !ByteString
  | ArPlus
  | ArMinus
  | ArMul
  | ArEq
  | ArLP
  | ArRP
  deriving (Eq, Show)

parseBLInt :: BL.ByteString -> Int
parseBLInt = BL.foldl' (\ !acc w -> acc * 10 + fromIntegral w - 48) 0

lexArith :: ByteString -> [ArithATok]
lexArith = alexScanTokens . BL.fromStrict
}
