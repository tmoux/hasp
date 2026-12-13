{
{-# OPTIONS_GHC -w #-}
module Baselines.AlexHappy.SexpLexer (
  SexpATok (..),
  lexSexp,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
}

%wrapper "basic-bytestring"

$ws = [\ \t\n\r]
$alpha = [a-zA-Z]
$alnum = [a-zA-Z0-9]

tokens :-
  $ws+              ;
  "("               { \_ -> SxLP }
  ")"               { \_ -> SxRP }
  $alpha $alnum*    { \_ -> SxAtom }

{
data SexpATok
  = SxLP
  | SxRP
  | SxAtom
  deriving (Eq, Show)

lexSexp :: ByteString -> [SexpATok]
lexSexp = alexScanTokens . BL.fromStrict
}
