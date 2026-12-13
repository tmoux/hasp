{
{-# OPTIONS_GHC -w #-}
module Baselines.AlexHappy.PgnLexer (
  PgnATok (..),
  lexPgn,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
}

%wrapper "basic-bytestring"

$ws = [\ \t\n\r]
$alpha = [a-zA-Z]
$digit = [0-9]
$symrest = [a-zA-Z0-9\-\+\#\=\!\?]

tokens :-
  $ws+                             ;
  "["                              { \_ -> PgnLB }
  "]"                              { \_ -> PgnRB }
  "1-0"                            { \_ -> PgnW }
  "0-1"                            { \_ -> PgnB }
  "1/2-1/2"                        { \_ -> PgnD }
  "*"                              { \_ -> PgnU }
  $digit+ \.                       { \_ -> PgnMoveNum }
  \" ([^ \" \\] | \\ .)* \"        { \_ -> PgnStr }
  $alpha $symrest*                 { \_ -> PgnSym }

{
data PgnATok
  = PgnLB
  | PgnRB
  | PgnW
  | PgnB
  | PgnD
  | PgnU
  | PgnMoveNum
  | PgnStr
  | PgnSym
  deriving (Eq, Show)

lexPgn :: ByteString -> [PgnATok]
lexPgn = alexScanTokens . BL.fromStrict
}
