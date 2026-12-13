{
{-# OPTIONS_GHC -w #-}
{-# LANGUAGE BangPatterns #-}
module Baselines.AlexHappy.PpmLexer (
  PpmATok (..),
  lexPpm,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
}

%wrapper "basic-bytestring"

$ws = [\ \t\n\r]
$digit = [0-9]

tokens :-
  $ws+              ;
  \# [^\n\r]*       ;
  "P3"              { \_ -> PpmAMagic }
  $digit+           { \s -> PpmAInt (parseBLInt s) }

{
data PpmATok
  = PpmAMagic
  | PpmAInt !Int
  deriving (Eq, Show)

parseBLInt :: BL.ByteString -> Int
parseBLInt = BL.foldl' (\ !acc w -> acc * 10 + fromIntegral w - 48) 0

lexPpm :: ByteString -> [PpmATok]
lexPpm = alexScanTokens . BL.fromStrict
}
