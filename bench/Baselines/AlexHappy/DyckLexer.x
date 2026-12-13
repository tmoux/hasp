{
{-# OPTIONS_GHC -w #-}
module Baselines.AlexHappy.DyckLexer (
  DyckATok (..),
  lexDyck,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
}

%wrapper "basic-bytestring"

tokens :-
  "("  { \_ -> DkLP }
  ")"  { \_ -> DkRP }

{
data DyckATok
  = DkLP
  | DkRP
  deriving (Eq, Show)

lexDyck :: ByteString -> [DyckATok]
lexDyck = alexScanTokens . BL.fromStrict
}
