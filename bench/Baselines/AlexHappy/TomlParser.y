{
{-# OPTIONS_GHC -w #-}
{-# LANGUAGE BangPatterns #-}
module Baselines.AlexHappy.TomlParser (
  tomlAlexHappy,
) where

import Baselines.AlexHappy.TomlLexer (TomlATok (..), lexToml)
import Data.ByteString (ByteString)
}

%name parseTomlTokens
%tokentype { TomlATok }
%error { parseError }

%token
  '['   { TmlLB }
  ']'   { TmlRB }
  '='   { TmlEq }
  ','   { TmlComma }
  '.'   { TmlDot }
  bool  { TmlBool }
  int   { TmlInt }
  str   { TmlStr }
  ident { TmlIdent }

%%

Doc :: { Int }
  :          { 0 }
  | Doc Item { let !s = $1 + $2 in s }

Item :: { Int }
  : '[' KeyPath ']' { 0 }
  | ident '=' Val   { 1 }

KeyPath :: { () }
  : ident             { () }
  | KeyPath '.' ident { () }

Val :: { () }
  : str            { () }
  | int            { () }
  | bool           { () }
  | '[' ']'        { () }
  | '[' ArrElems ']' { () }

ArrElems :: { () }
  : Val              { () }
  | ArrElems ',' Val { () }

{
parseError :: [TomlATok] -> a
parseError toks = error ("happy toml parse error near: " <> show (take 5 toks))

tomlAlexHappy :: ByteString -> Either String Int
tomlAlexHappy bs = Right $! parseTomlTokens (lexToml bs)
}
