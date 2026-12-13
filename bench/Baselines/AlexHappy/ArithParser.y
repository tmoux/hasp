{
{-# OPTIONS_GHC -w #-}
{-# LANGUAGE BangPatterns #-}
module Baselines.AlexHappy.ArithParser (
  arithAlexHappy,
) where

import Baselines.AlexHappy.ArithLexer (ArithATok (..), lexArith)
import Data.ByteString (ByteString)
import Grammars (ArithEnv, lookupVar)
}

%name parseArithTokens
%tokentype { ArithATok }
%error { parseError }

%token
  let  { ArLet }
  in   { ArIn }
  if   { ArIf }
  then { ArThen }
  else { ArElse }
  int  { ArInt $$ }
  var  { ArVar $$ }
  '+'  { ArPlus }
  '-'  { ArMinus }
  '*'  { ArMul }
  '='  { ArEq }
  '('  { ArLP }
  ')'  { ArRP }

%%

Root :: { Int }
  : Expr { $1 [] }

Expr :: { ArithEnv -> Int }
  : if Expr then Expr else Expr { \env -> if $2 env /= 0 then $4 env else $6 env }
  | let var '=' Expr in Expr    { \env -> let !val = $4 env in $6 (($2, val) : env) }
  | Cmp                         { $1 }

Cmp :: { ArithEnv -> Int }
  : Add         { $1 }
  | Cmp '=' Add { \env -> if $1 env == $3 env then 1 else 0 }

Add :: { ArithEnv -> Int }
  : Mul         { $1 }
  | Add '+' Mul { \env -> $1 env + $3 env }
  | Add '-' Mul { \env -> $1 env - $3 env }

Mul :: { ArithEnv -> Int }
  : Atom         { $1 }
  | Mul '*' Atom { \env -> $1 env * $3 env }

Atom :: { ArithEnv -> Int }
  : int          { \_ -> $1 }
  | var          { \env -> lookupVar $1 env }
  | '(' Expr ')' { $2 }

{
parseError :: [ArithATok] -> a
parseError toks = error ("happy arith parse error near: " <> show (take 5 toks))

arithAlexHappy :: ByteString -> Either String Int
arithAlexHappy bs = Right $! parseArithTokens (lexArith bs)
}
