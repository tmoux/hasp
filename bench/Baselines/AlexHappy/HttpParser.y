{
{-# OPTIONS_GHC -w #-}
{-# LANGUAGE BangPatterns #-}
module Baselines.AlexHappy.HttpParser (
  httpAlexHappy,
) where

import Baselines.AlexHappy.HttpLexer (HttpATok (..), lexHttp)
import Data.ByteString (ByteString)
}

%name parseHttpTokens
%tokentype { HttpATok }
%error { parseError }

%token
  crlf    { HttpACRLF }
  version { HttpAVersion }
  method  { HttpAMethod }
  target  { HttpATarget }
  hname   { HttpAHdrName }
  hval    { HttpAHdrVal }

%%

Reqs :: { Int }
  :          { 0 }
  | Reqs Req { let !s = $1 + $2 in s }

Req :: { Int }
  : method target version Headers crlf { $4 }

Headers :: { Int }
  :                    { 0 }
  | Headers hname hval { let !n = $1 + 1 in n }

{
parseError :: [HttpATok] -> a
parseError toks = error ("happy http parse error near: " <> show (take 5 toks))

httpAlexHappy :: ByteString -> Either String Int
httpAlexHappy bs = Right $! parseHttpTokens (lexHttp bs)
}
