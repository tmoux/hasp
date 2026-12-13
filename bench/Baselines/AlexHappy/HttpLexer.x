{
{-# OPTIONS_GHC -w #-}
module Baselines.AlexHappy.HttpLexer (
  HttpATok (..),
  lexHttp,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
}

%wrapper "basic-bytestring"

$alpha = [a-zA-Z]
$hdrchar = [a-zA-Z0-9\-]

tokens :-
  \r \n                                                    { \_ -> HttpACRLF }
  "HTTP/1." [01] \r \n                                     { \_ -> HttpAVersion }
  ("GET" | "POST" | "PUT" | "DELETE" | "HEAD" | "PATCH" | "OPTIONS") \   { \_ -> HttpAMethod }
  \/ [^\ \r\n]* \                                          { \_ -> HttpATarget }
  $alpha $hdrchar* ":"                                     { \_ -> HttpAHdrName }
  [\ \t]+ [^\r\n]* \r \n                                   { \_ -> HttpAHdrVal }

{
data HttpATok
  = HttpACRLF
  | HttpAVersion
  | HttpAMethod
  | HttpATarget
  | HttpAHdrName
  | HttpAHdrVal
  deriving (Eq, Show)

lexHttp :: ByteString -> [HttpATok]
lexHttp = alexScanTokens . BL.fromStrict
}
