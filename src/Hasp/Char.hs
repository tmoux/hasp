module Hasp.Char (
  CharTag,
  char,
  range,
  digit,
  alpha,
  alphaNum,
  paren,
  space,
) where

import Hasp.Action (Action)
import Hasp.Combinators (between, charset)
import Hasp.Hoas (Hoas, UnstagedGrammar, tok)
import Hasp.Stream (Tag (..))

type CharTag = Tag Char

char :: Char -> Hoas arr CharTag Char
char c = tok (Tag c)

range :: Char -> Char -> [CharTag Char]
range lo hi = Tag <$> [lo .. hi]

digit :: UnstagedGrammar CharTag Int
digit = read . return <$> charset (range '0' '9')

alpha :: Hoas arr CharTag Char
alpha = charset $ range 'a' 'z' ++ range 'A' 'Z'

alphaNum :: Hoas arr CharTag Char
alphaNum = charset $ range 'a' 'z' ++ range 'A' 'Z' ++ range '0' '9'

paren :: (Action arr) => Hoas arr CharTag a -> Hoas arr CharTag a
paren = between (char '(') (char ')')

space :: Hoas arr CharTag Char
space = charset $ Tag <$> [' ', '\t', '\n', '\r', '\f', '\v']
