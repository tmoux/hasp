module Hasp.Examples.Dyck (
  dyck,
  countParens,
) where

import Hasp.Char
import Hasp.Stream
import Hasp.Unstaged

dyck :: UnstagedGrammar CharTag Int
dyck = fix $ \p -> eps 0 <|> (\x y -> x + y + 1) <$> between (char '(') (char ')') p <*> p

countParens :: (Stream s CharTag) => s -> Maybe Int
countParens s = fst <$> parse (makeParser dyck) s
