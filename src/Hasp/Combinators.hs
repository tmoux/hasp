module Hasp.Combinators (
  option,
  between,
  star,
  many,
  some,
  many1,
  sepBy1,
  sepBy,
  charset,
  choice,
  count,
  skipMany,
  skipSome,
  countMany,
  chainr1,
  chainrA,
  chainrC,
  chainr,
  chainl1,
  chainlA,
  chainlC,
  chainl,
) where

import Hasp.Action (Action (..), stagedConstRaw)
import Hasp.Hoas
import Language.Haskell.TH (Code, Q)
import Prelude hiding (seq)

option :: (Action arr) => Hoas arr t a -> Hoas arr t (Maybe a)
option p = mapA actJust p <|> epsA actNothing

between :: (Action arr) => Hoas arr t o -> Hoas arr t c -> Hoas arr t a -> Hoas arr t a
between open close p = open *>> p <<* close

star :: (Action arr) => Hoas arr t a -> Hoas arr t [a]
star p = fix $ \rest ->
  epsA actNil <|> mapA actCons (seq p rest)

many :: (Action arr) => Hoas arr t a -> Hoas arr t [a]
many = star

-- | One or more occurrences of @p@, sharing @p@ internally so it is not duplicated.
some :: (Action arr) => Hoas arr t a -> Hoas arr t [a]
some p = share p $ \p' -> mapA actCons (seq p' (star p'))

many1 :: (Action arr) => Hoas arr t a -> Hoas arr t [a]
many1 = some

sepBy1 :: (Action arr) => Hoas arr t a -> Hoas arr t sep -> Hoas arr t [a]
sepBy1 p sep = share p $ \p' -> mapA actCons (seq p' (star (sep *>> p')))

sepBy :: (Action arr) => Hoas arr t a -> Hoas arr t sep -> Hoas arr t [a]
sepBy p sep = epsA actNil <|> sepBy1 p sep

charset :: [t a] -> Hoas arr t a
charset = choice . fmap tok

choice :: [Hoas arr t a] -> Hoas arr t a
choice = foldr alt bot

count :: (Action arr) => Int -> Hoas arr t a -> Hoas arr t [a]
count n p
  | n <= 0 = epsA actNil
  | n == 1 = mapA (actComp actCons (actPair actId (actConst actNil))) p
  | otherwise = share p $ \p' -> go n p'
 where
  go k q
    | k <= 0 = epsA actNil
    | otherwise = mapA actCons (seq q (go (k - 1) q))

-- | Zero or more occurrences, discarding results in O(1) stack & heap.
skipMany :: (Action arr) => Hoas arr t a -> Hoas arr t ()
skipMany = foldLA actIgnore actId

-- | One or more occurrences, discarding results in O(1) stack & heap.
skipSome :: (Action arr) => Hoas arr t a -> Hoas arr t ()
skipSome p = share p $ \p' -> foldL1A actIgnore (mapA actUnit p') p'

-- | Count zero or more occurrences in an O(1)-stack strict accumulator loop.
countMany :: (Action arr) => Hoas arr t a -> Hoas arr t Int
countMany = foldLA actCountStep actZero

chainr1 :: (Action arr) => Hoas arr t a -> Hoas arr t (a -> a -> a) -> Hoas arr t a
chainr1 a op = fix $ \p ->
  let rest = option (mapA actUncurryAp (seq (mapA actFlip op) p))
   in mapA actMaybeAp (seq a rest)

chainrA :: (Action arr) => Hoas arr t a -> Hoas arr t (a -> a -> a) -> arr () a -> Hoas arr t a
chainrA a op def = chainr1 a op <|> epsA def

chainrC :: StagedGrammar t a -> StagedGrammar t (a -> a -> a) -> Code Q a -> StagedGrammar t a
chainrC a op def = chainrA a op (stagedConstRaw def)

chainr :: UnstagedGrammar t a -> UnstagedGrammar t (a -> a -> a) -> a -> UnstagedGrammar t a
chainr a op def = chainrA a op (const def)

-- | Left-associative infix chain compiled via 'FoldL1' (O(1) stack, no intermediate list).
chainl1 :: (Action arr) => Hoas arr t a -> Hoas arr t (a -> a -> a) -> Hoas arr t a
chainl1 a op = share a $ \a' -> foldL1A actChainLStep a' (seq op a')

chainlA :: (Action arr) => Hoas arr t a -> Hoas arr t (a -> a -> a) -> arr () a -> Hoas arr t a
chainlA a op def = chainl1 a op <|> epsA def

chainlC :: StagedGrammar t a -> StagedGrammar t (a -> a -> a) -> Code Q a -> StagedGrammar t a
chainlC a op def = chainlA a op (stagedConstRaw def)

chainl :: UnstagedGrammar t a -> UnstagedGrammar t (a -> a -> a) -> a -> UnstagedGrammar t a
chainl a op def = chainlA a op (const def)
