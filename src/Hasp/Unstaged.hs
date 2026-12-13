module Hasp.Unstaged (
  -- * Grammar types
  UnstagedGrammar,
  Hoas,

  -- * Core combinators
  eps,
  tok,
  bot,
  seq,
  (>>>),
  alt,
  (<|>),
  fix,
  fix2,
  fix3,
  share,
  label,
  (<?>),
  manyFoldLU,
  someFoldLU,
  sepBy1FoldLU,
  sepByFoldLU,

  -- * Typechecking & execution
  typecheckHoas,
  makeParser,
  makeParserEither,
  Parser (..),
  parse,

  -- * Re-exported combinators
  module Hasp.Combinators,
) where

import Control.Monad.Except (runExcept)
import Hasp.Combinators
import Hasp.Hoas (
  Hoas,
  UnstagedGrammar,
  alt,
  bot,
  epsU,
  fix,
  fix2,
  fix3,
  foldL1A,
  foldLA,
  label,
  seq,
  share,
  toTerm,
  tok,
  (*>>),
  (<?>),
  (<|>),
  (>>>),
 )
import Hasp.Parser (Parser (..), parse, toParser)
import Hasp.Stream (Stream)
import Hasp.Token (GCompare, GShow, Some)
import Hasp.Typecheck (TypeError, prettyTypeError, typecheck)
import Hasp.Types (Tp)
import Prelude hiding (seq)

eps :: a -> UnstagedGrammar t a
eps = epsU

manyFoldLU :: (acc -> a -> acc) -> acc -> UnstagedGrammar t a -> UnstagedGrammar t acc
manyFoldLU f z = foldLA (uncurry f) (const z)

someFoldLU :: (acc -> a -> acc) -> acc -> UnstagedGrammar t a -> UnstagedGrammar t acc
someFoldLU f z p = share p $ \p' -> foldL1A (uncurry f) (f z <$> p') p'

sepBy1FoldLU ::
  (acc -> a -> acc) ->
  acc ->
  UnstagedGrammar t a ->
  UnstagedGrammar t sep ->
  UnstagedGrammar t acc
sepBy1FoldLU f z p sep = share p $ \p' -> foldL1A (uncurry f) (f z <$> p') (sep *>> p')

sepByFoldLU ::
  (acc -> a -> acc) ->
  acc ->
  UnstagedGrammar t a ->
  UnstagedGrammar t sep ->
  UnstagedGrammar t acc
sepByFoldLU f z p sep = eps z <|> sepBy1FoldLU f z p sep

typecheckHoas :: (GShow t, GCompare t) => UnstagedGrammar t a -> Either TypeError (Tp (Some t))
typecheckHoas g = runExcept (snd <$> typecheck (toTerm g))

makeParserEither ::
  (Stream s t, GShow t, GCompare t) =>
  UnstagedGrammar t a ->
  Either TypeError (Parser s a)
makeParserEither p = runExcept (toParser <$> typecheck (toTerm p))

makeParser ::
  (Stream s t, GShow t, GCompare t) =>
  UnstagedGrammar t a ->
  Parser s a
makeParser p = case makeParserEither p of
  Left err -> error (prettyTypeError err)
  Right parser -> parser
