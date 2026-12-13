module Hasp.Parser (
  Parser (..),
  parse,
  eps,
  seq,
  chr,
  bot,
  alt,
  toParser',
  toParser,
) where

import Control.Monad (ap, (>=>))
import qualified Data.Set as S
import Hasp.Ctx (HList (..), happend, hlookup)
import Hasp.Grammar (Grammar, Grammar' (..), RecBinds (..))
import Hasp.Stream (Stream (..), Token (..), getTag)
import Hasp.Token (GCompare, GEq (..), Some, withSome, (:~:) (..))
import Hasp.Types (Tp (..))
import Prelude hiding (null, seq)

newtype Parser s a = P {unP :: s -> Maybe (a, s)}
  deriving (Functor)

parse :: Parser s a -> s -> Maybe (a, s)
parse = unP

instance Applicative (Parser s) where
  pure a = P (\s -> pure (a, s))
  (<*>) = ap

instance Monad (Parser s) where
  (P p) >>= f = P (p >=> (\(v, s') -> unP (f v) s'))

eps :: a -> Parser s a
eps = pure

seq :: Parser s a -> Parser s b -> Parser s (a, b)
seq p1 p2 = (,) <$> p1 <*> p2

chr :: (GEq t, Stream s t) => t a -> Parser s a
chr c =
  P
    ( \s ->
        case uncons s of
          Just (someTok, rest) -> withSome someTok $ \(Token t a) -> case c `geq` t of
            Just Refl -> Just (a, rest)
            Nothing -> Nothing
          Nothing -> Nothing
    )

bot :: Parser s a
bot = P (const Nothing)

alt :: (Stream s t, GCompare t) => Tp (Some t) -> Parser s a -> Tp (Some t) -> Parser s a -> Parser s a
alt t1 p1 t2 p2 =
  P
    ( \s ->
        let r1 = unP p1 s
            r2 = unP p2 s
         in case uncons s of
              Nothing | t1.null -> r1
              Nothing | t2.null -> r2
              Nothing -> Nothing
              Just (c, _)
                | S.member (getTag c) t1.first -> r1
                | S.member (getTag c) t2.first -> r2
                | t1.null -> r1
                | t2.null -> r2
                | otherwise -> Nothing
    )

toParsersRec ::
  (Stream s t, GCompare t) =>
  RecBinds fullCtx (->) t (Tp (Some t)) recs ->
  HList (Parser s) fullCtx ->
  HList (Parser s) recs
toParsersRec RNil _ = HNil
toParsersRec (RCons g rest) fullEnv =
  HCons (toParser' g fullEnv) (toParsersRec rest fullEnv)

toParser' ::
  (Stream s t, GCompare t) =>
  Grammar ctx (->) t a (Tp (Some t)) ->
  HList (Parser s) ctx ->
  Parser s a
toParser' (gr, _) env = case gr of
  Eps v -> eps (v ())
  Seq g1 g2 -> seq (toParser' g1 env) (toParser' g2 env)
  Tok c -> chr c
  Bot -> bot
  Alt g1 g2 -> alt (snd g1) (toParser' g1 env) (snd g2) (toParser' g2 env)
  Map f x -> f <$> toParser' x env
  FixRec binds idx -> hlookup idx ps
   where
    ps = toParsersRec binds (happend ps env)
  Let g body -> toParser' body (HCons (toParser' g env) env)
  FoldL step initVal body ->
    let pBody = toParser' body env
        tBody = snd body
        go !acc s = case uncons s of
          Nothing -> Just (acc, s)
          Just (c, _)
            | S.member (getTag c) tBody.first ->
                case unP pBody s of
                  Nothing -> Nothing
                  Just (x, s') -> go (step (acc, x)) s'
            | otherwise -> Just (acc, s)
     in P (go (initVal ()))
  FoldL1 step seed body ->
    let pSeed = toParser' seed env
        pBody = toParser' body env
        tBody = snd body
        go !acc s = case uncons s of
          Nothing -> Just (acc, s)
          Just (c, _)
            | S.member (getTag c) tBody.first ->
                case unP pBody s of
                  Nothing -> Nothing
                  Just (x, s') -> go (step (acc, x)) s'
            | otherwise -> Just (acc, s)
     in P
          ( \s -> case unP pSeed s of
              Nothing -> Nothing
              Just (acc0, s1) -> go acc0 s1
          )
  Label _ g -> toParser' g env
  Var v -> hlookup v env

toParser :: (Stream s t, GCompare t) => Grammar '[] (->) t a (Tp (Some t)) -> Parser s a
toParser g = toParser' g HNil
