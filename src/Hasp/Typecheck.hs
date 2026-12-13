module Hasp.Typecheck (
  TypeError (..),
  prettyTypeError,
  TCMonad,
  runTC,
  makeAllGuarded,
  typeof,
  typecheck,
) where

import Control.Monad (unless)
import Control.Monad.Except (Except, runExcept, throwError)
import qualified Data.Bifunctor as Bifunctor
import Data.Functor.Const (Const (..))
import Data.List (intercalate)
import qualified Data.Set as S
import Hasp.Ctx (HList (..), hEqConst, hFindIndexConst, happend, hlookup, hmap, indexToInt)
import Hasp.Grammar (Grammar, Grammar' (..), RecBinds (..))
import Hasp.Token (GCompare, GShow, Some, mkSome, showToken)
import Hasp.Types (
  Tp (..),
  apart,
  fixpointBy,
  makeGuarded,
  mapTp,
  separable,
  tBot,
  tChar,
  tConcat,
  tDisj,
  tEps,
  tMin,
  tStar,
 )
import Prelude hiding (null)

-- | Structured compile-time / static grammar typing error.
data TypeError
  = -- | @NotSeparable leftTp rightTp leftNullable (flast(left) ∩ first(right))@
    NotSeparable !(Tp String) !(Tp String) !Bool !(S.Set String)
  | -- | @NotApart leftTp rightTp bothNullable (first(left) ∩ first(right))@
    NotApart !(Tp String) !(Tp String) !Bool !(S.Set String)
  | -- | @UnguardedFix binderIndex inferredTp@
    UnguardedFix !Int !(Tp String)
  | -- | @InvalidStar bodyTp bodyNullable (flast(body) ∩ first(body))@
    InvalidStar !(Tp String) !Bool !(S.Set String)
  deriving (Show, Eq)

prettyTypeError :: TypeError -> String
prettyTypeError = \case
  NotSeparable _ _ leftNullable overlap ->
    "Sequential ambiguity in concatenation: "
      <> intercalate
        "; "
        ( [ "left-hand side is nullable (can match empty string)"
          | leftNullable
          ]
            <> [ "tokens "
                  <> showTokList overlap
                  <> " can both follow the left-hand side (FLast) and start the right-hand side (First)"
               | not (S.null overlap)
               ]
        )
  NotApart _ _ bothNullable overlap ->
    "Disjunctive ambiguity in alternation: "
      <> intercalate
        "; "
        ( [ "both branches are nullable"
          | bothNullable
          ]
            <> [ "branches share starting tokens (First): " <> showTokList overlap
               | not (S.null overlap)
               ]
        )
  UnguardedFix fixIdx _ ->
    "Left recursion / unguarded fixed point (binder #"
      <> show fixIdx
      <> "): recursive variable must appear after consuming at least one token"
  InvalidStar _ bodyNullable overlap ->
    "Invalid Kleene star / FoldL: "
      <> intercalate
        "; "
        ( [ "body is nullable (would loop infinitely on empty input)"
          | bodyNullable
          ]
            <> [ "tokens "
                  <> showTokList overlap
                  <> " can both follow the body (FLast) and start the next iteration (First)"
               | not (S.null overlap)
               ]
        )
 where
  showTokList s = "[" <> intercalate ", " (S.toList s) <> "]"

type TCMonad = Except TypeError

runTC :: TCMonad a -> Either TypeError a
runTC = runExcept

makeAllGuarded :: HList (Const (Tp t)) ctx -> HList (Const (Tp t)) ctx
makeAllGuarded = hmap (Bifunctor.first makeGuarded)

checkSeparable :: (GShow t, GCompare t) => Tp (Some t) -> Tp (Some t) -> TCMonad ()
checkSeparable ta tb =
  unless (separable ta tb) $
    throwError $
      NotSeparable
        (mapTp showToken ta)
        (mapTp showToken tb)
        ta.null
        (S.map showToken (S.intersection ta.flast tb.first))

checkApart :: (GShow t, GCompare t) => Tp (Some t) -> Tp (Some t) -> TCMonad ()
checkApart ta tb =
  unless (apart ta tb) $
    throwError $
      NotApart
        (mapTp showToken ta)
        (mapTp showToken tb)
        (ta.null && tb.null)
        (S.map showToken (S.intersection ta.first tb.first))

checkStar :: (GShow t, GCompare t) => Tp (Some t) -> TCMonad ()
checkStar tb =
  unless (separable tb tb) $
    throwError $
      InvalidStar
        (mapTp showToken tb)
        tb.null
        (S.map showToken (S.intersection tb.flast tb.first))

initRecTypes :: RecBinds fullCtx arr t d recs -> HList (Const (Tp tok)) recs
initRecTypes RNil = HNil
initRecTypes (RCons _ rest) = HCons (Const tMin) (initRecTypes rest)

typeofRec ::
  (GShow t, GCompare t) =>
  HList (Const (Tp (Some t))) fullCtx ->
  RecBinds fullCtx arr t d recs ->
  TCMonad (RecBinds fullCtx arr t (Tp (Some t)) recs, HList (Const (Tp (Some t))) recs)
typeofRec _ RNil = return (RNil, HNil)
typeofRec env (RCons g rest) = do
  g'@(_, tg) <- typeof env g
  (rest', tRest) <- typeofRec env rest
  return (RCons g' rest', HCons (Const tg) tRest)

typeof ::
  (GShow t, GCompare t) =>
  HList (Const (Tp (Some t))) ctx ->
  Grammar ctx arr t a d ->
  TCMonad (Grammar ctx arr t a (Tp (Some t)))
typeof env (grammar, _) = case grammar of
  Eps a -> return (Eps a, tEps)
  Seq a b -> do
    a'@(_, ta) <- typeof env a
    b'@(_, tb) <- typeof (makeAllGuarded env) b
    checkSeparable ta tb
    return (Seq a' b', tConcat ta tb)
  Tok c -> return (Tok c, tChar (mkSome c))
  Bot -> return (Bot, tBot)
  Alt a b -> do
    a'@(_, ta) <- typeof env a
    b'@(_, tb) <- typeof env b
    checkApart ta tb
    return (Alt a' b', tDisj ta tb)
  Map f a -> do
    a'@(_, t) <- typeof env a
    return (Map f a', t)
  FixRec binds idx -> do
    let initTps = initRecTypes binds
    recTps <- fixpointBy hEqConst initTps (\tps -> snd <$> typeofRec (happend tps env) binds)
    case hFindIndexConst (not . (.guarded)) recTps of
      Just (badIdx, badTp) ->
        throwError $ UnguardedFix badIdx (mapTp showToken badTp)
      Nothing -> do
        (binds', recTps') <- typeofRec (happend recTps env) binds
        let (Const resTp) = hlookup idx recTps'
        return (FixRec binds' idx, resTp)
  Let g body -> do
    g'@(_, tg) <- typeof env g
    body'@(_, tb) <- typeof (HCons (Const tg) env) body
    return (Let g' body', tb)
  FoldL step initVal body -> do
    body'@(_, tb) <- typeof env body
    checkStar tb
    return (FoldL step initVal body', tStar tb)
  FoldL1 step seed body -> do
    seed'@(_, ts) <- typeof env seed
    body'@(_, tb) <- typeof (makeAllGuarded env) body
    checkStar tb
    let starTp = tStar tb
    checkSeparable ts starTp
    return (FoldL1 step seed' body', tConcat ts starTp)
  Label lbl g -> do
    g'@(_, tg) <- typeof env g
    return (Label lbl g', tg)
  Var x -> do
    let (Const t) = hlookup x env
    unless t.guarded $
      throwError $
        UnguardedFix (indexToInt x) (mapTp showToken t)
    return (Var x, t)

typecheck ::
  (GShow t, GCompare t) =>
  Grammar '[] arr t a d ->
  TCMonad (Grammar '[] arr t a (Tp (Some t)))
typecheck = typeof HNil
