module Hasp.Grammar (
  Grammar' (..),
  Grammar,
  RecBinds (..),
) where

import Data.Kind (Type)
import Hasp.Ctx (Append, Index)

{- | Mutually recursive grammar bindings for 'FixRec'.
Every binding in @recs@ is typed in the extended context @Append recs ctx@.
-}
data RecBinds :: [Type] -> (Type -> Type -> Type) -> (Type -> Type) -> Type -> [Type] -> Type where
  RNil :: RecBinds fullCtx arr t d '[]
  RCons ::
    Grammar fullCtx arr t a d ->
    RecBinds fullCtx arr t d as ->
    RecBinds fullCtx arr t d (a ': as)

{- | Intrinsically-typed first-order grammar AST parameterized over:
  * @ctx@ — de Bruijn context of in-scope bindings
  * @arr@ — semantic action representation (@(->)@ or 'Hasp.Action.StagedAct')
  * @t@   — GADT of token tags
  * @a@   — parsed result type
  * @d@   — per-node annotation (@()@ before typechecking, @Tp (Some t)@ after)
-}
data Grammar' :: [Type] -> (Type -> Type -> Type) -> (Type -> Type) -> Type -> Type -> Type where
  Eps :: arr () a -> Grammar' ctx arr t a d
  Seq :: Grammar ctx arr t a d -> Grammar ctx arr t b d -> Grammar' ctx arr t (a, b) d
  Tok :: t a -> Grammar' ctx arr t a d
  Bot :: Grammar' ctx arr t a d
  Alt :: Grammar ctx arr t a d -> Grammar ctx arr t a d -> Grammar' ctx arr t a d
  Map :: arr a b -> Grammar ctx arr t a d -> Grammar' ctx arr t b d
  FixRec :: RecBinds (Append recs ctx) arr t d recs -> Index recs a -> Grammar' ctx arr t a d
  Let :: Grammar ctx arr t a d -> Grammar (a ': ctx) arr t b d -> Grammar' ctx arr t b d
  FoldL :: arr (acc, a) acc -> arr () acc -> Grammar ctx arr t a d -> Grammar' ctx arr t acc d
  FoldL1 :: arr (acc, b) acc -> Grammar ctx arr t acc d -> Grammar ctx arr t b d -> Grammar' ctx arr t acc d
  Label :: String -> Grammar ctx arr t a d -> Grammar' ctx arr t a d
  Var :: Index ctx a -> Grammar' ctx arr t a d

type Grammar ctx arr t a d = (Grammar' ctx arr t a d, d)
