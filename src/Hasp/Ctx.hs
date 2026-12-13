{-# LANGUAGE TypeFamilies #-}

module Hasp.Ctx (
  Ctx (..),
  Index (..),
  Append,
  len,
  indexToInt,
  tshift,
  HList (..),
  hlookup,
  hmap,
  happend,
  hEqConst,
  hFindIndexConst,
) where

import Data.Functor.Const (Const (..))
import Data.Kind (Type)
import Unsafe.Coerce (unsafeCoerce)

{- | Datatypes representing de Bruijn indices, contexts, and heterogeneous lists
for converting from HOAS to intrinsically-typed de Bruijn syntax.
-}
data Ctx :: [Type] -> Type where
  CtxZ :: Ctx '[]
  CtxS :: Ctx ctx -> Ctx (a ': ctx)

data Index :: [Type] -> Type -> Type where
  IndexZ :: Index (a ': ctx) a
  IndexS :: Index ctx a -> Index (b ': ctx) a

deriving instance Show (Index ctx a)

type family Append (xs :: [Type]) (ys :: [Type]) :: [Type] where
  Append '[] ys = ys
  Append (x ': xs) ys = x ': Append xs ys

len :: Ctx n -> Int
len CtxZ = 0
len (CtxS ctx) = 1 + len ctx

indexToInt :: Index ctx a -> Int
indexToInt IndexZ = 0
indexToInt (IndexS i) = 1 + indexToInt i

-- See https://homepages.inf.ed.ac.uk/slindley/papers/unembedding.pdf
tshift' :: Int -> Ctx j -> Ctx (a ': i) -> Index j a
tshift' _ CtxZ _ = error "tshift': impossible empty context"
tshift' 0 (CtxS _) (CtxS _) = unsafeCoerce IndexZ
tshift' n (CtxS c1) c2 = IndexS (tshift' (n - 1) c1 c2)

tshift :: Ctx j -> Ctx (a ': i) -> Index j a
tshift c1 c2 = tshift' (len c1 - len c2) c1 c2

data HList :: (Type -> Type) -> [Type] -> Type where
  HNil :: HList f '[]
  HCons :: f a -> HList f xs -> HList f (a ': xs)

hlookup :: Index ctx a -> HList f ctx -> f a
hlookup IndexZ (HCons x _) = x
hlookup (IndexS v) (HCons _ xs) = hlookup v xs

hmap :: (forall a. f a -> g a) -> HList f ctx -> HList g ctx
hmap _ HNil = HNil
hmap f (HCons x xs) = HCons (f x) (hmap f xs)

happend :: HList f xs -> HList f ys -> HList f (Append xs ys)
happend HNil ys = ys
happend (HCons x xs) ys = HCons x (happend xs ys)

hEqConst :: (Eq a) => HList (Const a) xs -> HList (Const a) xs -> Bool
hEqConst HNil HNil = True
hEqConst (HCons (Const x) xs) (HCons (Const y) ys) = x == y && hEqConst xs ys

hFindIndexConst :: forall a xs. (a -> Bool) -> HList (Const a) xs -> Maybe (Int, a)
hFindIndexConst p = go 0
 where
  go :: Int -> HList (Const a) ys -> Maybe (Int, a)
  go _ HNil = Nothing
  go !i (HCons (Const x) xs)
    | p x = Just (i, x)
    | otherwise = go (i + 1) xs
