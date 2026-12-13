module Hasp.Types (
  Tp (..),
  mapTp,
  isEmptyType,
  makeGuarded,
  separable,
  apart,
  tBot,
  tEps,
  tChar,
  tDisj,
  tConcat,
  tStar,
  tMin,
  fixpoint,
  fixpointBy,
) where

import qualified Data.Set as S
import Prelude hiding (null)

-- | Semantic type of a context-free expression (Krishnaswami & Yallop, PLDI 2019).
data Tp t = Tp
  { null :: !Bool
  , first :: !(S.Set t)
  , flast :: !(S.Set t)
  , guarded :: !Bool
  }
  deriving (Show, Eq)

mapTp :: (Ord b) => (a -> b) -> Tp a -> Tp b
mapTp f t =
  Tp
    { null = t.null
    , first = S.map f t.first
    , flast = S.map f t.flast
    , guarded = t.guarded
    }

-- | True when the type denotes the empty language (independent of 'guarded').
isEmptyType :: Tp t -> Bool
isEmptyType t = not t.null && S.null t.first && S.null t.flast

makeGuarded :: Tp t -> Tp t
makeGuarded t = t{guarded = True}

-- | Separability predicate: is @L1 · L2@ unambiguous?
separable :: (Ord t) => Tp t -> Tp t -> Bool
separable t1 t2 = S.null (S.intersection t1.flast t2.first) && not t1.null

-- | Apartness predicate: is @L1 ∨ L2@ unambiguous?
apart :: (Ord t) => Tp t -> Tp t -> Bool
apart t1 t2 = S.null (S.intersection t1.first t2.first) && not (t1.null && t2.null)

tBot :: Tp t
tBot = Tp{null = False, first = S.empty, flast = S.empty, guarded = True}

tEps :: Tp t
tEps = Tp{null = True, first = S.empty, flast = S.empty, guarded = True}

tChar :: t -> Tp t
tChar c = Tp{null = False, first = S.singleton c, flast = S.empty, guarded = True}

-- | Assumes @t1@ and @t2@ are apart.
tDisj :: (Ord t) => Tp t -> Tp t -> Tp t
tDisj t1 t2 =
  Tp
    { null = t1.null || t2.null
    , first = S.union t1.first t2.first
    , flast = S.union t1.flast t2.flast
    , guarded = t1.guarded && t2.guarded
    }

ifb :: Bool -> S.Set t -> S.Set t
ifb b s = if b then s else S.empty

-- | Assumes @t1@ and @t2@ are separable.
-- Preserves @t1.guarded@ even when either side is empty, preventing unguarded
-- left-recursive expressions like @fix (\p -> p *> bot)@ from bypassing checks.
tConcat :: (Ord t) => Tp t -> Tp t -> Tp t
tConcat t1 t2
  | isEmptyType t1 || isEmptyType t2 = tBot{guarded = t1.guarded}
  | otherwise =
      Tp
        { null = t1.null && t2.null
        , first = S.union t1.first (ifb t1.null t2.first)
        , flast = S.union t2.flast (ifb t2.null (S.union t2.first t1.flast))
        , guarded = t1.guarded
        }

tStar :: (Ord t) => Tp t -> Tp t
tStar t =
  Tp
    { null = True
    , first = t.first
    , flast = S.union t.flast t.first
    , guarded = t.guarded
    }

tMin :: Tp t
tMin = Tp{null = False, first = S.empty, flast = S.empty, guarded = False}

fixpoint :: (Monad m, Eq t) => (Tp t -> m (Tp t)) -> m (Tp t)
fixpoint = fixpointBy (==) tMin

fixpointBy :: (Monad m) => (a -> a -> Bool) -> a -> (a -> m a) -> m a
fixpointBy eq initVal f = go initVal
 where
  go x = do
    x' <- f x
    if eq x x'
      then return x
      else go x'
