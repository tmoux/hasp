{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Hasp.Action (
  Action (..),
  RetRep (..),
  KnownRetRep (..),
  StagedAct (..),
  stagedConst,
  stagedConstRaw,
  stagedFn,
  stagedFnRaw,
  stagedFn2,
  stagedFn3,
  stagedOutRep,
  ignoresInput,
  applyStaged,
  toStagedCode,
) where

import Data.Kind (Type)
import Language.Haskell.TH (Code, Q)

{- | Abstract semantic action representation parameterized across both
unstaged interpretation ('(->)') and Template Haskell staging ('StagedAct').
-}
class Action (arr :: Type -> Type -> Type) where
  actId :: arr a a
  actComp :: arr b c -> arr a b -> arr a c
  actConst :: arr () b -> arr a b
  actUnit :: arr a ()
  actFst :: arr (a, b) a
  actSnd :: arr (a, b) b
  actPair :: arr a b -> arr a c -> arr a (b, c)
  actFirst :: arr a b -> arr (a, c) (b, c)
  actSecond :: arr b c -> arr (a, b) (a, c)
  actAssocL :: arr (a, (b, c)) ((a, b), c)
  actAssocR :: arr ((a, b), c) (a, (b, c))
  actSwap :: arr (a, b) (b, a)
  actUncurryAp :: arr (a -> b, a) b

  -- Standard combinator semantic actions
  actNothing :: arr () (Maybe a)
  actJust :: arr a (Maybe a)
  actNil :: arr () [a]
  actCons :: arr (a, [a]) [a]
  actFlip :: arr (a -> b -> c) (b -> a -> c)
  actMaybeAp :: arr (a, Maybe (a -> a)) a
  actChainLStep :: arr (a, (a -> a -> a, a)) a
  actIgnore :: arr ((), a) ()
  actZero :: arr () Int
  actCountStep :: arr (Int, a) Int

instance Action (->) where
  actId = id
  actComp = (.)
  actConst c = const (c ())
  actUnit = const ()
  actFst = fst
  actSnd = snd
  actPair f g x = (f x, g x)
  actFirst f (a, c) = (f a, c)
  actSecond g (a, b) = (a, g b)
  actAssocL (a, (b, c)) = ((a, b), c)
  actAssocR ((a, b), c) = (a, (b, c))
  actSwap (a, b) = (b, a)
  actUncurryAp (f, x) = f x

  actNothing = const Nothing
  actJust = Just
  actNil = const []
  actCons (x, xs) = x : xs
  actFlip = flip
  actMaybeAp (x, Nothing) = x
  actMaybeAp (x, Just f) = f x
  actChainLStep (acc, (op, y)) = op acc y
  actIgnore _ = ()
  actZero = const 0
  actCountStep (!n, _) = n + 1

-- | Compile-time witness of specialized unboxed parser return representations.
-- Allows fused codegen to emit 2- or 3-register unboxed tuples (@(# Int#, Int# #)@
-- for @()@ and @(# Int#, Int#, Int# #)@ for @Int@/@Bool@) instead of boxing
-- values across recursive parser calls.
data RetRep (a :: Type) where
  RepUnit :: RetRep ()
  RepInt :: RetRep Int
  RepBool :: RetRep Bool
  RepBoxed :: RetRep a

-- | Automatic compile-time classification for staged semantic action outputs.
class KnownRetRep (a :: Type) where
  retRep :: RetRep a

instance {-# OVERLAPPING #-} KnownRetRep () where
  retRep = RepUnit

instance {-# OVERLAPPING #-} KnownRetRep Int where
  retRep = RepInt

instance {-# OVERLAPPING #-} KnownRetRep Bool where
  retRep = RepBool

instance {-# OVERLAPPABLE #-} KnownRetRep a where
  retRep = RepBoxed

{- | Symbolic staged semantic action over typed Template Haskell 'Code'.
Retaining algebraic structure enables compile-time simplification (e.g.
eliminating identity/projection/constant wrappers) and static dead-payload
detection via 'ignoresInput'.
-}
data StagedAct :: Type -> Type -> Type where
  SId :: StagedAct a a
  SConst :: !(RetRep b) -> Code Q b -> StagedAct a b
  SFn :: !(RetRep b) -> Code Q (a -> b) -> StagedAct a b
  SComp :: StagedAct b c -> StagedAct a b -> StagedAct a c
  SFst :: StagedAct (a, b) a
  SSnd :: StagedAct (a, b) b
  SPair :: StagedAct a b -> StagedAct a c -> StagedAct a (b, c)
  SFirst :: StagedAct a b -> StagedAct (a, c) (b, c)
  SSecond :: StagedAct b c -> StagedAct (a, b) (a, c)
  SAssocL :: StagedAct (a, (b, c)) ((a, b), c)
  SAssocR :: StagedAct ((a, b), c) (a, (b, c))
  SSwap :: StagedAct (a, b) (b, a)
  SUncurryAp :: StagedAct (a -> b, a) b

-- | Smart constructors for 'StagedAct'.
stagedConst :: (KnownRetRep a) => Code Q a -> StagedAct () a
stagedConst = SConst retRep

stagedConstRaw :: Code Q a -> StagedAct () a
stagedConstRaw = SConst RepBoxed

stagedFn :: (KnownRetRep b) => Code Q (a -> b) -> StagedAct a b
stagedFn = SFn retRep

stagedFnRaw :: Code Q (a -> b) -> StagedAct a b
stagedFnRaw = SFn RepBoxed

stagedFn2 :: (KnownRetRep c) => Code Q (a -> b -> c) -> StagedAct (a, b) c
stagedFn2 f = SFn retRep [||\(a, b) -> $$f a b||]

stagedFn3 :: (KnownRetRep d) => Code Q (a -> b -> c -> d) -> StagedAct ((a, b), c) d
stagedFn3 f = SFn retRep [||\((a, b), c) -> $$f a b c||]

-- | Recover the statically known output representation of a 'StagedAct', if any.
stagedOutRep :: StagedAct a b -> RetRep b
stagedOutRep = \case
  SConst rep _ -> rep
  SFn rep _ -> rep
  SComp g _ -> stagedOutRep g
  _ -> RepBoxed

-- | Returns 'True' when the action statically ignores its input value
-- (allowing fused codegen to skip slicing or tracking token bounds).
ignoresInput :: StagedAct a b -> Bool
ignoresInput = \case
  SConst _ _ -> True
  SComp g f -> ignoresInput g || ignoresInput f
  SPair f g -> ignoresInput f && ignoresInput g
  _ -> False

instance Action StagedAct where
  actId = SId

  actComp SId f = f
  actComp f SId = f
  actComp (SConst rep c) _ = SConst rep c
  actComp SFst (SPair f _) = f
  actComp SSnd (SPair _ g) = g
  actComp SFst (SFirst f) = actComp f SFst
  actComp SSnd (SSecond g) = actComp g SSnd
  actComp SAssocL SAssocR = SId
  actComp SAssocR SAssocL = SId
  actComp SSwap SSwap = SId
  actComp g f = SComp g f

  actConst (SConst rep c) = SConst rep c
  actConst f = SConst (stagedOutRep f) [||$$(toStagedCode f) ()||]

  actUnit = SConst RepUnit [||()||]
  actFst = SFst
  actSnd = SSnd
  actPair = SPair
  actFirst SId = SId
  actFirst f = SFirst f
  actSecond SId = SId
  actSecond g = SSecond g
  actAssocL = SAssocL
  actAssocR = SAssocR
  actSwap = SSwap
  actUncurryAp = SUncurryAp

  actNothing = SConst RepBoxed [||Nothing||]
  actJust = SFn RepBoxed [||Just||]
  actNil = SConst RepBoxed [||[]||]
  actCons = SFn RepBoxed [||\(x, xs) -> x : xs||]
  actFlip = SFn RepBoxed [||flip||]
  actMaybeAp =
    SFn
      RepBoxed
      [||
      \(x, mf) -> case mf of
        Nothing -> x
        Just f -> f x
      ||]
  actChainLStep = SFn RepBoxed [||\(acc, (op, y)) -> op acc y||]
  actIgnore = SConst RepUnit [||()||]
  actZero = SConst RepInt [||0 :: Int||]
  actCountStep = SFn RepInt [||\(!n, _) -> n + 1||]

{- | Apply a 'StagedAct' to a stage-2 variable or cheap expression.
When the input may be duplicated (e.g. 'SPair'), it binds the input once via
a @let@ expression to avoid work duplication.
-}
applyStaged :: StagedAct a b -> Code Q a -> Code Q b
applyStaged act x = case act of
  SId -> x
  SConst _ c -> c
  SFn _ f -> [||$$f $$x||]
  SComp g f -> applyStaged g (applyStaged f x)
  SFst -> [||fst $$x||]
  SSnd -> [||snd $$x||]
  SPair f g -> [||let v = $$x in ($$(applyStaged f [||v||]), $$(applyStaged g [||v||]))||]
  SFirst f -> [||let (a, c) = $$x in ($$(applyStaged f [||a||]), c)||]
  SSecond g -> [||let (a, b) = $$x in (a, $$(applyStaged g [||b||]))||]
  SAssocL -> [||let (a, (b, c)) = $$x in ((a, b), c)||]
  SAssocR -> [||let ((a, b), c) = $$x in (a, (b, c))||]
  SSwap -> [||let (a, b) = $$x in (b, a)||]
  SUncurryAp -> [||let (f, a) = $$x in f a||]

-- | Convert a 'StagedAct' into a quoted Haskell function @Code Q (a -> b)@.
toStagedCode :: StagedAct a b -> Code Q (a -> b)
toStagedCode = \case
  SId -> [||id||]
  SConst _ c -> [||\_ -> $$c||]
  SFn _ f -> f
  act -> [||\x -> $$(applyStaged act [||x||])||]
