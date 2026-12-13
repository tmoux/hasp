{-# LANGUAGE TemplateHaskellQuotes #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Redundant lambda" #-}
{-# HLINT ignore "Use const" #-}

module Hasp.Hoas (
  -- * Grammar types
  Hoas (..),
  StagedGrammar,
  UnstagedGrammar,
  EnumGrammar,
  UnstagedEnumGrammar,
  toTerm,

  -- * Polymorphic core primitives (work for both staged and unstaged)
  epsA,
  tok,
  enumTok,
  bot,
  seq,
  (>>>),
  alt,
  (<|>),
  mapA,
  (*>>),
  (<<*),
  fix,
  fix2,
  fix3,
  share,
  foldLA,
  foldL1A,
  label,
  (<?>),

  -- * Staged API ('Code Q' semantic actions)
  eps,
  epsL,
  mapC,
  (<$$>),
  (<@@>),
  (==>),
  ($>>),
  (<$$),
  map2,
  map3,
  manyFoldL,
  someFoldL,
  sepBy1FoldL,
  sepByFoldL,

  -- * Unstaged convenience
  epsU,
  mapU,
) where

import qualified Control.Applicative as CA
import Hasp.Action (
  Action (..),
  KnownRetRep,
  StagedAct,
  stagedConst,
  stagedFn,
  stagedFn2,
  stagedFn3,
 )
import Hasp.Ctx (Ctx (..), Index (..), tshift)
import Hasp.Grammar (Grammar, Grammar' (..), RecBinds (..))
import Hasp.Token (UnitTok (..))
import Language.Haskell.TH (Code, Q)
import Language.Haskell.TH.Syntax (Lift (liftTyped))
import Prelude hiding (any, map, seq)

-- | Higher-Order Abstract Syntax (HOAS) representation of a grammar,
-- parameterized by its semantic action type @arr@ ('StagedAct' or '(->)').
newtype Hoas arr t a = H {unH :: forall ctx. Ctx ctx -> Grammar ctx arr t a ()}

type StagedGrammar t a = Hoas StagedAct t a

type UnstagedGrammar t a = Hoas (->) t a

-- | Staged grammar over a plain Haskell enum/ADT token type (no GADT required).
type EnumGrammar t a = StagedGrammar (UnitTok t) a

-- | Unstaged grammar over a plain Haskell enum/ADT token type (no GADT required).
type UnstagedEnumGrammar t a = UnstagedGrammar (UnitTok t) a

-- | Unstaged grammars ('arr = (->)') enjoy standard 'Functor', 'Applicative',
-- and 'Alternative' instances.
instance Functor (Hoas (->) t) where
  fmap = mapA

instance Applicative (Hoas (->) t) where
  pure a = epsA (const a)
  f <*> x = mapA actUncurryAp (seq f x)

instance CA.Alternative (Hoas (->) t) where
  empty = bot
  (<|>) = alt

mkG :: (forall ctx. Ctx ctx -> Grammar' ctx arr t a ()) -> Hoas arr t a
mkG v = H $ \i -> (v i, ())

-- ---------------------------------------------------------------------------
-- Polymorphic primitives
-- ---------------------------------------------------------------------------

epsA :: arr () a -> Hoas arr t a
epsA a = mkG $ \_ -> Eps a

tok :: t a -> Hoas arr t a
tok c = mkG $ \_ -> Tok c

-- | Match a plain (non-GADT) unit-valued token tag.
enumTok :: t -> Hoas arr (UnitTok t) ()
enumTok = tok . UnitTok

bot :: Hoas arr t a
bot = mkG $ \_ -> Bot

seq :: Hoas arr t a -> Hoas arr t b -> Hoas arr t (a, b)
seq (H a) (H b) = mkG $ \i -> Seq (a i) (b i)

(>>>) :: Hoas arr t a -> Hoas arr t b -> Hoas arr t (a, b)
(>>>) = seq

infixl 6 >>>

alt :: Hoas arr t a -> Hoas arr t a -> Hoas arr t a
alt (H a) (H b) = mkG $ \i -> Alt (a i) (b i)

(<|>) :: Hoas arr t a -> Hoas arr t a -> Hoas arr t a
(<|>) = alt

infixl 3 <|>

mapA :: arr a b -> Hoas arr t a -> Hoas arr t b
mapA f (H a) = mkG $ \i -> Map f (a i)

-- | Sequence two grammars, discarding the left result.
(*>>) :: (Action arr) => Hoas arr t a -> Hoas arr t b -> Hoas arr t b
a *>> b = mapA actSnd (seq a b)

infixl 4 *>>

-- | Sequence two grammars, discarding the right result.
(<<*) :: (Action arr) => Hoas arr t a -> Hoas arr t b -> Hoas arr t a
a <<* b = mapA actFst (seq a b)

infixl 4 <<*

-- | Unary fixed-point combinator for recursive grammars.
fix :: (Hoas arr t a -> Hoas arr t a) -> Hoas arr t a
fix f = mkG $ \i ->
  let ci = CtxS i
      v = H $ \j -> (Var (tshift j ci), ())
   in FixRec (RCons (unH (f v) ci) RNil) IndexZ

-- | Mutually recursive fixed-point combinator for 2 grammars.
fix2 ::
  forall arr t a b.
  (Hoas arr t a -> Hoas arr t b -> (Hoas arr t a, Hoas arr t b)) ->
  (Hoas arr t a, Hoas arr t b)
fix2 f = (mkSel IndexZ, mkSel (IndexS IndexZ))
 where
  mkSel :: Index '[a, b] r -> Hoas arr t r
  mkSel idx = mkG $ \i ->
    let ciB = CtxS i
        ciA = CtxS ciB
        va = H $ \j -> (Var (tshift j ciA), ())
        vb = H $ \j -> (Var (tshift j ciB), ())
        (ga, gb) = f va vb
        binds = RCons (unH ga ciA) (RCons (unH gb ciA) RNil)
     in FixRec binds idx

-- | Mutually recursive fixed-point combinator for 3 grammars.
fix3 ::
  forall arr t a b c.
  ( Hoas arr t a ->
    Hoas arr t b ->
    Hoas arr t c ->
    (Hoas arr t a, Hoas arr t b, Hoas arr t c)
  ) ->
  (Hoas arr t a, Hoas arr t b, Hoas arr t c)
fix3 f = (mkSel IndexZ, mkSel (IndexS IndexZ), mkSel (IndexS (IndexS IndexZ)))
 where
  mkSel :: Index '[a, b, c] r -> Hoas arr t r
  mkSel idx = mkG $ \i ->
    let ciC = CtxS i
        ciB = CtxS ciC
        ciA = CtxS ciB
        va = H $ \j -> (Var (tshift j ciA), ())
        vb = H $ \j -> (Var (tshift j ciB), ())
        vc = H $ \j -> (Var (tshift j ciC), ())
        (ga, gb, gc) = f va vb vc
        binds = RCons (unH ga ciA) (RCons (unH gb ciA) (RCons (unH gc ciA) RNil))
     in FixRec binds idx

-- | Explicitly share a subgrammar so it is normalized and compiled once.
share :: Hoas arr t a -> (Hoas arr t a -> Hoas arr t b) -> Hoas arr t b
share (H g) body = mkG $ \i ->
  let ci = CtxS i
      v = H $ \j -> (Var (tshift j ci), ())
   in Let (g i) (unH (body v) ci)

-- | Zero-or-more strict left-folding Kleene star.
foldLA :: arr (acc, a) acc -> arr () acc -> Hoas arr t a -> Hoas arr t acc
foldLA step initVal (H body) = mkG $ \i -> FoldL step initVal (body i)

-- | Non-empty seeded strict left-fold: parses @seed@ once, then folds 0+ @body@ items into it.
foldL1A :: arr (acc, b) acc -> Hoas arr t acc -> Hoas arr t b -> Hoas arr t acc
foldL1A step (H seed) (H body) = mkG $ \i -> FoldL1 step (seed i) (body i)

-- | Attach a human-readable label for parse error reporting (like @megaparsec@'s @label@).
label :: String -> Hoas arr t a -> Hoas arr t a
label lbl (H g) = mkG $ \i -> Label lbl (g i)

-- | Infix flipped 'label', matching @parsec@/@megaparsec@.
(<?>) :: Hoas arr t a -> String -> Hoas arr t a
(<?>) = flip label

infix 0 <?>

-- | Convert a closed HOAS grammar into its first-order de Bruijn representation.
toTerm :: Hoas arr t a -> Grammar '[] arr t a ()
toTerm t = unH t CtxZ

-- ---------------------------------------------------------------------------
-- Staged API ('Code Q' semantic actions)
-- ---------------------------------------------------------------------------

eps :: (KnownRetRep a) => Code Q a -> StagedGrammar t a
eps = epsA . stagedConst

epsL :: (KnownRetRep a, Lift a) => a -> StagedGrammar t a
epsL = eps . liftTyped

mapC :: (KnownRetRep b) => Code Q (a -> b) -> StagedGrammar t a -> StagedGrammar t b
mapC = mapA . stagedFn

-- | Staged analogue of '(<$>)'.
(<$$>) :: (KnownRetRep b) => Code Q (a -> b) -> StagedGrammar t a -> StagedGrammar t b
(<$$>) = mapC

infixl 4 <$$>

-- | Staged analogue of '(<*>)'.
(<@@>) :: StagedGrammar t (a -> b) -> StagedGrammar t a -> StagedGrammar t b
f <@@> x = mapA actUncurryAp (seq f x)

infixl 4 <@@>

-- | Monoidal semantic action operator (matching @asp@/@flap@).
(==>) :: (KnownRetRep b) => StagedGrammar t a -> Code Q (a -> b) -> StagedGrammar t b
g ==> f = mapC f g

infixl 5 ==>

-- | Replace a staged grammar's result with a quoted constant (ignoring its input).
($>>) :: (KnownRetRep b) => StagedGrammar t a -> Code Q b -> StagedGrammar t b
g $>> c = mapA (actConst (stagedConst c)) g

infixl 4 $>>

-- | Flipped '($>>)', staged analogue of '(<$)'.
(<$$) :: (KnownRetRep b) => Code Q b -> StagedGrammar t a -> StagedGrammar t b
(<$$) = flip ($>>)

infixl 4 <$$

map2 :: (KnownRetRep c) => Code Q (a -> b -> c) -> StagedGrammar t a -> StagedGrammar t b -> StagedGrammar t c
map2 f a b = mapA (stagedFn2 f) (seq a b)

map3 ::
  (KnownRetRep d) =>
  Code Q (a -> b -> c -> d) ->
  StagedGrammar t a ->
  StagedGrammar t b ->
  StagedGrammar t c ->
  StagedGrammar t d
map3 f a b c = mapA (stagedFn3 f) (seq (seq a b) c)

-- | Zero-or-more strict left-fold compiled into an O(1)-stack tail loop.
manyFoldL :: (KnownRetRep acc) => Code Q (acc -> a -> acc) -> Code Q acc -> StagedGrammar t a -> StagedGrammar t acc
manyFoldL f z = foldLA (stagedFn2 f) (stagedConst z)

-- | One-or-more strict left-fold compiled into an O(1)-stack tail loop.
someFoldL :: (KnownRetRep acc) => Code Q (acc -> a -> acc) -> Code Q acc -> StagedGrammar t a -> StagedGrammar t acc
someFoldL f z p =
  share p $ \p' ->
    foldL1A (stagedFn2 f) (mapC [||\x -> $$f $$z x||] p') p'

-- | One-or-more @sep@-separated strict left-fold.
sepBy1FoldL ::
  (KnownRetRep acc) =>
  Code Q (acc -> a -> acc) ->
  Code Q acc ->
  StagedGrammar t a ->
  StagedGrammar t sep ->
  StagedGrammar t acc
sepBy1FoldL f z p sep =
  share p $ \p' ->
    foldL1A (stagedFn2 f) (mapC [||\x -> $$f $$z x||] p') (sep *>> p')

-- | Zero-or-more @sep@-separated strict left-fold.
sepByFoldL ::
  (KnownRetRep acc) =>
  Code Q (acc -> a -> acc) ->
  Code Q acc ->
  StagedGrammar t a ->
  StagedGrammar t sep ->
  StagedGrammar t acc
sepByFoldL f z p sep = eps z <|> sepBy1FoldL f z p sep

-- ---------------------------------------------------------------------------
-- Unstaged convenience
-- ---------------------------------------------------------------------------

epsU :: a -> UnstagedGrammar t a
epsU a = epsA (const a)

mapU :: (a -> b) -> UnstagedGrammar t a -> UnstagedGrammar t b
mapU = mapA
