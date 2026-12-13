module Hasp.DGNF (
  -- * DGNF IR types
  NTId,
  unNTId,
  LoopId,
  unLoopId,
  NTSeq (..),
  appendSeq,
  TermProd (..),
  VarProd (..),
  NTDef (..),
  LoopDef (..),
  SomeNTDef (..),
  SomeLoopDef (..),
  DGNF (..),
  DGNFStats (..),
  dgnfStats,
  lookupNT,
  lookupLoop,

  -- * Normalization (flap §3)
  normalize,

  -- * Formal DGNF invariant validator (flap Definition 2)
  DGNFViolation (..),
  validateDGNF,

  -- * Unstaged DGNF interpreter (flap Fig. 8)
  interpDGNF,
) where

import Control.Monad.State.Strict (State, evalState, gets, modify')
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.Kind (Type)
import Data.Maybe (isJust)
import qualified Data.Set as S
import Hasp.Action (Action (..))
import Hasp.Ctx (HList (..), happend, hlookup)
import Hasp.Grammar (Grammar, Grammar' (..), RecBinds (..))
import Hasp.Stream (Stream (..), Token (..))
import Hasp.Token (GCompare, GEq (..), GShow, Some, mkSome, showToken, withSome, (:~:) (..))
import Hasp.Types (Tp, isEmptyType)
import Unsafe.Coerce (unsafeCoerce)

-- ---------------------------------------------------------------------------
-- Typed DGNF IR
-- ---------------------------------------------------------------------------

-- | Typed identifier for a DGNF nonterminal producing values of type @a@.
newtype NTId (a :: Type) = NTId {unNTId :: Int}
  deriving (Eq, Ord, Show)

-- | Typed identifier for an O(1)-stack tail-loop nonterminal carrying accumulator @acc@.
newtype LoopId (acc :: Type) = LoopId {unLoopId :: Int}
  deriving (Eq, Ord, Show)

{- | Typed sequence of nonterminals, loop calls, and semantic maps transforming
an incoming value @a@ into result @b@.
-}
data NTSeq :: (Type -> Type -> Type) -> Type -> Type -> Type where
  NTNil :: NTSeq arr a a
  NTCons :: !(NTId x) -> !(NTSeq arr (a, x) b) -> NTSeq arr a b
  NTMap :: !(arr a b) -> !(NTSeq arr b c) -> NTSeq arr a c
  NTLoop :: !(LoopId a) -> !(NTSeq arr a b) -> NTSeq arr a b

-- | Append two 'NTSeq's, automatically fusing adjacent 'NTMap' steps.
appendSeq :: (Action arr) => NTSeq arr a b -> NTSeq arr b c -> NTSeq arr a c
appendSeq NTNil k = k
appendSeq (NTCons nid rest) k = NTCons nid (appendSeq rest k)
appendSeq (NTMap f NTNil) (NTMap g rest) = NTMap (actComp g f) rest
appendSeq (NTMap f rest) k = NTMap f (appendSeq rest k)
appendSeq (NTLoop lid rest) k = NTLoop lid (appendSeq rest k)

-- | If an 'NTSeq' contains no nonterminal or loop calls, extract its pure action.
extractPureMap :: (Action arr) => NTSeq arr a b -> Maybe (arr a b)
extractPureMap NTNil = Just actId
extractPureMap (NTMap f rest) = (\g -> actComp g f) <$> extractPureMap rest
extractPureMap (NTCons _ _) = Nothing
extractPureMap (NTLoop _ _) = Nothing

-- | A DGNF terminal production @n -> t seq@.
data TermProd arr t r where
  TermProd :: !(t a) -> !(NTSeq arr a r) -> TermProd arr t r

-- | Internal non-DGNF placeholder production @n -> α seq@ used only while
-- normalizing 'FixRec' and eliminated once closed (@flap@ §3.1).
data VarProd arr r where
  VarProd :: !(NTId a) -> !(NTSeq arr a r) -> VarProd arr r

data NTDef arr t r = NTDef
  { ntLabel :: !(Maybe String)
  , ntTerms :: ![TermProd arr t r]
  , ntVars :: ![VarProd arr r]
  , ntEps :: !(Maybe (arr () r))
  }

-- | Tail-loop nonterminal definition for 'FoldL' / 'FoldL1'.
data LoopDef arr t acc where
  LoopDef ::
    { loopLabel :: !(Maybe String)
    , loopStep :: !(arr (acc, a) acc)
    , loopTerms :: ![TermProd arr t a]
    , loopVars :: ![VarProd arr a]
    } ->
    LoopDef arr t acc

data SomeNTDef arr t where
  SomeNTDef :: !(NTDef arr t a) -> SomeNTDef arr t

data SomeLoopDef arr t where
  SomeLoopDef :: !(LoopDef arr t acc) -> SomeLoopDef arr t

-- | A complete normalized DGNF grammar with distinguished start nonterminal.
data DGNF arr t a = DGNF
  { dgnfStart :: !(NTId a)
  , dgnfNTs :: !(IM.IntMap (SomeNTDef arr t))
  , dgnfLoops :: !(IM.IntMap (SomeLoopDef arr t))
  }

data DGNFStats = DGNFStats
  { statNTCount :: !Int
  , statLoopCount :: !Int
  , statProdCount :: !Int
  }
  deriving (Show, Eq)

dgnfStats :: DGNF arr t a -> DGNFStats
dgnfStats DGNF{dgnfNTs, dgnfLoops} =
  DGNFStats
    { statNTCount = IM.size dgnfNTs
    , statLoopCount = IM.size dgnfLoops
    , statProdCount =
        sum (map countNT (IM.elems dgnfNTs))
          + sum (map countLoop (IM.elems dgnfLoops))
    }
 where
  countNT (SomeNTDef NTDef{ntTerms, ntEps}) = length ntTerms + if isJust ntEps then 1 else 0
  countLoop (SomeLoopDef LoopDef{loopTerms}) = length loopTerms + 1

-- | Safe typed lookup by 'NTId' (each 'NTId a' is exclusively created for an @NTDef arr t a@).
lookupNT :: NTId a -> IM.IntMap (SomeNTDef arr t) -> NTDef arr t a
lookupNT (NTId nid) m = case IM.lookup nid m of
  Just (SomeNTDef def) -> unsafeCoerce def
  Nothing -> error ("Hasp.DGNF.lookupNT: missing nonterminal #" <> show nid)

-- | Safe typed lookup by 'LoopId'.
lookupLoop :: LoopId acc -> IM.IntMap (SomeLoopDef arr t) -> LoopDef arr t acc
lookupLoop (LoopId lid) m = case IM.lookup lid m of
  Just (SomeLoopDef def) -> unsafeCoerce def
  Nothing -> error ("Hasp.DGNF.lookupLoop: missing loop #" <> show lid)

-- ---------------------------------------------------------------------------
-- Compositional DGNF Normalization (flap Fig. 4)
-- ---------------------------------------------------------------------------

data NormState arr t = NormState
  { nextNTId :: !Int
  , nextLoopId :: !Int
  , normNTs :: !(IM.IntMap (SomeNTDef arr t))
  , normLoops :: !(IM.IntMap (SomeLoopDef arr t))
  }

type NormM arr t = State (NormState arr t)

data EnvBinding a
  = EnvFix !(NTId a)
  | EnvLet !(NTId a)

emptyNTDef :: NTDef arr t a
emptyNTDef = NTDef Nothing [] [] Nothing

freshNT :: NTDef arr t a -> NormM arr t (NTId a)
freshNT def = do
  nid <- gets nextNTId
  modify' $ \st ->
    st
      { nextNTId = nid + 1
      , normNTs = IM.insert nid (SomeNTDef def) st.normNTs
      }
  pure (NTId nid)

freshLoop :: LoopDef arr t acc -> NormM arr t (LoopId acc)
freshLoop def = do
  lid <- gets nextLoopId
  modify' $ \st ->
    st
      { nextLoopId = lid + 1
      , normLoops = IM.insert lid (SomeLoopDef def) st.normLoops
      }
  pure (LoopId lid)

getNT :: NTId a -> NormM arr t (NTDef arr t a)
getNT nid = gets (lookupNT nid . (.normNTs))

setNT :: NTId a -> NTDef arr t a -> NormM arr t ()
setNT (NTId nid) def =
  modify' (\st -> st{normNTs = IM.insert nid (SomeNTDef def) st.normNTs})

-- | Normalize a closed, well-typed grammar into trimmed DGNF (@flap@ §3.1).
normalize ::
  (Action arr) =>
  Grammar '[] arr t a (Tp (Some t)) ->
  DGNF arr t a
normalize g = evalState go initState
 where
  initState = NormState 0 0 IM.empty IM.empty
  go = do
    start <- norm HNil g
    nts <- gets (.normNTs)
    loops <- gets (.normLoops)
    pure $ trimDGNF (DGNF start nts loops)

norm ::
  (Action arr) =>
  HList EnvBinding ctx ->
  Grammar ctx arr t a (Tp (Some t)) ->
  NormM arr t (NTId a)
norm env (gr, _) = case gr of
  Eps v ->
    freshNT NTDef{ntLabel = Nothing, ntTerms = [], ntVars = [], ntEps = Just v}
  Tok c ->
    freshNT
      NTDef
        { ntLabel = Nothing
        , ntTerms = [TermProd c NTNil]
        , ntVars = []
        , ntEps = Nothing
        }
  Bot ->
    freshNT emptyNTDef
  Map f g -> do
    n1 <- norm env g
    def1 <- getNT n1
    let mapTerm (TermProd tok s) = TermProd tok (appendSeq s (NTMap f NTNil))
        mapVar (VarProd v s) = VarProd v (appendSeq s (NTMap f NTNil))
    freshNT
      NTDef
        { ntLabel = def1.ntLabel
        , ntTerms = map mapTerm def1.ntTerms
        , ntVars = map mapVar def1.ntVars
        , ntEps = fmap (actComp f) def1.ntEps
        }
  Seq g1 g2
    | isEmptyType (snd g1) || isEmptyType (snd g2) -> freshNT emptyNTDef
    | otherwise -> do
        n1 <- norm env g1
        n2 <- norm env g2
        def1 <- getNT n1
        let seqTerm (TermProd tok s) = TermProd tok (appendSeq s (NTCons n2 NTNil))
            seqVar (VarProd v s) = VarProd v (appendSeq s (NTCons n2 NTNil))
        freshNT
          NTDef
            { ntLabel = def1.ntLabel
            , ntTerms = map seqTerm def1.ntTerms
            , ntVars = map seqVar def1.ntVars
            , ntEps = Nothing -- guaranteed non-nullable by separability (flap Lemma 3.2)
            }
  Alt g1 g2 -> do
    n1 <- norm env g1
    n2 <- norm env g2
    def1 <- getNT n1
    def2 <- getNT n2
    freshNT
      NTDef
        { ntLabel = Nothing
        , ntTerms = def1.ntTerms <> def2.ntTerms
        , ntVars = def1.ntVars <> def2.ntVars
        , ntEps = case (def1.ntEps, def2.ntEps) of
            (Just e, Nothing) -> Just e
            (Nothing, Just e) -> Just e
            (Nothing, Nothing) -> Nothing
            (Just _, Just _) -> error "Hasp.DGNF.norm: impossible both-nullable Alt after typechecking"
        }
  Var idx ->
    case hlookup idx env of
      EnvLet nid -> pure nid
      EnvFix alpha ->
        freshNT
          NTDef
            { ntLabel = Nothing
            , ntTerms = []
            , ntVars = [VarProd alpha NTNil]
            , ntEps = Nothing
            }
  Let g body -> do
    ng <- norm env g
    norm (HCons (EnvLet ng) env) body
  Label lbl g -> do
    n1 <- norm env g
    def1 <- getNT n1
    freshNT def1{ntLabel = Just lbl}
  FoldL step initVal body
    | isEmptyType (snd body) ->
        freshNT NTDef{ntLabel = Nothing, ntTerms = [], ntVars = [], ntEps = Just initVal}
    | otherwise -> do
        nBody <- norm env body
        bodyDef <- getNT nBody
        lid <-
          freshLoop
            LoopDef
              { loopLabel = bodyDef.ntLabel
              , loopStep = step
              , loopTerms = bodyDef.ntTerms
              , loopVars = bodyDef.ntVars
              }
        let firstStep = actComp step (actPair (actConst initVal) actId)
            wrapTerm (TermProd tok s) =
              TermProd tok (appendSeq s (NTMap firstStep (NTLoop lid NTNil)))
            wrapVar (VarProd v s) =
              VarProd v (appendSeq s (NTMap firstStep (NTLoop lid NTNil)))
        freshNT
          NTDef
            { ntLabel = bodyDef.ntLabel
            , ntTerms = map wrapTerm bodyDef.ntTerms
            , ntVars = map wrapVar bodyDef.ntVars
            , ntEps = Just initVal
            }
  FoldL1 step seed body
    | isEmptyType (snd seed) -> freshNT emptyNTDef
    | isEmptyType (snd body) -> norm env seed
    | otherwise -> do
        nSeed <- norm env seed
        nBody <- norm env body
        seedDef <- getNT nSeed
        bodyDef <- getNT nBody
        lid <-
          freshLoop
            LoopDef
              { loopLabel = bodyDef.ntLabel
              , loopStep = step
              , loopTerms = bodyDef.ntTerms
              , loopVars = bodyDef.ntVars
              }
        let wrapTerm (TermProd tok s) = TermProd tok (appendSeq s (NTLoop lid NTNil))
            wrapVar (VarProd v s) = VarProd v (appendSeq s (NTLoop lid NTNil))
        freshNT
          NTDef
            { ntLabel = seedDef.ntLabel
            , ntTerms = map wrapTerm seedDef.ntTerms
            , ntVars = map wrapVar seedDef.ntVars
            , ntEps = Nothing
            }
  FixRec binds idx -> do
    -- 1. Allocate fresh placeholder nonterminals α_1..α_k
    alphas <- allocPlaceholders binds
    let alphaSet = collectPlaceholderIds alphas
        recEnv = happend (toFixBindings alphas) env
    -- 2. Normalize all bodies under the extended environment
    bodyNTs <- normRecBinds recEnv binds
    -- 3. Step ① (flap Fig. 4): copy each body's productions into its α_i
    copyRecDefs alphas bodyNTs
    -- 4. Step ② & ③: eliminate all head occurrences of α_1..α_k across G
    eliminatePlaceholders alphaSet
    pure (hlookup idx alphas)

allocPlaceholders :: RecBinds fullCtx arr t d recs -> NormM arr t (HList NTId recs)
allocPlaceholders RNil = pure HNil
allocPlaceholders (RCons _ rest) = do
  alpha <- freshNT emptyNTDef
  alphas <- allocPlaceholders rest
  pure (HCons alpha alphas)

collectPlaceholderIds :: HList NTId recs -> IS.IntSet
collectPlaceholderIds HNil = IS.empty
collectPlaceholderIds (HCons (NTId i) rest) = IS.insert i (collectPlaceholderIds rest)

toFixBindings :: HList NTId recs -> HList EnvBinding recs
toFixBindings HNil = HNil
toFixBindings (HCons a rest) = HCons (EnvFix a) (toFixBindings rest)

normRecBinds ::
  (Action arr) =>
  HList EnvBinding fullCtx ->
  RecBinds fullCtx arr t (Tp (Some t)) recs ->
  NormM arr t (HList NTId recs)
normRecBinds _ RNil = pure HNil
normRecBinds env (RCons g rest) = do
  n <- norm env g
  ns <- normRecBinds env rest
  pure (HCons n ns)

copyRecDefs :: HList NTId recs -> HList NTId recs -> NormM arr t ()
copyRecDefs HNil HNil = pure ()
copyRecDefs (HCons alpha alphas) (HCons bodyNT bodyNTs) = do
  def <- getNT bodyNT
  setNT alpha def
  copyRecDefs alphas bodyNTs

-- | Substitute and remove all @VarProd α seq'@ where @α ∈ boundSet@ across all
-- nonterminals and loop definitions in the grammar (@flap@ Fig. 4, rule fix).
eliminatePlaceholders :: (Action arr) => IS.IntSet -> NormM arr t ()
eliminatePlaceholders boundSet = do
  nts <- gets (.normNTs)
  loops <- gets (.normLoops)
  let nts' = IM.map (\(SomeNTDef d) -> SomeNTDef (substNTDef nts boundSet d)) nts
      loops' = IM.map (\(SomeLoopDef l) -> SomeLoopDef (substLoopDef nts boundSet l)) loops
  modify' (\st -> st{normNTs = nts', normLoops = loops'})

substNTDef ::
  (Action arr) =>
  IM.IntMap (SomeNTDef arr t) ->
  IS.IntSet ->
  NTDef arr t r ->
  NTDef arr t r
substNTDef nts boundSet def =
  let (extraTerms, keptVars, extraEps) = expandVars nts boundSet def.ntVars
      inheritedLabel = case (def.ntLabel, def.ntTerms, def.ntVars) of
        (Nothing, [], [VarProd alpha _])
          | unNTId alpha `IS.member` boundSet -> (lookupNT alpha nts).ntLabel
        _ -> def.ntLabel
      mergedEps = case (def.ntEps, extraEps) of
        (Just e, Nothing) -> Just e
        (Nothing, Just e) -> Just e
        (Nothing, Nothing) -> Nothing
        (Just _, Just _) -> error "Hasp.DGNF.substNTDef: impossible duplicate epsilon during fix substitution"
   in def
        { ntLabel = inheritedLabel
        , ntTerms = def.ntTerms <> extraTerms
        , ntVars = keptVars
        , ntEps = mergedEps
        }

substLoopDef ::
  (Action arr) =>
  IM.IntMap (SomeNTDef arr t) ->
  IS.IntSet ->
  LoopDef arr t acc ->
  LoopDef arr t acc
substLoopDef nts boundSet (LoopDef lbl step terms vars) =
  let (extraTerms, keptVars, _) = expandVars nts boundSet vars
   in LoopDef lbl step (terms <> extraTerms) keptVars

expandVars ::
  (Action arr) =>
  IM.IntMap (SomeNTDef arr t) ->
  IS.IntSet ->
  [VarProd arr r] ->
  ([TermProd arr t r], [VarProd arr r], Maybe (arr () r))
expandVars nts boundSet = foldr step ([], [], Nothing)
 where
  step vp@(VarProd alpha seq') (accT, accV, accE)
    | not (unNTId alpha `IS.member` boundSet) = (accT, vp : accV, accE)
    | otherwise =
        let alphaDef = lookupNT alpha nts
            newTerms = [TermProd tok (appendSeq s seq') | TermProd tok s <- alphaDef.ntTerms]
            newVars = [VarProd v (appendSeq s seq') | VarProd v s <- alphaDef.ntVars]
            newEps = case alphaDef.ntEps of
              Nothing -> Nothing
              Just epsAct -> case extractPureMap seq' of
                Just f -> Just (actComp f epsAct)
                Nothing ->
                  error "Hasp.DGNF.expandVars: nullable placeholder followed by nonterminals (violates separability)"
            mergedEps = case (newEps, accE) of
              (Just e, Nothing) -> Just e
              (Nothing, Just e) -> Just e
              (Nothing, Nothing) -> Nothing
              (Just _, Just _) -> error "Hasp.DGNF.expandVars: duplicate epsilon from fix substitution"
         in (newTerms <> accT, newVars <> accV, mergedEps)

-- ---------------------------------------------------------------------------
-- Dead-production trimming
-- ---------------------------------------------------------------------------

trimDGNF :: DGNF arr t a -> DGNF arr t a
trimDGNF DGNF{dgnfStart, dgnfNTs, dgnfLoops} =
  let (reachNTs, reachLoops) = bfs [unNTId dgnfStart] [] (IS.singleton (unNTId dgnfStart)) IS.empty
   in DGNF
        { dgnfStart = dgnfStart
        , dgnfNTs = IM.restrictKeys dgnfNTs reachNTs
        , dgnfLoops = IM.restrictKeys dgnfLoops reachLoops
        }
 where
  bfs [] [] visN visL = (visN, visL)
  bfs (n : ns) ls visN visL =
    case IM.lookup n dgnfNTs of
      Nothing -> bfs ns ls visN visL
      Just (SomeNTDef NTDef{ntTerms, ntVars}) ->
        let (nRefs1, lRefs1) = foldMap (\(TermProd _ s) -> seqRefs s) ntTerms
            (nRefs2, lRefs2) = foldMap (\(VarProd v s) -> ([unNTId v], []) <> seqRefs s) ntVars
            newN = filter (`IS.notMember` visN) (nRefs1 <> nRefs2)
            newL = filter (`IS.notMember` visL) (lRefs1 <> lRefs2)
         in bfs (newN <> ns) (newL <> ls) (foldr IS.insert visN newN) (foldr IS.insert visL newL)
  bfs [] (l : ls) visN visL =
    case IM.lookup l dgnfLoops of
      Nothing -> bfs [] ls visN visL
      Just (SomeLoopDef LoopDef{loopTerms, loopVars}) ->
        let (nRefs1, lRefs1) = foldMap (\(TermProd _ s) -> seqRefs s) loopTerms
            (nRefs2, lRefs2) = foldMap (\(VarProd v s) -> ([unNTId v], []) <> seqRefs s) loopVars
            newN = filter (`IS.notMember` visN) (nRefs1 <> nRefs2)
            newL = filter (`IS.notMember` visL) (lRefs1 <> lRefs2)
         in bfs newN (newL <> ls) (foldr IS.insert visN newN) (foldr IS.insert visL newL)

  seqRefs :: NTSeq arr x y -> ([Int], [Int])
  seqRefs NTNil = ([], [])
  seqRefs (NTCons nid rest) = let (ns, ls) = seqRefs rest in (unNTId nid : ns, ls)
  seqRefs (NTMap _ rest) = seqRefs rest
  seqRefs (NTLoop lid rest) = let (ns, ls) = seqRefs rest in (ns, unLoopId lid : ls)

-- ---------------------------------------------------------------------------
-- Formal DGNF Validator (flap Definition 2)
-- ---------------------------------------------------------------------------

data DGNFViolation
  = LeftoverPlaceholder !Int
  | DuplicateHeadToken !Int !String
  | UnguardedEpsilon !Int !String
  deriving (Show, Eq)

{- | Verify all formal invariants of a DGNF grammar (@flap@ Definition 2):
  1. No unresolved @VarProd@ placeholders remain in any nonterminal or loop.
  2. (Determinism) Every nonterminal / loop has strictly distinct head tokens.
  3. (Guarded ε-productions) Whenever a nullable symbol is followed by another
     symbol in any production sequence, their head terminal sets are disjoint.
-}
validateDGNF :: forall arr t a. (GShow t, GCompare t) => DGNF arr t a -> [DGNFViolation]
validateDGNF DGNF{dgnfNTs, dgnfLoops} =
  concatMap checkNT (IM.toList dgnfNTs)
    <> concatMap checkLoop (IM.toList dgnfLoops)
 where
  ntFirst :: Int -> S.Set (Some t)
  ntFirst nid = case IM.lookup nid dgnfNTs of
    Nothing -> S.empty
    Just (SomeNTDef NTDef{ntTerms}) -> S.fromList [mkSome tok | TermProd tok _ <- ntTerms]

  ntNullable :: Int -> Bool
  ntNullable nid = case IM.lookup nid dgnfNTs of
    Nothing -> False
    Just (SomeNTDef NTDef{ntEps}) -> isJust ntEps

  loopFirst :: Int -> S.Set (Some t)
  loopFirst lid = case IM.lookup lid dgnfLoops of
    Nothing -> S.empty
    Just (SomeLoopDef LoopDef{loopTerms}) -> S.fromList [mkSome tok | TermProd tok _ <- loopTerms]

  seqFirst :: NTSeq arr x y -> S.Set (Some t)
  seqFirst NTNil = S.empty
  seqFirst (NTMap _ rest) = seqFirst rest
  seqFirst (NTCons nid rest) =
    let f = ntFirst (unNTId nid)
     in if ntNullable (unNTId nid) then S.union f (seqFirst rest) else f
  seqFirst (NTLoop lid rest) =
    -- A loop is always nullable (can execute 0 times).
    S.union (loopFirst (unLoopId lid)) (seqFirst rest)

  checkSeqGuarded :: Int -> NTSeq arr x y -> [DGNFViolation]
  checkSeqGuarded _ NTNil = []
  checkSeqGuarded owner (NTMap _ rest) = checkSeqGuarded owner rest
  checkSeqGuarded owner (NTCons nid rest) =
    let here =
          if ntNullable (unNTId nid)
            then
              let overlap = S.intersection (ntFirst (unNTId nid)) (seqFirst rest)
               in [UnguardedEpsilon owner (showToken tok) | tok <- S.toList overlap]
            else []
     in here <> checkSeqGuarded owner rest
  checkSeqGuarded owner (NTLoop lid rest) =
    let overlap = S.intersection (loopFirst (unLoopId lid)) (seqFirst rest)
        here = [UnguardedEpsilon owner (showToken tok) | tok <- S.toList overlap]
     in here <> checkSeqGuarded owner rest

  checkDistinct :: Int -> [TermProd arr t r] -> [DGNFViolation]
  checkDistinct owner = go S.empty
   where
    go _ [] = []
    go seen (TermProd tok _ : ps) =
      let st = mkSome tok
       in if S.member st seen
            then DuplicateHeadToken owner (showToken st) : go seen ps
            else go (S.insert st seen) ps

  checkNT (nid, SomeNTDef NTDef{ntTerms, ntVars}) =
    [LeftoverPlaceholder nid | not (null ntVars)]
      <> checkDistinct nid ntTerms
      <> concatMap (\(TermProd _ s) -> checkSeqGuarded nid s) ntTerms

  checkLoop (lid, SomeLoopDef LoopDef{loopTerms, loopVars}) =
    [LeftoverPlaceholder lid | not (null loopVars)]
      <> checkDistinct lid loopTerms
      <> concatMap (\(TermProd _ s) -> checkSeqGuarded lid s) loopTerms

-- ---------------------------------------------------------------------------
-- Unstaged DGNF Interpreter (flap Fig. 8)
-- ---------------------------------------------------------------------------

-- | Execute a normalized DGNF grammar directly on any token 'Stream'.
interpDGNF ::
  forall s t a.
  (Stream s t, GEq t) =>
  DGNF (->) t a ->
  s ->
  Maybe (a, s)
interpDGNF DGNF{dgnfStart, dgnfNTs, dgnfLoops} = parseNT dgnfStart
 where
  parseNT :: NTId r -> s -> Maybe (r, s)
  parseNT nid stream =
    let NTDef{ntTerms, ntEps} = lookupNT nid dgnfNTs
     in case uncons stream of
          Nothing -> case ntEps of
            Just epsFn -> Just (epsFn (), stream)
            Nothing -> Nothing
          Just (someTok, restStream) ->
            case matchTerms someTok ntTerms of
              Just matched -> matched restStream
              Nothing -> case ntEps of
                Just epsFn -> Just (epsFn (), stream)
                Nothing -> Nothing

  parseLoop :: LoopId acc -> acc -> s -> Maybe (acc, s)
  parseLoop lid !acc stream =
    case lookupLoop lid dgnfLoops of
      LoopDef _ loopStep loopTerms _ ->
        case uncons stream of
          Nothing -> Just (acc, stream)
          Just (someTok, restStream) ->
            case matchTerms someTok loopTerms of
              Nothing -> Just (acc, stream)
              Just runBody -> do
                (item, stream') <- runBody restStream
                parseLoop lid (loopStep (acc, item)) stream'

  matchTerms :: Some (Token t) -> [TermProd (->) t r] -> Maybe (s -> Maybe (r, s))
  matchTerms _ [] = Nothing
  matchTerms someTok (TermProd expectedTok tailSeq : ps) =
    withSome someTok $ \(Token actualTok val) ->
      case expectedTok `geq` actualTok of
        Just Refl -> Just (\s' -> runSeq tailSeq val s')
        Nothing -> matchTerms someTok ps

  runSeq :: NTSeq (->) x r -> x -> s -> Maybe (r, s)
  runSeq NTNil !v stream = Just (v, stream)
  runSeq (NTCons nid rest) !v stream = do
    (x, stream') <- parseNT nid stream
    runSeq rest (v, x) stream'
  runSeq (NTMap f rest) !v stream = runSeq rest (f v) stream
  runSeq (NTLoop lid rest) !v stream = do
    (v', stream') <- parseLoop lid v stream
    runSeq rest v' stream'
