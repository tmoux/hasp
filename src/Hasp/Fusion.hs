module Hasp.Fusion (
  -- * Fused grammar IR (token-free, flap §4)
  FusedPayload (..),
  payloadNeedsSlice,
  FusedProd (..),
  FusedNT (..),
  FusedLoop (..),
  SomeFusedNT (..),
  SomeFusedLoop (..),
  FusedGrammar (..),
  FusedStats (..),
  fusedStats,
  lookupFusedNT,
  lookupFusedLoop,

  -- * Lexer-parser fusion (flap Fig. 6)
  fuse,
  hasPrefixConflict,

  -- * Unstaged fused interpreters (flap Fig. 9)
  interpFused,
  interpFusedFull,
  interpFusedWithName,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import Data.Kind (Type)
import Data.Maybe (isJust, mapMaybe)
import qualified Data.Set as S
import Hasp.DGNF (
  DGNF (..),
  LoopDef (..),
  LoopId,
  NTDef (..),
  NTId,
  NTSeq (..),
  SomeLoopDef (..),
  SomeNTDef (..),
  TermProd (..),
  unLoopId,
  unNTId,
 )
import Hasp.Error (ErrorItem (..), ParseError, makeParseError)
import Hasp.Lexer (
  CanonicalLexer (..),
  LexAction (..),
  LexRule (..),
  parseAsciiInt,
 )
import Hasp.Regex (Regex (..), charClasses, charClassesMany, deriv, nullable, rAlts)
import qualified Hasp.Regex.ByteSet as BSet
import Hasp.Token (GCompare, GEq (..), GShow, Some, mkSome, showToken, (:~:) (..))
import Unsafe.Coerce (unsafeCoerce)

-- ---------------------------------------------------------------------------
-- Fused Grammar IR (tokens erased)
-- ---------------------------------------------------------------------------

-- | How a fused production extracts a token payload @a@ from the matched slice @s@.
data FusedPayload :: (Type -> Type -> Type) -> Type -> Type -> Type where
  PayloadUnit :: FusedPayload arr s ()
  PayloadConst :: !(arr () a) -> FusedPayload arr s a
  PayloadSlice :: FusedPayload arr s s
  PayloadWith :: !(arr s a) -> FusedPayload arr s a
  PayloadInt :: FusedPayload arr s Int

payloadNeedsSlice :: FusedPayload arr s a -> Bool
payloadNeedsSlice = \case
  PayloadUnit -> False
  PayloadConst _ -> False
  PayloadSlice -> True
  PayloadWith _ -> True
  PayloadInt -> True

-- | A token-free fused production @n -> r seq@ carrying its payload extractor.
data FusedProd arr s r where
  FusedProd ::
    !Regex ->
    !(FusedPayload arr s a) ->
    !(NTSeq arr a r) ->
    FusedProd arr s r

-- | A fused nonterminal (@flap@ Fig. 6):
--   * 'fntProds'  — @F1@: inlined matching token regexes (pairwise disjoint)
--   * 'fntSkip'   — @F2@: skip regex (@RBot@ if none)
--   * 'fntReject' — prefix-conflicting non-accepted token regexes (@RBot@ when prefix-free)
--   * 'fntEps'    — @F3@: nullable fallback action (lookahead @?¬(⋃ r)@)
data FusedNT arr s r = FusedNT
  { fntErrorId :: !Int
  , fntProds :: ![FusedProd arr s r]
  , fntSkip :: !Regex
  , fntReject :: !Regex
  , fntEps :: !(Maybe (arr () r))
  }

-- | A fused O(1)-stack tail-loop nonterminal (for 'FoldL' / 'FoldL1').
data FusedLoop arr s acc where
  FusedLoop ::
    { floopErrorId :: !Int
    , floopStep :: !(arr (acc, a) acc)
    , floopProds :: ![FusedProd arr s a]
    , floopSkip :: !Regex
    , floopReject :: !Regex
    } ->
    FusedLoop arr s acc

data SomeFusedNT arr s where
  SomeFusedNT :: !(FusedNT arr s r) -> SomeFusedNT arr s

data SomeFusedLoop arr s where
  SomeFusedLoop :: !(FusedLoop arr s acc) -> SomeFusedLoop arr s

-- | Complete token-free fused grammar ready for interpretation or TH staging.
data FusedGrammar arr s a = FusedGrammar
  { fusedStart :: !(NTId a)
  , fusedSkip :: !Regex
  , fusedNTs :: !(IM.IntMap (SomeFusedNT arr s))
  , fusedLoops :: !(IM.IntMap (SomeFusedLoop arr s))
  , fusedErrorTable :: !(IM.IntMap [ErrorItem])
  }

data FusedStats = FusedStats
  { fstatNTCount :: !Int
  , fstatLoopCount :: !Int
  , fstatProdCount :: !Int
  , fstatPrefixConflictNTs :: !Int
  }
  deriving (Show, Eq)

fusedStats :: FusedGrammar arr s a -> FusedStats
fusedStats FusedGrammar{fusedNTs, fusedLoops} =
  FusedStats
    { fstatNTCount = IM.size fusedNTs
    , fstatLoopCount = IM.size fusedLoops
    , fstatProdCount =
        sum (map countNT (IM.elems fusedNTs))
          + sum (map countLoop (IM.elems fusedLoops))
    , fstatPrefixConflictNTs =
        length [() | SomeFusedNT FusedNT{fntReject} <- IM.elems fusedNTs, fntReject /= RBot]
          + length [() | SomeFusedLoop FusedLoop{floopReject} <- IM.elems fusedLoops, floopReject /= RBot]
    }
 where
  countNT (SomeFusedNT FusedNT{fntProds, fntSkip, fntEps}) =
    length fntProds + (if fntSkip /= RBot then 1 else 0) + (if isJust fntEps then 1 else 0)
  countLoop (SomeFusedLoop FusedLoop{floopProds, floopSkip}) =
    length floopProds + (if floopSkip /= RBot then 1 else 0) + 1

lookupFusedNT :: NTId a -> IM.IntMap (SomeFusedNT arr s) -> FusedNT arr s a
lookupFusedNT nid m = case IM.lookup (unNTId nid) m of
  Just (SomeFusedNT def) -> unsafeCoerce def
  Nothing -> error ("Hasp.Fusion.lookupFusedNT: missing nonterminal #" <> show (unNTId nid))

lookupFusedLoop :: LoopId acc -> IM.IntMap (SomeFusedLoop arr s) -> FusedLoop arr s acc
lookupFusedLoop lid m = case IM.lookup (unLoopId lid) m of
  Just (SomeFusedLoop def) -> unsafeCoerce def
  Nothing -> error ("Hasp.Fusion.lookupFusedLoop: missing loop #" <> show (unLoopId lid))

-- ---------------------------------------------------------------------------
-- Static prefix-conflict analysis
-- ---------------------------------------------------------------------------

{- | Returns 'True' iff some string matched by @rAcc@ is a proper prefix of a
string matched by @rOther@ (or vice versa via overlapping longest-match scan).
When 'False' (as in prefix-free lexers like sexp, json, dyck, csv), @rOther@
can be dropped completely from the fused nonterminal without affecting
longest-match semantics.
-}
hasPrefixConflict :: Regex -> Regex -> Bool
hasPrefixConflict RBot _ = False
hasPrefixConflict _ RBot = False
hasPrefixConflict initAcc initOther = bfs [(initAcc, initOther)] (S.singleton (initAcc, initOther))
 where
  canExtend :: Regex -> Bool
  canExtend RBot = False
  canExtend r =
    any
      (\c -> maybe False (\b -> deriv b r /= RBot) (BSet.firstByte c))
      (charClasses r)

  bfs [] _ = False
  bfs ((rA, rO) : qs) seen
    | rA == RBot || rO == RBot = bfs qs seen
    | nullable rA && canExtend rO = True
    | otherwise =
        let classes = charClassesMany [rA, rO]
            nextStates =
              [ (deriv b rA, deriv b rO)
              | c <- classes
              , Just b <- [BSet.firstByte c]
              ]
            fresh =
              [ st
              | st@(a', o') <- nextStates
              , a' /= RBot
              , o' /= RBot
              , S.notMember st seen
              ]
         in bfs (qs <> fresh) (foldr S.insert seen fresh)

-- ---------------------------------------------------------------------------
-- Lexer-Parser Fusion (flap Fig. 6)
-- ---------------------------------------------------------------------------

{- | Fuse a canonicalized lexer and a normalized DGNF grammar into a token-free
'FusedGrammar' (@flap@ §4).
-}
fuse ::
  forall arr s t a.
  (GShow t, GCompare t) =>
  CanonicalLexer arr s t ->
  DGNF arr t a ->
  FusedGrammar arr s a
fuse CanonicalLexer{canonSkip, canonTokenRules} DGNF{dgnfStart, dgnfNTs, dgnfLoops} =
  let (ntEntries, ntErrs) = unzip $ zipWith fuseNTEntry [0 ..] (IM.toAscList dgnfNTs)
      loopOffset = length ntEntries
      (loopEntries, loopErrs) = unzip $ zipWith fuseLoopEntry [loopOffset ..] (IM.toAscList dgnfLoops)
   in FusedGrammar
        { fusedStart = dgnfStart
        , fusedSkip = canonSkip
        , fusedNTs = IM.fromList ntEntries
        , fusedLoops = IM.fromList loopEntries
        , fusedErrorTable = IM.fromList (ntErrs <> loopErrs)
        }
 where
  fuseTermProds :: [TermProd arr t r] -> ([FusedProd arr s r], S.Set (Some t))
  fuseTermProds terms =
    let acceptedSet = S.fromList [mkSome tok | TermProd tok _ <- terms]
        prods = concatMap inlineTerm terms
     in (prods, acceptedSet)

  inlineTerm :: TermProd arr t r -> [FusedProd arr s r]
  inlineTerm (TermProd expectedTok tailSeq) = mapMaybe (matchRule expectedTok tailSeq) canonTokenRules

  matchRule :: t x -> NTSeq arr x r -> LexRule arr s t -> Maybe (FusedProd arr s r)
  matchRule expectedTok tailSeq (LexRule r act) = case act of
    LexSkip -> Nothing
    LexEmitUnit t' -> case expectedTok `geq` t' of
      Just Refl -> Just (FusedProd r PayloadUnit tailSeq)
      Nothing -> Nothing
    LexEmitConst t' c -> case expectedTok `geq` t' of
      Just Refl -> Just (FusedProd r (PayloadConst c) tailSeq)
      Nothing -> Nothing
    LexEmitSlice t' -> case expectedTok `geq` t' of
      Just Refl -> Just (FusedProd r PayloadSlice tailSeq)
      Nothing -> Nothing
    LexEmitWith t' f -> case expectedTok `geq` t' of
      Just Refl -> Just (FusedProd r (PayloadWith f) tailSeq)
      Nothing -> Nothing
    LexEmitInt t' -> case expectedTok `geq` t' of
      Just Refl -> Just (FusedProd r PayloadInt tailSeq)
      Nothing -> Nothing

  computeReject :: [FusedProd arr s r] -> S.Set (Some t) -> Regex
  computeReject prods acceptedSet =
    let acceptedRs = [r | FusedProd r _ _ <- prods]
        rAcc = rAlts (acceptedRs <> [canonSkip | canonSkip /= RBot])
        rejectedRs =
          [ r
          | LexRule r act <- canonTokenRules
          , not (ruleMatchesSet act acceptedSet)
          , hasPrefixConflict rAcc r
          ]
     in rAlts rejectedRs

  ruleMatchesSet :: LexAction arr s t -> S.Set (Some t) -> Bool
  ruleMatchesSet act s = case act of
    LexSkip -> True
    LexEmitUnit t' -> S.member (mkSome t') s
    LexEmitConst t' _ -> S.member (mkSome t') s
    LexEmitSlice t' -> S.member (mkSome t') s
    LexEmitWith t' _ -> S.member (mkSome t') s
    LexEmitInt t' -> S.member (mkSome t') s

  buildExpected :: Maybe String -> [TermProd arr t r] -> [ErrorItem]
  buildExpected (Just lbl) _ = [LabelItem lbl]
  buildExpected Nothing terms = [TokenItem (showToken (mkSome tok)) | TermProd tok _ <- terms]

  fuseNTEntry :: Int -> (Int, SomeNTDef arr t) -> ((Int, SomeFusedNT arr s), (Int, [ErrorItem]))
  fuseNTEntry errId (nid, SomeNTDef NTDef{ntLabel, ntTerms, ntEps}) =
    let (prods, acceptedSet) = fuseTermProds ntTerms
        rejectR = computeReject prods acceptedSet
        fnt =
          FusedNT
            { fntErrorId = errId
            , fntProds = prods
            , fntSkip = canonSkip
            , fntReject = rejectR
            , fntEps = ntEps
            }
     in ((nid, SomeFusedNT fnt), (errId, buildExpected ntLabel ntTerms))

  fuseLoopEntry :: Int -> (Int, SomeLoopDef arr t) -> ((Int, SomeFusedLoop arr s), (Int, [ErrorItem]))
  fuseLoopEntry errId (lid, SomeLoopDef (LoopDef lbl step terms _)) =
    let (prods, acceptedSet) = fuseTermProds terms
        rejectR = computeReject prods acceptedSet
        floop =
          FusedLoop
            { floopErrorId = errId
            , floopStep = step
            , floopProds = prods
            , floopSkip = canonSkip
            , floopReject = rejectR
            }
     in ((lid, SomeFusedLoop floop), (errId, buildExpected lbl terms))

-- ---------------------------------------------------------------------------
-- Unstaged Fused Interpreter (flap Fig. 9)
-- ---------------------------------------------------------------------------

data ActiveProd s r where
  ActiveProd :: !Regex -> !(FusedPayload (->) s a) -> !(NTSeq (->) a r) -> ActiveProd s r

data BestMatch s r
  = BestNone
  | BestSkip !Int
  | BestReject !Int
  | forall a. BestProd !(FusedPayload (->) s a) !(NTSeq (->) a r) !Int

evalPayload :: FusedPayload (->) ByteString a -> ByteString -> a
evalPayload PayloadUnit _ = ()
evalPayload (PayloadConst f) _ = f ()
evalPayload PayloadSlice slice = slice
evalPayload (PayloadWith f) slice = f slice
evalPayload PayloadInt slice = parseAsciiInt slice

-- | Run a fused grammar on a prefix of a 'ByteString', returning @(result, remainingOffset)@.
interpFused ::
  FusedGrammar (->) ByteString a ->
  ByteString ->
  Either ParseError (a, ByteString)
interpFused fg bs = do
  (val, pos) <- runFusedFrom "<input>" fg bs
  Right (val, BS.drop pos bs)

-- | Run a fused grammar on the full 'ByteString' (consuming trailing 'fusedSkip'
-- whitespace and requiring end-of-input).
interpFusedFull ::
  FusedGrammar (->) ByteString a ->
  ByteString ->
  Either ParseError a
interpFusedFull = interpFusedWithName "<input>"

interpFusedWithName ::
  String ->
  FusedGrammar (->) ByteString a ->
  ByteString ->
  Either ParseError a
interpFusedWithName srcName fg bs = do
  (val, pos) <- runFusedFrom srcName fg bs
  let !endPos = skipTrailing fg.fusedSkip bs pos
  if endPos >= BS.length bs
    then Right val
    else
      Left $
        makeParseError
          srcName
          bs
          endPos
          (Just (UnexpectedByte (BS.index bs endPos)))
          [EndOfInput]

skipTrailing :: Regex -> ByteString -> Int -> Int
skipTrailing RBot _ !pos = pos
skipTrailing skipR bs !start
  | start >= BS.length bs = start
  | otherwise = go skipR Nothing start
 where
  !len = BS.length bs
  go r best !i
    | i >= len = maybe start (skipTrailing skipR bs) best
    | otherwise =
        let !r' = deriv (BS.index bs i) r
         in case r' of
              RBot -> maybe start (skipTrailing skipR bs) best
              _ ->
                let best' = if nullable r' then Just (i + 1) else best
                 in go r' best' (i + 1)

runFusedFrom ::
  String ->
  FusedGrammar (->) ByteString a ->
  ByteString ->
  Either ParseError (a, Int)
runFusedFrom srcName FusedGrammar{fusedStart, fusedNTs, fusedLoops, fusedErrorTable} bs =
  parseNT fusedStart 0
 where
  !len = BS.length bs

  mkErr :: Int -> Int -> ParseError
  mkErr !offset !errId =
    let unexp =
          if offset >= len
            then Just EndOfInput
            else Just (UnexpectedByte (BS.index bs offset))
        exps = IM.findWithDefault [] errId fusedErrorTable
     in makeParseError srcName bs offset unexp exps

  parseNT :: NTId r -> Int -> Either ParseError (r, Int)
  parseNT nid !start =
    let FusedNT{fntErrorId, fntProds, fntSkip, fntReject, fntEps} = lookupFusedNT nid fusedNTs
        initActive = [ActiveProd r p s | FusedProd r p s <- fntProds, r /= RBot]
     in scanNT fntErrorId fntEps nid start initActive fntSkip fntReject BestNone start

  scanNT ::
    Int ->
    Maybe (() -> r) ->
    NTId r ->
    Int ->
    [ActiveProd ByteString r] ->
    Regex ->
    Regex ->
    BestMatch ByteString r ->
    Int ->
    Either ParseError (r, Int)
  scanNT errId mEps nid !start active !skipR !rejR best !i
    | i >= len = finishNT errId mEps nid start best
    | otherwise =
        let !b = BS.index bs i
            active' =
              [ ActiveProd r' p s
              | ActiveProd r p s <- active
              , let !r' = deriv b r
              , r' /= RBot
              ]
            !skipR' = if skipR == RBot then RBot else deriv b skipR
            !rejR' = if rejR == RBot then RBot else deriv b rejR
         in if null active' && skipR' == RBot && rejR' == RBot
              then finishNT errId mEps nid start best
              else
                let best' = updateBest active' skipR' rejR' (i + 1) best
                 in scanNT errId mEps nid start active' skipR' rejR' best' (i + 1)

  finishNT ::
    Int ->
    Maybe (() -> r) ->
    NTId r ->
    Int ->
    BestMatch ByteString r ->
    Either ParseError (r, Int)
  finishNT errId mEps nid !start = \case
    BestSkip endPos -> parseNT nid endPos
    BestProd payload tailSeq endPos ->
      let !slice = BS.take (endPos - start) (BS.drop start bs)
          !val = evalPayload payload slice
       in runSeq tailSeq val endPos
    BestNone -> case mEps of
      Just epsFn -> Right (epsFn (), start)
      Nothing -> Left (mkErr start errId)
    BestReject _ -> case mEps of
      Just epsFn -> Right (epsFn (), start)
      Nothing -> Left (mkErr start errId)

  parseLoop :: LoopId acc -> acc -> Int -> Either ParseError (acc, Int)
  parseLoop lid !acc !start =
    case lookupFusedLoop lid fusedLoops of
      FusedLoop _ step prods skipR rejR ->
        let initActive = [ActiveProd r p s | FusedProd r p s <- prods, r /= RBot]
         in scanLoop lid step acc start initActive skipR rejR BestNone start

  scanLoop ::
    LoopId acc ->
    ((acc, a) -> acc) ->
    acc ->
    Int ->
    [ActiveProd ByteString a] ->
    Regex ->
    Regex ->
    BestMatch ByteString a ->
    Int ->
    Either ParseError (acc, Int)
  scanLoop lid step !acc !start active !skipR !rejR best !i
    | i >= len = finishLoop lid step acc start best
    | otherwise =
        let !b = BS.index bs i
            active' =
              [ ActiveProd r' p s
              | ActiveProd r p s <- active
              , let !r' = deriv b r
              , r' /= RBot
              ]
            !skipR' = if skipR == RBot then RBot else deriv b skipR
            !rejR' = if rejR == RBot then RBot else deriv b rejR
         in if null active' && skipR' == RBot && rejR' == RBot
              then finishLoop lid step acc start best
              else
                let best' = updateBest active' skipR' rejR' (i + 1) best
                 in scanLoop lid step acc start active' skipR' rejR' best' (i + 1)

  finishLoop ::
    LoopId acc ->
    ((acc, a) -> acc) ->
    acc ->
    Int ->
    BestMatch ByteString a ->
    Either ParseError (acc, Int)
  finishLoop lid step !acc !start = \case
    BestSkip endPos -> parseLoop lid acc endPos
    BestProd payload tailSeq endPos -> do
      let !slice = BS.take (endPos - start) (BS.drop start bs)
          !val = evalPayload payload slice
      (item, nextPos) <- runSeq tailSeq val endPos
      parseLoop lid (step (acc, item)) nextPos
    BestNone -> Right (acc, start)
    BestReject _ -> Right (acc, start)

  updateBest ::
    [ActiveProd ByteString r] ->
    Regex ->
    Regex ->
    Int ->
    BestMatch ByteString r ->
    BestMatch ByteString r
  updateBest active !skipR !rejR !endPos prev =
    case findNullableProd active of
      Just (ActiveProd _ p s) -> BestProd p s endPos
      Nothing
        | skipR /= RBot && nullable skipR -> BestSkip endPos
        | rejR /= RBot && nullable rejR -> BestReject endPos
        | otherwise -> prev

  findNullableProd :: [ActiveProd ByteString r] -> Maybe (ActiveProd ByteString r)
  findNullableProd [] = Nothing
  findNullableProd (ap@(ActiveProd r _ _) : rest)
    | nullable r = Just ap
    | otherwise = findNullableProd rest

  runSeq :: NTSeq (->) x r -> x -> Int -> Either ParseError (r, Int)
  runSeq NTNil !v !pos = Right (v, pos)
  runSeq (NTCons nid rest) !v !pos = do
    (x, pos') <- parseNT nid pos
    runSeq rest (v, x) pos'
  runSeq (NTMap f rest) !v !pos = runSeq rest (f v) pos
  runSeq (NTLoop lid rest) !v !pos = do
    (v', pos') <- parseLoop lid v pos
    runSeq rest v' pos'
