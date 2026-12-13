{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

module Hasp.Codegen.Fused (
  CodegenMode (..),
  generateFusedParser,
  generateFusedParserWithName,
  generateFusedPrefixParser,
  generateFusedPrefixParserWithName,
  countFusedStates,
) where

import Control.Monad.State.Strict (StateT, evalStateT, gets, lift, modify')
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import Data.List (maximumBy, partition, sortOn)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import Data.Word (Word8)
import GHC.Exts (Addr#, Int (..), Int#, RuntimeRep, TYPE)
import Hasp.Action (StagedAct (..), applyStaged, ignoresInput)
import Hasp.Backend (InputBackend (..))
import Hasp.DGNF (LoopId, NTId, NTSeq (..), unLoopId, unNTId)
import Hasp.Error (ErrorItem (..), ParseError)
import Hasp.Fusion (
  FusedGrammar (..),
  FusedLoop (..),
  FusedNT (..),
  FusedPayload (..),
  FusedProd (..),
  SomeFusedLoop (..),
  SomeFusedNT (..),
 )
import Hasp.Regex (Regex (..), charClassesMany, deriv, nullable)
import Hasp.Regex.ByteSet (ByteSet)
import qualified Hasp.Regex.ByteSet as BSet
import Hasp.Runtime (ParseRes#, addInt#, buildErrorTable, eqInt#, failDummy, geInt#, inRange#, isAsciiAlpha#, lutLookup#, subInt#)
import Language.Haskell.TH (
  Body (..),
  Clause (..),
  Code,
  Dec (..),
  Exp (..),
  Lit (..),
  Match (..),
  Name,
  Pat (..),
  Q,
  newName,
  unTypeCode,
  unsafeCodeCoerce,
 )
import Language.Haskell.TH.Syntax (liftTyped)

data CodegenMode
  = ModeFull
  | ModePrefix
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Typed Code Q Primitives (all type-checked at library compile time!)
-- ---------------------------------------------------------------------------

intPrimCode :: Int -> Code Q Int#
intPrimCode n = unsafeCodeCoerce (pure (LitE (IntPrimL (fromIntegral n))))

okCode :: Code Q a -> Code Q Int# -> Code Q (ParseRes# a)
okCode val pos = [||let !_v = $$val in (# 0#, $$pos, _v #)||]

failCode :: Code Q Int# -> Code Q Int# -> Code Q (ParseRes# a)
failCode off errId = [||(# addInt# $$errId 1#, $$off, failDummy #)||]

-- | Typed pattern match on @ParseRes# a@ returning @ParseRes# b@.
matchRes ::
  Code Q (ParseRes# a) ->
  (Code Q Int# -> Code Q Int# -> Code Q (ParseRes# b)) ->
  (Code Q a -> Code Q Int# -> Code Q (ParseRes# b)) ->
  Code Q (ParseRes# b)
matchRes res onFail onOk =
  [||
  case $$res of
    (# _fe, _fp, _x #) ->
      case _fe of
        0# -> $$(onOk [||_x||] [||_fp||])
        _ -> $$(onFail [||_fp||] [||subInt# _fe 1#||])
  ||]

-- | Typed pattern match on @ParseRes# a@ discarding the parsed value (for @SFst@).
matchResDiscard ::
  Code Q (ParseRes# a) ->
  (Code Q Int# -> Code Q Int# -> Code Q (ParseRes# b)) ->
  (Code Q Int# -> Code Q (ParseRes# b)) ->
  Code Q (ParseRes# b)
matchResDiscard res onFail onOk =
  [||
  case $$res of
    (# _fe, _fp, _ #) ->
      case _fe of
        0# -> $$(onOk [||_fp||])
        _ -> $$(onFail [||_fp||] [||subInt# _fe 1#||])
  ||]

-- | Typed pattern match on @ParseRes# a@ returning a boxed result @b :: Type@.
matchResBoxed ::
  Code Q (ParseRes# a) ->
  (Code Q Int# -> Code Q Int# -> Code Q b) ->
  (Code Q a -> Code Q Int# -> Code Q b) ->
  Code Q b
matchResBoxed res onFail onOk =
  [||
  case $$res of
    (# _fe, _fp, _x #) ->
      case _fe of
        0# -> $$(onOk [||_x||] [||_fp||])
        _ -> $$(onFail [||_fp||] [||subInt# _fe 1#||])
  ||]

-- ---------------------------------------------------------------------------
-- Typed ErrorItem / ErrorTable Lifting (100% Code Q)
-- ---------------------------------------------------------------------------

liftErrorItem :: ErrorItem -> Code Q ErrorItem
liftErrorItem = \case
  EndOfInput -> [||EndOfInput||]
  UnexpectedByte w -> [||UnexpectedByte $$(liftTyped w)||]
  UnexpectedSlice bs -> [||UnexpectedSlice (BS.pack $$(liftTyped (BS.unpack bs)))||]
  LabelItem s -> [||LabelItem $$(liftTyped s)||]
  TokenItem s -> [||TokenItem $$(liftTyped s)||]

liftListCode :: [Code Q a] -> Code Q [a]
liftListCode = foldr (\x xs -> [||$$x : $$xs||]) [||[]||]

liftErrorTable :: IM.IntMap [ErrorItem] -> Code Q (IM.IntMap [ErrorItem])
liftErrorTable tbl =
  [||
  buildErrorTable
    $$( liftListCode
          [ [||($$(liftTyped k), $$(liftListCode (map liftErrorItem items)))||]
          | (k, items) <- IM.toAscList tbl
          ]
      )
  ||]

-- ---------------------------------------------------------------------------
-- Typed Byte / Range Dispatch (Code Q)
-- ---------------------------------------------------------------------------

emitByteDispatch ::
  forall (rep :: RuntimeRep) (r :: TYPE rep).
  Code Q Int# ->
  [(ByteSet, Code Q r)] ->
  Code Q r ->
  Code Q r
emitByteDispatch bCode branches defaultCode =
  case singletonBrs of
    [] -> rangeDispatch
    _
      | totalSingletons <= 16 ->
          unsafeCodeCoerce $ do
            bExp <- unTypeCode bCode
            defExp <- unTypeCode rangeDispatch
            brMatches <-
              concat
                <$> mapM
                  ( \(bs, brCode) -> do
                      brExp <- unTypeCode brCode
                      pure
                        [ Match (LitP (IntPrimL (fromIntegral w))) (NormalB brExp) []
                        | w <- BSet.toList bs
                        ]
                  )
                  singletonBrs
            pure $ CaseE bExp (brMatches <> [Match WildP (NormalB defExp) []])
      | otherwise ->
          foldr (emitRangeBranch bCode) rangeDispatch singletonBrs
 where
  isSmallSet (bs, _) = all (\(lo, hi) -> hi - lo <= 1) (BSet.toRanges bs)
  (singletonBrs, rangeBrs) = partition isSmallSet branches
  totalSingletons = sum [BSet.size bs | (bs, _) <- singletonBrs]
  rangeDispatch = foldr (emitRangeBranch bCode) defaultCode rangeBrs

emitRangeBranch ::
  forall (rep :: RuntimeRep) (r :: TYPE rep).
  Code Q Int# ->
  (ByteSet, Code Q r) ->
  Code Q r ->
  Code Q r
emitRangeBranch bCode (bs, branchCode) fallbackCode
  | ranges == [(65, 90), (97, 122)] =
      unsafeCodeCoerce $ do
        cond <- unTypeCode [||isAsciiAlpha# $$bCode||]
        brE <- unTypeCode branchCode
        nxE <- unTypeCode fallbackCode
        pure $
          CaseE
            cond
            [ Match (LitP (IntPrimL 1)) (NormalB brE) []
            , Match WildP (NormalB nxE) []
            ]
  | length ranges >= 3 =
      unsafeCodeCoerce $ do
        let lutBytes :: [Word8]
            lutBytes = [if BSet.member w bs then 1 else 0 | w <- [0 .. 255]]
            lutAddrC :: Code Q Addr#
            lutAddrC = unsafeCodeCoerce (pure (LitE (StringPrimL lutBytes)))
        cond <- unTypeCode [||lutLookup# $$lutAddrC $$bCode||]
        brE <- unTypeCode branchCode
        nxE <- unTypeCode fallbackCode
        pure $
          CaseE
            cond
            [ Match (LitP (IntPrimL 1)) (NormalB brE) []
            , Match WildP (NormalB nxE) []
            ]
  | otherwise =
      foldr checkRange fallbackCode ranges
 where
  ranges = BSet.toRanges bs
  checkRange :: (Word8, Word8) -> Code Q r -> Code Q r
  checkRange (lo, hi) nextCode
    | lo == hi =
        unsafeCodeCoerce $ do
          cond <- unTypeCode [||eqInt# $$bCode $$(intPrimCode (fromIntegral lo))||]
          brE <- unTypeCode branchCode
          nxE <- unTypeCode nextCode
          pure $
            CaseE
              cond
              [ Match (LitP (IntPrimL 1)) (NormalB brE) []
              , Match WildP (NormalB nxE) []
              ]
    | otherwise =
        unsafeCodeCoerce $ do
          cond <- unTypeCode [||inRange# $$bCode $$(intPrimCode (fromIntegral lo)) $$(intPrimCode (fromIntegral hi))||]
          brE <- unTypeCode branchCode
          nxE <- unTypeCode nextCode
          pure $
            CaseE
              cond
              [ Match (LitP (IntPrimL 1)) (NormalB brE) []
              , Match WildP (NormalB nxE) []
              ]

-- ---------------------------------------------------------------------------
-- Typed Environment + Isolated Heterogeneous LetRec Boundary
-- ---------------------------------------------------------------------------

data StateOwner
  = OwnerNT !Int
  | OwnerLoop !Int
  | OwnerTrailingSkip
  | OwnerSkip
  deriving (Eq, Ord, Show)

data ContKind
  = ContNone
  | ContSkip
  | ContReject
  | ContProd !Int
  deriving (Eq, Ord, Show)

data StateKey = StateKey
  { skOwner :: !StateOwner
  , skActive :: ![(Int, Regex)]
  , skSkip :: !Regex
  , skReject :: !Regex
  , skCont :: !ContKind
  , skIsEntry :: !Bool
  }
  deriving (Eq, Ord, Show)

data Target
  = TargetFinish
  | TargetInlineFinish !ContKind !Bool
  | TargetCall !StateKey !Bool
  | TargetSkipCall !Regex !Bool
  | TargetScanUInt !Int
  deriving (Eq, Ord, Show)

-- | Typed codegen environment holding buffer primitives & in-scope typed handles.
data CGEnv s a = CGEnv
  { envEnd :: Code Q Int#
  , envReadByte :: Code Q Int# -> Code Q Int#
  , envSlice :: Code Q Int# -> Code Q Int# -> Code Q s
  , envParseInt :: Code Q Int# -> Code Q Int# -> Code Q Int
  , envScanUInt :: Code Q Int# -> Code Q Int# -> Code Q Int# -> Code Q (# Int#, Int# #)
  , envScanUntil :: Code Q Int# -> Code Q Int# -> [Word8] -> Code Q Int#
  , envMatchLit :: Code Q Int# -> Code Q Int# -> [Word8] -> Code Q Int#
  , envGrammar :: FusedGrammar StagedAct s a
  }

data CGState = CGState
  { cgStateNames :: !(M.Map StateKey Name)
  , cgDecls :: ![Dec]
  , cgNextIdx :: !Int
  }

type CGM = StateT CGState Q

-- | Isolated untyped boundary: bind a list of mutually recursive 'FunD's around a typed body.
bindLetRec :: [Dec] -> Code Q r -> Code Q r
bindLetRec decls body = unsafeCodeCoerce (LetE decls <$> unTypeCode body)

-- | Isolated untyped boundary: call a memoized state function by 'Name' at a known result type.
callStateName :: forall (rep :: RuntimeRep) (r :: TYPE rep). Name -> [Q Exp] -> Code Q r
callStateName fnName argQs =
  unsafeCodeCoerce $ do
    args <- sequence argQs
    pure (foldl AppE (VarE fnName) args)

-- | Isolated untyped boundary: wrap a typed state body as a 'FunD' with unboxed parameters.
mkStateFunD ::
  forall acc (rep :: RuntimeRep) (r :: TYPE rep).
  Name ->
  Bool -> -- has strict acc parameter?
  Bool -> -- has separate start# parameter? (False for entry states where start# == i# and OwnerSkip)
  Bool -> -- has r# parameter?
  (Maybe (Code Q acc) -> Code Q Int# -> Maybe (Code Q Int#) -> Code Q Int# -> CGM (Code Q r)) ->
  CGM Dec
mkStateFunD fnName hasAcc hasStart hasR mkBody = do
  mAccName <- if hasAcc then Just <$> lift (newName "_acc") else pure Nothing
  mStartName <- if hasStart then Just <$> lift (newName "_s") else pure Nothing
  mRName <- if hasR then Just <$> lift (newName "_r") else pure Nothing
  iName <- lift (newName "_i")

  let mAccCode = fmap (\n -> unsafeCodeCoerce (pure (VarE n))) mAccName
      iCode = unsafeCodeCoerce (pure (VarE iName))
      startCode = maybe iCode (\n -> unsafeCodeCoerce (pure (VarE n))) mStartName
      mRCode = fmap (\n -> unsafeCodeCoerce (pure (VarE n))) mRName

  bodyCode <- mkBody mAccCode startCode mRCode iCode
  bodyExp <- lift (unTypeCode bodyCode)

  let pats =
        maybe [] (\a -> [BangP (VarP a)]) mAccName
          <> maybe [] (\s -> [VarP s]) mStartName
          <> maybe [] (\r -> [VarP r]) mRName
          <> [VarP iName]
  pure $ FunD fnName [Clause pats (NormalB bodyExp) []]

-- ---------------------------------------------------------------------------
-- Main Entry Points
-- ---------------------------------------------------------------------------

generateFusedParser ::
  InputBackend s ->
  CodegenMode ->
  FusedGrammar StagedAct s a ->
  Code Q (s -> Either ParseError a)
generateFusedParser backend ModeFull fg =
  generateFusedParserWithName backend "<input>" fg
generateFusedParser _ ModePrefix _ =
  error "generateFusedParser: use generateFusedPrefixParser for ModePrefix"

generateFusedParserWithName ::
  forall s a.
  InputBackend s ->
  String ->
  FusedGrammar StagedAct s a ->
  Code Q (s -> Either ParseError a)
generateFusedParserWithName InputBackend{..} srcName fg =
  [||
  let errTable = $$(liftErrorTable fg.fusedErrorTable)
   in \inp ->
        $$( backendWithBuf [||inp||] $ \ownerCode bufCode baseStartCode endCode ->
              unsafeCodeCoerce $ do
                let env =
                      CGEnv
                        { envEnd = endCode
                        , envReadByte = backendReadByte bufCode
                        , envSlice = backendSlice ownerCode
                        , envParseInt = backendParseInt bufCode
                        , envScanUInt = backendScanUInt bufCode
                        , envScanUntil = backendScanUntil bufCode
                        , envMatchLit = backendMatchLit bufCode
                        , envGrammar = fg
                        }
                (startFn, mSkipFn, decls) <- flip evalStateT (CGState M.empty [] 0) $ do
                  sFn <- ensureNTEntry env (unNTId fg.fusedStart)
                  mSk <-
                    if fg.fusedSkip /= RBot
                      then Just <$> ensureTrailingSkipEntry env
                      else pure Nothing
                  ds <- gets (reverse . cgDecls)
                  pure (sFn, mSk, ds)

                let startCall :: Code Q (ParseRes# a)
                    startCall = callStateName startFn [unTypeCode baseStartCode]

                    checkEof :: Code Q a -> Code Q Int# -> Code Q (Either ParseError a)
                    checkEof valC posC =
                      [||
                      case geInt# $$posC $$endCode of
                        1# -> Right $$valC
                        _ -> Left $$(backendColdTrailingError (liftTyped srcName) ownerCode baseStartCode posC)
                      ||]

                    onSuccess :: Code Q a -> Code Q Int# -> Code Q (Either ParseError a)
                    onSuccess valC posC = case mSkipFn of
                      Nothing -> checkEof valC posC
                      Just skipFn ->
                        let skipCall :: Code Q Int#
                            skipCall = callStateName skipFn [unTypeCode posC]
                         in [||
                            case $$skipCall of
                              finalPos -> $$(checkEof valC [||finalPos||])
                            ||]

                    body :: Code Q (Either ParseError a)
                    body =
                      bindLetRec
                        decls
                        ( matchResBoxed
                            startCall
                            (\fo fe -> [||Left $$(backendColdError (liftTyped srcName) ownerCode baseStartCode fo fe [||errTable||])||])
                            onSuccess
                        )
                unTypeCode body
          )
  ||]

generateFusedPrefixParser ::
  forall s a.
  InputBackend s ->
  FusedGrammar StagedAct s a ->
  Code Q (s -> Either ParseError (a, s))
generateFusedPrefixParser backend = generateFusedPrefixParserWithName backend "<input>"

generateFusedPrefixParserWithName ::
  forall s a.
  InputBackend s ->
  String ->
  FusedGrammar StagedAct s a ->
  Code Q (s -> Either ParseError (a, s))
generateFusedPrefixParserWithName InputBackend{..} srcName fg =
  [||
  let errTable = $$(liftErrorTable fg.fusedErrorTable)
   in \inp ->
        $$( backendWithBuf [||inp||] $ \ownerCode bufCode baseStartCode endCode ->
              unsafeCodeCoerce $ do
                let env =
                      CGEnv
                        { envEnd = endCode
                        , envReadByte = backendReadByte bufCode
                        , envSlice = backendSlice ownerCode
                        , envParseInt = backendParseInt bufCode
                        , envScanUInt = backendScanUInt bufCode
                        , envScanUntil = backendScanUntil bufCode
                        , envMatchLit = backendMatchLit bufCode
                        , envGrammar = fg
                        }
                (startFn, decls) <- flip evalStateT (CGState M.empty [] 0) $ do
                  sFn <- ensureNTEntry env (unNTId fg.fusedStart)
                  ds <- gets (reverse . cgDecls)
                  pure (sFn, ds)

                let startCall :: Code Q (ParseRes# a)
                    startCall = callStateName startFn [unTypeCode baseStartCode]
                    body :: Code Q (Either ParseError (a, s))
                    body =
                      bindLetRec
                        decls
                        ( matchResBoxed
                            startCall
                            (\fo fe -> [||Left $$(backendColdError (liftTyped srcName) ownerCode baseStartCode fo fe [||errTable||])||])
                            (\v p -> [||Right ($$v, $$(backendDrop ownerCode p endCode))||])
                        )
                unTypeCode body
          )
  ||]

-- | Count how many mutually recursive state functions codegen produces for a fused grammar.
countFusedStates :: InputBackend s -> FusedGrammar StagedAct s a -> Q Int
countFusedStates InputBackend{..} fg = do
  ownerName <- newName "_owner"
  bufName <- newName "_buf"
  endName <- newName "_end"
  let ownerCode = unsafeCodeCoerce (pure (VarE ownerName))
      bufCode = unsafeCodeCoerce (pure (VarE bufName))
      env =
        CGEnv
          { envEnd = unsafeCodeCoerce (pure (VarE endName))
          , envReadByte = backendReadByte bufCode
          , envSlice = backendSlice ownerCode
          , envParseInt = backendParseInt bufCode
          , envScanUInt = backendScanUInt bufCode
          , envScanUntil = backendScanUntil bufCode
          , envMatchLit = backendMatchLit bufCode
          , envGrammar = fg
          }
  flip evalStateT (CGState M.empty [] 0) $ do
    _ <- ensureNTEntry env (unNTId fg.fusedStart)
    gets (M.size . cgStateNames)

-- ---------------------------------------------------------------------------
-- Analysis Helpers
-- ---------------------------------------------------------------------------

seqIgnoresInput :: NTSeq StagedAct a r -> Bool
seqIgnoresInput = \case
  NTNil -> False
  NTCons _ (NTMap SSnd _) -> True
  NTCons _ _ -> False
  NTMap act rest -> ignoresInput act || seqIgnoresInput rest
  NTLoop _ _ -> False

hasNextStep :: [(Int, Regex)] -> Regex -> Regex -> Bool
hasNextStep active skipR rejR =
  let allRs = map snd active <> [skipR | skipR /= RBot] <> [rejR | rejR /= RBot]
      classes = charClassesMany allRs
   in any
        ( \c -> case BSet.firstByte c of
            Nothing -> False
            Just b -> any (\r -> deriv b r /= RBot) allRs
        )
        classes

contNeedsR :: ContKind -> Bool
contNeedsR = \case
  ContNone -> False
  ContReject -> False
  ContSkip -> True
  ContProd _ -> True

digitByteSet :: ByteSet
digitByteSet = BSet.range 48 57

digitRegex :: Regex
digitRegex = RSet digitByteSet

isScanUIntProd :: forall s a. CGEnv s a -> StateOwner -> Int -> Bool
isScanUIntProd env owner pIdx = case owner of
  OwnerNT nid -> case IM.lookup nid env.envGrammar.fusedNTs of
    Just (SomeFusedNT FusedNT{fntProds}) -> checkProds fntProds
    Nothing -> False
  OwnerLoop lid -> case IM.lookup lid env.envGrammar.fusedLoops of
    Just (SomeFusedLoop (FusedLoop _ _ prods _ _)) -> checkProds prods
    Nothing -> False
  _ -> False
 where
  checkProds :: forall r. [FusedProd StagedAct s r] -> Bool
  checkProds ps = case drop pIdx ps of
    (FusedProd _ PayloadInt tailSeq : _) -> not (seqIgnoresInput tailSeq)
    _ -> False

-- ---------------------------------------------------------------------------
-- Memoized State Entry & Emission (Typed Bodies!)
-- ---------------------------------------------------------------------------

ensureNTEntry :: CGEnv s a -> Int -> CGM Name
ensureNTEntry env nid =
  case IM.lookup nid env.envGrammar.fusedNTs of
    Nothing -> error ("Hasp.Codegen.Fused: missing NT #" <> show nid)
    Just (SomeFusedNT FusedNT{fntProds, fntSkip, fntReject}) ->
      let initActive = [(idx, r) | (idx, FusedProd r _ _) <- zip [0 ..] fntProds, r /= RBot]
       in ensureState env (StateKey (OwnerNT nid) initActive fntSkip fntReject ContNone True)

ensureLoopEntry :: CGEnv s a -> Int -> CGM Name
ensureLoopEntry env lid =
  case IM.lookup lid env.envGrammar.fusedLoops of
    Nothing -> error ("Hasp.Codegen.Fused: missing Loop #" <> show lid)
    Just (SomeFusedLoop (FusedLoop _ _ prods skipR rejR)) ->
      let initActive = [(idx, r) | (idx, FusedProd r _ _) <- zip [0 ..] prods, r /= RBot]
       in ensureState env (StateKey (OwnerLoop lid) initActive skipR rejR ContNone True)

ensureTrailingSkipEntry :: CGEnv s a -> CGM Name
ensureTrailingSkipEntry env =
  ensureState env (StateKey OwnerTrailingSkip [] env.envGrammar.fusedSkip RBot ContNone True)

ensureSkipState :: CGEnv s a -> Regex -> CGM Name
ensureSkipState env skipR =
  ensureState env (StateKey OwnerSkip [] skipR RBot ContSkip False)

ensureState :: CGEnv s a -> StateKey -> CGM Name
ensureState env sk = do
  mExisting <- gets (M.lookup sk . cgStateNames)
  case mExisting of
    Just existingName -> pure existingName
    Nothing -> do
      idx <- gets cgNextIdx
      let prefix = case sk.skOwner of
            OwnerNT nid -> "nt" <> show nid <> "_s" <> show idx
            OwnerLoop lid -> "loop" <> show lid <> "_s" <> show idx
            OwnerTrailingSkip -> "tskip_s" <> show idx
            OwnerSkip -> "skip_s" <> show idx
      fnName <- lift (newName prefix)
      modify' $ \st ->
        st
          { cgStateNames = M.insert sk fnName st.cgStateNames
          , cgNextIdx = idx + 1
          }
      let hasStart = not sk.skIsEntry && sk.skOwner /= OwnerSkip
      bodyDecl <- case sk.skOwner of
        OwnerSkip ->
          mkStateFunD fnName False False True $ \_ _ mRC iC ->
            emitStateBody
              env
              sk
              (maybe iC id mRC)
              iC
              (\_ r' -> pure r')
              (\nextKey r' nextI -> do
                nFn <- ensureState env nextKey
                pure $ callStateName nFn [unTypeCode r', unTypeCode nextI]
              )
              (\_ _ _ -> error "Hasp.Codegen.Fused: unexpected TargetSkipCall inside OwnerSkip")
              (\_ _ _ -> error "Hasp.Codegen.Fused: unexpected TargetScanUInt inside OwnerSkip")
        OwnerTrailingSkip ->
          mkStateFunD fnName False hasStart (contNeedsR sk.skCont) $ \_ startC mRC iC ->
            emitStateBody
              env
              sk
              (maybe startC id mRC)
              iC
              (\cont' r' -> emitTrailingSkipFinish env cont' startC r')
              (\nextKey r' nextI -> do
                nFn <- ensureState env nextKey
                pure $
                  callStateName
                    nFn
                    ([unTypeCode startC] <> [unTypeCode r' | contNeedsR nextKey.skCont] <> [unTypeCode nextI])
              )
              (\skipR' r' nextI -> do
                sFn <- ensureSkipState env skipR'
                skipEntry <- ensureTrailingSkipEntry env
                let skipCall :: Code Q Int#
                    skipCall = callStateName sFn [unTypeCode r', unTypeCode nextI]
                pure [||case $$skipCall of _sp -> $$(callStateName skipEntry [unTypeCode [||_sp||]])||]
              )
              (\_ _ _ -> error "Hasp.Codegen.Fused: unexpected TargetScanUInt inside OwnerTrailingSkip")
        OwnerNT nid ->
          case IM.lookup nid env.envGrammar.fusedNTs of
            Nothing -> error ("Hasp.Codegen.Fused: missing NT #" <> show nid)
            Just (SomeFusedNT fnt) ->
              mkStateFunD fnName False hasStart (contNeedsR sk.skCont) $ \_ startC mRC iC ->
                emitStateBody
                  env
                  sk
                  (maybe startC id mRC)
                  iC
                  (\cont' r' -> emitNTFinish env nid fnt cont' startC r')
                  (\nextKey r' nextI -> do
                    nFn <- ensureState env nextKey
                    pure $
                      callStateName
                        nFn
                        ([unTypeCode startC] <> [unTypeCode r' | contNeedsR nextKey.skCont] <> [unTypeCode nextI])
                  )
                  (\skipR' r' nextI -> do
                    sFn <- ensureSkipState env skipR'
                    entryFn <- ensureNTEntry env nid
                    let skipCall :: Code Q Int#
                        skipCall = callStateName sFn [unTypeCode r', unTypeCode nextI]
                    pure [||case $$skipCall of _sp -> $$(callStateName entryFn [unTypeCode [||_sp||]])||]
                  )
                  (\pIdx bCode nextI -> emitNTScanUInt env fnt pIdx bCode nextI)
        OwnerLoop lid ->
          case IM.lookup lid env.envGrammar.fusedLoops of
            Nothing -> error ("Hasp.Codegen.Fused: missing Loop #" <> show lid)
            Just (SomeFusedLoop floop) ->
              mkStateFunD fnName True hasStart (contNeedsR sk.skCont) $ \mAccC startC mRC iC ->
                case mAccC of
                  Nothing -> error "Hasp.Codegen.Fused: missing acc for OwnerLoop"
                  Just accC ->
                    emitStateBody
                      env
                      sk
                      (maybe startC id mRC)
                      iC
                      (\cont' r' -> emitLoopFinish env lid floop cont' accC startC r')
                      (\nextKey r' nextI -> do
                        nFn <- ensureState env nextKey
                        pure $
                          callStateName
                            nFn
                            ( [unTypeCode accC, unTypeCode startC]
                                <> [unTypeCode r' | contNeedsR nextKey.skCont]
                                <> [unTypeCode nextI]
                            )
                      )
                      (\skipR' r' nextI -> do
                        sFn <- ensureSkipState env skipR'
                        entryFn <- ensureLoopEntry env lid
                        let skipCall :: Code Q Int#
                            skipCall = callStateName sFn [unTypeCode r', unTypeCode nextI]
                        pure [||case $$skipCall of _sp -> $$(callStateName entryFn [unTypeCode accC, unTypeCode [||_sp||]])||]
                      )
                      (\pIdx bCode nextI -> emitLoopScanUInt env lid floop pIdx accC bCode nextI)
      modify' $ \st -> st{cgDecls = bodyDecl : st.cgDecls}
      pure fnName

-- | Fully typed state body generator parameterized over finish, call, skip, and scanUInt builders.
extractLiteralPrefix :: Regex -> ([Word8], Regex)
extractLiteralPrefix = go 0 []
 where
  go :: Int -> [Word8] -> Regex -> ([Word8], Regex)
  go 8 acc r = (reverse acc, r)
  go _ acc (RSet bs) = case BSet.toList bs of
    [b] -> (reverse (b : acc), REps)
    _ -> (reverse acc, RSet bs)
  go n acc (RSeq (RSet bs) rest) = case BSet.toList bs of
    [b] -> go (n + 1) (b : acc) rest
    _ -> (reverse acc, RSeq (RSet bs) rest)
  go _ acc r = (reverse acc, r)

emitStateBody ::
  forall s a (repR :: RuntimeRep) (r :: TYPE repR).
  CGEnv s a ->
  StateKey ->
  Code Q Int# -> -- curR#
  Code Q Int# -> -- i#
  (ContKind -> Code Q Int# -> CGM (Code Q r)) ->
  (StateKey -> Code Q Int# -> Code Q Int# -> CGM (Code Q r)) ->
  (Regex -> Code Q Int# -> Code Q Int# -> CGM (Code Q r)) ->
  (Int -> Code Q Int# -> Code Q Int# -> CGM (Code Q r)) ->
  CGM (Code Q r)
emitStateBody env sk curRC iC onFinish onCall onSkipCall onScanUInt = do
  let mFastLit = case sk.skActive of
        [(pIdx, r)]
          | sk.skSkip == RBot
              && sk.skReject == RBot
              && not (nullable r) ->
              case extractLiteralPrefix r of
                (pfx, rest) | length pfx >= 2 -> Just (pIdx, pfx, rest)
                _ -> Nothing
        _ -> Nothing
  case mFastLit of
    Just (pIdx, pfx, rest) -> do
      let k = length pfx
          afterI = [||addInt# $$iC $$(intPrimCode k)||]
      failC <- onFinish sk.skCont curRC
      okC <- case rest of
        REps -> onFinish (ContProd pIdx) afterI
        _ ->
          let (cont', updR) =
                if nullable rest
                  then (ContProd pIdx, True)
                  else (sk.skCont, False)
              rAfter = if updR then afterI else curRC
           in if not (hasNextStep [(pIdx, rest)] RBot RBot)
                then onFinish cont' rAfter
                else
                  onCall
                    StateKey
                      { skOwner = sk.skOwner
                      , skActive = [(pIdx, rest)]
                      , skSkip = RBot
                      , skReject = RBot
                      , skCont = cont'
                      , skIsEntry = False
                      }
                    rAfter
                    afterI
      pure $
        unsafeCodeCoerce $ do
          condE <- unTypeCode (env.envMatchLit iC env.envEnd pfx)
          okE <- unTypeCode okC
          failE <- unTypeCode failC
          pure $
            CaseE
              condE
              [ Match (LitP (IntPrimL 1)) (NormalB okE) []
              , Match WildP (NormalB failE) []
              ]
    Nothing -> emitStateBodyNormal env sk curRC iC onFinish onCall onSkipCall onScanUInt

emitStateBodyNormal ::
  forall s a (repR :: RuntimeRep) (r :: TYPE repR).
  CGEnv s a ->
  StateKey ->
  Code Q Int# -> -- curR#
  Code Q Int# -> -- i#
  (ContKind -> Code Q Int# -> CGM (Code Q r)) ->
  (StateKey -> Code Q Int# -> Code Q Int# -> CGM (Code Q r)) ->
  (Regex -> Code Q Int# -> Code Q Int# -> CGM (Code Q r)) ->
  (Int -> Code Q Int# -> Code Q Int# -> CGM (Code Q r)) ->
  CGM (Code Q r)
emitStateBodyNormal env sk curRC iC onFinish onCall onSkipCall onScanUInt = do
  let allRs =
        map snd sk.skActive
          <> [sk.skSkip | sk.skSkip /= RBot]
          <> [sk.skReject | sk.skReject /= RBot]
      classes = charClassesMany allRs
      classTargets = map (classifyClass env sk) classes
      grouped = M.toList $ M.fromListWith BSet.union [(t, cls) | (cls, t) <- classTargets]

      -- Detect a high-coverage direct self-loop (1..4 stop bytes) for 64-bit SWAR scanning.
      mSelfLoop :: Maybe (Target, Bool, [Word8])
      mSelfLoop =
        case [ (t, updR, BSet.toList (BSet.complement bs))
             | (t@(TargetCall nextKey updR), bs) <- grouped
             , nextKey == sk
             , let stopCount = 256 - BSet.size bs
             , stopCount >= 1 && stopCount <= 4
             ] of
          [hit] -> Just hit
          _ -> Nothing

      emitDispatchAt :: Code Q Int# -> Code Q Int# -> [(Target, ByteSet)] -> CGM (Code Q r)
      emitDispatchAt rAt iAt branches = do
        let nextIAt = [||addInt# $$iAt 1#||]
        eofC <- onFinish sk.skCont rAt
        let emitT :: Code Q Int# -> Target -> CGM (Code Q r)
            emitT bCode = \case
              TargetFinish -> pure eofC
              TargetInlineFinish newCont updR -> onFinish newCont (if updR then nextIAt else rAt)
              TargetCall nextKey updR -> onCall nextKey (if updR then nextIAt else rAt) nextIAt
              TargetSkipCall skipR' updR -> onSkipCall skipR' (if updR then nextIAt else rAt) nextIAt
              TargetScanUInt pIdx -> onScanUInt pIdx bCode nextIAt
        dispatchC <- case branches of
          [] -> pure eofC
          [(singleTarget, _)] -> emitT (env.envReadByte iAt) singleTarget
          _ -> do
            let score (t, bs) = (BSet.size bs, t == TargetFinish)
                (defaultTarget, _) = maximumBy (comparing score) branches
                explicitBranches =
                  sortOn (\(_, bs) -> BSet.firstByte bs)
                    [(t, bs) | (t, bs) <- branches, t /= defaultTarget]
            bName <- lift (newName "_b")
            let bCode = unsafeCodeCoerce (pure (VarE bName))
            defaultC <- emitT bCode defaultTarget
            branchCodes <- mapM (\(t, bs) -> (bs,) <$> emitT bCode t) explicitBranches
            pure $
              unsafeCodeCoerce $ do
                bReadExp <- unTypeCode (env.envReadByte iAt)
                bodyExp <- unTypeCode (emitByteDispatch bCode branchCodes defaultC)
                pure $ LetE [ValD (VarP bName) (NormalB bReadExp) []] bodyExp
        pure $
          unsafeCodeCoerce $ do
            condE <- unTypeCode [||geInt# $$iAt $$(env.envEnd)||]
            eofE <- unTypeCode eofC
            dispE <- unTypeCode dispatchC
            pure $
              CaseE
                condE
                [ Match (LitP (IntPrimL 1)) (NormalB eofE) []
                , Match WildP (NormalB dispE) []
                ]

  case mSelfLoop of
    Just (selfT, updR, stopBytes) -> do
      siName <- lift (newName "_si")
      let siC = unsafeCodeCoerce (pure (VarE siName))
          curRC' = if updR then siC else curRC
          remaining = [(t, bs) | (t, bs) <- grouped, t /= selfT]
      bodyC <- emitDispatchAt curRC' siC remaining
      let scanC = env.envScanUntil iC env.envEnd stopBytes
      pure $
        unsafeCodeCoerce $ do
          scanE <- unTypeCode scanC
          bodyE <- unTypeCode bodyC
          pure $ CaseE scanE [Match (VarP siName) (NormalB bodyE) []]
    Nothing ->
      emitDispatchAt curRC iC grouped

classifyClass :: CGEnv s a -> StateKey -> ByteSet -> (ByteSet, Target)
classifyClass env sk cls =
  case BSet.firstByte cls of
    Nothing -> (cls, TargetFinish)
    Just b ->
      let active' =
            [ (pIdx, d)
            | (pIdx, r) <- sk.skActive
            , let !d = deriv b r
            , d /= RBot
            ]
          !skipR' = if sk.skSkip == RBot then RBot else deriv b sk.skSkip
          !rejR' = if sk.skReject == RBot then RBot else deriv b sk.skReject
       in if null active' && skipR' == RBot && rejR' == RBot
            then (cls, TargetFinish)
            else
              let (cont', updatedR) = case [pIdx | (pIdx, r') <- active', nullable r'] of
                    (pIdx : _) -> (ContProd pIdx, True)
                    []
                      | skipR' /= RBot && nullable skipR' -> (ContSkip, True)
                      | rejR' /= RBot && nullable rejR' -> (ContReject, False)
                      | otherwise -> (sk.skCont, False)
               in case active' of
                    [(pIdx, RStar r1)]
                      | sk.skIsEntry
                          && r1 == digitRegex
                          && skipR' == RBot
                          && rejR' == RBot
                          && cont' == ContProd pIdx
                          && BSet.isSubsetOf cls digitByteSet
                          && isScanUIntProd env sk.skOwner pIdx ->
                          (cls, TargetScanUInt pIdx)
                    _
                      | not (hasNextStep active' skipR' rejR') ->
                          (cls, TargetInlineFinish cont' updatedR)
                      | sk.skOwner /= OwnerSkip
                          && null active'
                          && skipR' /= RBot
                          && rejR' == RBot
                          && cont' == ContSkip ->
                          (cls, TargetSkipCall skipR' updatedR)
                      | otherwise ->
                          let nextKey =
                                StateKey
                                  { skOwner = sk.skOwner
                                  , skActive = active'
                                  , skSkip = skipR'
                                  , skReject = rejR'
                                  , skCont = cont'
                                  , skIsEntry = False
                                  }
                           in (cls, TargetCall nextKey updatedR)

-- ---------------------------------------------------------------------------
-- Typed Finish Handlers & NTSeq Emission (100% Code Q!)
-- ---------------------------------------------------------------------------

emitTrailingSkipFinish ::
  CGEnv s a ->
  ContKind ->
  Code Q Int# ->
  Code Q Int# ->
  CGM (Code Q Int#)
emitTrailingSkipFinish env cont startC endPosC = case cont of
  ContSkip -> do
    skipEntry <- ensureTrailingSkipEntry env
    pure $ callStateName skipEntry [unTypeCode endPosC]
  _ -> pure startC

emitNTFinish ::
  CGEnv s a ->
  Int ->
  FusedNT StagedAct s r ->
  ContKind ->
  Code Q Int# ->
  Code Q Int# ->
  CGM (Code Q (ParseRes# r))
emitNTFinish env nid FusedNT{fntErrorId, fntProds, fntEps} cont startC endPosC =
  case cont of
    ContSkip -> do
      entryFn <- ensureNTEntry env nid
      pure $ callStateName entryFn [unTypeCode endPosC]
    ContNone -> pure (emitEpsOrFail fntErrorId fntEps)
    ContReject -> pure (emitEpsOrFail fntErrorId fntEps)
    ContProd pIdx ->
      case drop pIdx fntProds of
        (FusedProd _ payload tailSeq : _) ->
          let tokValC = emitPayload env payload (seqIgnoresInput tailSeq) startC endPosC
           in emitNTSeq env tailSeq tokValC endPosC
        [] -> error ("Hasp.Codegen.Fused: out-of-bounds prod index " <> show pIdx)
 where
  emitEpsOrFail errId = \case
    Nothing -> failCode startC (intPrimCode errId)
    Just epsAct -> okCode (applyStaged epsAct [||()||]) startC

emitNTScanUInt ::
  CGEnv s a ->
  FusedNT StagedAct s r ->
  Int ->
  Code Q Int# ->
  Code Q Int# ->
  CGM (Code Q (ParseRes# r))
emitNTScanUInt env FusedNT{fntProds} pIdx bCode nextIC =
  case drop pIdx fntProds of
    (FusedProd _ PayloadInt tailSeq : _) -> do
      uvalName <- lift (newName "_uval")
      uendName <- lift (newName "_uend")
      let uvalC :: Code Q Int
          uvalC = [||I# $$(unsafeCodeCoerce (pure (VarE uvalName)))||]
          uendC :: Code Q Int#
          uendC = unsafeCodeCoerce (pure (VarE uendName))
      bodyC <- emitNTSeq env tailSeq uvalC uendC
      let scanC = env.envScanUInt [||subInt# $$bCode 48#||] nextIC env.envEnd
      pure $
        unsafeCodeCoerce $ do
          scanE <- unTypeCode scanC
          bodyE <- unTypeCode bodyC
          pure $ CaseE scanE [Match (UnboxedTupP [VarP uvalName, VarP uendName]) (NormalB bodyE) []]
    _ -> error ("Hasp.Codegen.Fused: TargetScanUInt on non-PayloadInt prod " <> show pIdx)

emitLoopFinish ::
  CGEnv s a ->
  Int ->
  FusedLoop StagedAct s acc ->
  ContKind ->
  Code Q acc ->
  Code Q Int# ->
  Code Q Int# ->
  CGM (Code Q (ParseRes# acc))
emitLoopFinish env lid (FusedLoop _ stepAct prods _ _) cont accC startC endPosC =
  case cont of
    ContSkip -> do
      entryFn <- ensureLoopEntry env lid
      pure $ callStateName entryFn [unTypeCode accC, unTypeCode endPosC]
    ContNone -> pure (okCode accC startC)
    ContReject -> pure (okCode accC startC)
    ContProd pIdx ->
      case drop pIdx prods of
        (FusedProd _ payload tailSeq : _) -> do
          let tokValC = emitPayload env payload (seqIgnoresInput tailSeq) startC endPosC
          seqC <- emitNTSeq env tailSeq tokValC endPosC
          entryFn <- ensureLoopEntry env lid
          pure $
            matchRes
              seqC
              failCode
              ( \itemC nextPosC ->
                  let nextAccC = applyStaged stepAct [||($$accC, $$itemC)||]
                   in [||let !_na = $$nextAccC in $$(callStateName entryFn [unTypeCode [||_na||], unTypeCode nextPosC])||]
              )
        [] -> error ("Hasp.Codegen.Fused: out-of-bounds loop prod index " <> show pIdx)

emitLoopScanUInt ::
  CGEnv s a ->
  Int ->
  FusedLoop StagedAct s acc ->
  Int ->
  Code Q acc ->
  Code Q Int# ->
  Code Q Int# ->
  CGM (Code Q (ParseRes# acc))
emitLoopScanUInt env lid (FusedLoop _ stepAct prods _ _) pIdx accC bCode nextIC =
  case drop pIdx prods of
    (FusedProd _ PayloadInt tailSeq : _) -> do
      uvalName <- lift (newName "_uval")
      uendName <- lift (newName "_uend")
      let uvalC :: Code Q Int
          uvalC = [||I# $$(unsafeCodeCoerce (pure (VarE uvalName)))||]
          uendC :: Code Q Int#
          uendC = unsafeCodeCoerce (pure (VarE uendName))
      seqC <- emitNTSeq env tailSeq uvalC uendC
      entryFn <- ensureLoopEntry env lid
      let bodyC =
            matchRes
              seqC
              failCode
              ( \itemC nextPosC ->
                  let nextAccC = applyStaged stepAct [||($$accC, $$itemC)||]
                   in [||let !_na = $$nextAccC in $$(callStateName entryFn [unTypeCode [||_na||], unTypeCode nextPosC])||]
              )
          scanC = env.envScanUInt [||subInt# $$bCode 48#||] nextIC env.envEnd
      pure $
        unsafeCodeCoerce $ do
          scanE <- unTypeCode scanC
          bodyE <- unTypeCode bodyC
          pure $ CaseE scanE [Match (UnboxedTupP [VarP uvalName, VarP uendName]) (NormalB bodyE) []]
    _ -> error ("Hasp.Codegen.Fused: TargetScanUInt on non-PayloadInt loop prod " <> show pIdx)

-- | 100% typed payload extraction (with dead-payload optimization).
emitPayload ::
  CGEnv s a ->
  FusedPayload StagedAct s x ->
  Bool -> -- True when downstream NTSeq statically ignores x
  Code Q Int# ->
  Code Q Int# ->
  Code Q x
emitPayload env payload ignored startC endPosC
  | ignored = [||error "unreachable dead payload"||]
  | otherwise = case payload of
      PayloadUnit -> [||()||]
      PayloadConst c -> applyStaged c [||()||]
      PayloadSlice -> env.envSlice startC endPosC
      PayloadWith f -> applyStaged f (env.envSlice startC endPosC)
      PayloadInt -> env.envParseInt startC endPosC

-- | 100% typed 'NTSeq' codegen preserving @x@ and @r@ statically!
emitNTSeq ::
  CGEnv s a ->
  NTSeq StagedAct x r ->
  Code Q x ->
  Code Q Int# ->
  CGM (Code Q (ParseRes# r))
emitNTSeq env seq0 valC posC = case seq0 of
  NTNil -> pure (okCode valC posC)
  -- Tail-call optimization: `tok *>> nt` -> direct tail call
  NTCons nid (NTMap SSnd NTNil) -> do
    ntFn <- ensureNTEntry env (unNTId nid)
    pure $ callStateName ntFn [unTypeCode posC]
  -- Tail-call optimization: `NTLoop lid NTNil` -> direct tail call
  NTLoop lid NTNil -> do
    loopFn <- ensureLoopEntry env (unLoopId lid)
    pure $ callStateName loopFn [unTypeCode valC, unTypeCode posC]
  -- Discard incoming value immediately when followed by SSnd (zero tuple!)
  NTCons nid (NTMap SSnd rest) -> do
    ntFn <- ensureNTEntry env (unNTId nid)
    let callC = callNT nid ntFn posC
    pure . matchRes callC failCode =<< do
      -- Emit continuation parameterized by child result and position
      xName <- lift (newName "_x")
      pName <- lift (newName "_p")
      contC <- emitNTSeq env rest (unsafeCodeCoerce (pure (VarE xName))) (unsafeCodeCoerce (pure (VarE pName)))
      pure $ \xC pC ->
        unsafeCodeCoerce $ do
          xE <- unTypeCode xC
          pE <- unTypeCode pC
          cE <- unTypeCode contC
          pure $ LetE [ValD (VarP xName) (NormalB xE) [], ValD (VarP pName) (NormalB pE) []] cE
  -- Discard child result immediately when followed by SFst (e.g. `p <<* tok RP`)
  NTCons nid (NTMap SFst rest) -> do
    ntFn <- ensureNTEntry env (unNTId nid)
    let callC = callNT nid ntFn posC
    pName <- lift (newName "_p")
    contC <- emitNTSeq env rest valC (unsafeCodeCoerce (pure (VarE pName)))
    pure $
      matchResDiscard callC failCode $ \pC ->
        unsafeCodeCoerce $ do
          pE <- unTypeCode pC
          cE <- unTypeCode contC
          pure $ LetE [ValD (VarP pName) (NormalB pE) []] cE
  NTCons nid rest -> do
    ntFn <- ensureNTEntry env (unNTId nid)
    let callC = callNT nid ntFn posC
    xName <- lift (newName "_x")
    pName <- lift (newName "_p")
    contC <- emitNTSeq env rest [||($$valC, $$(unsafeCodeCoerce (pure (VarE xName))))||] (unsafeCodeCoerce (pure (VarE pName)))
    pure $
      matchRes callC failCode $ \xC pC ->
        unsafeCodeCoerce $ do
          xE <- unTypeCode xC
          pE <- unTypeCode pC
          cE <- unTypeCode contC
          pure $ LetE [ValD (VarP xName) (NormalB xE) [], ValD (VarP pName) (NormalB pE) []] cE
  NTMap act rest ->
    emitNTSeq env rest (applyStaged act valC) posC
  NTLoop lid rest -> do
    loopFn <- ensureLoopEntry env (unLoopId lid)
    let callC = callLoop lid loopFn valC posC
    accName <- lift (newName "_accRes")
    pName <- lift (newName "_p")
    contC <- emitNTSeq env rest (unsafeCodeCoerce (pure (VarE accName))) (unsafeCodeCoerce (pure (VarE pName)))
    pure $
      matchRes callC failCode $ \aC pC ->
        unsafeCodeCoerce $ do
          aE <- unTypeCode aC
          pE <- unTypeCode pC
          cE <- unTypeCode contC
          pure $ LetE [ValD (VarP accName) (NormalB aE) [], ValD (VarP pName) (NormalB pE) []] cE
 where
  callNT :: NTId y -> Name -> Code Q Int# -> Code Q (ParseRes# y)
  callNT _ fn p = callStateName fn [unTypeCode p]

  callLoop :: LoopId y -> Name -> Code Q y -> Code Q Int# -> Code Q (ParseRes# y)
  callLoop _ fn v p = callStateName fn [unTypeCode v, unTypeCode p]
