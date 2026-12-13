{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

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
import Data.List (maximumBy, sortOn)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import Data.Word (Word8)
import Hasp.Action (StagedAct (..), applyStaged, ignoresInput)
import Hasp.Backend (InputBackend (..))
import Hasp.DGNF (NTSeq (..), unLoopId, unNTId)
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
import Hasp.Runtime (addInt#, buildErrorTable, eqInt#, geInt#, inRange#)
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

-- | Whether the generated parser consumes the full input (with trailing skip + EOF)
-- or parses a prefix and returns the remaining slice.
data CodegenMode
  = ModeFull
  | ModePrefix
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Memoized DFA State Keys (flap §5.4)
-- ---------------------------------------------------------------------------

data StateOwner
  = OwnerNT !Int
  | OwnerLoop !Int
  | OwnerTrailingSkip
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
  }
  deriving (Eq, Ord, Show)

data Target
  = TargetFinish
  | TargetInlineFinish !ContKind !Bool -- (newCont, updateRToNextByte)
  | TargetCall !StateKey !Bool -- (nextStateKey, updateRToNextByte)
  deriving (Eq, Ord, Show)

-- ---------------------------------------------------------------------------
-- Codegen Monad
-- ---------------------------------------------------------------------------

data CGState = CGState
  { cgStateNames :: !(M.Map StateKey Name)
  , cgDecls :: ![Dec]
  , cgNextIdx :: !Int
  }

type CGM = StateT CGState Q

app :: Exp -> [Exp] -> Exp
app = foldl AppE

intPrim :: Int -> Exp
intPrim n = LitE (IntPrimL (fromIntegral n))

intPrimPat :: Int -> Pat
intPrimPat n = LitP (IntPrimL (fromIntegral n))

okExp :: Exp -> Exp -> Exp
okExp val pos = UnboxedSumE (UnboxedTupE [Just val, Just pos]) 2 2

failExp :: Exp -> Exp -> Exp
failExp off errId = UnboxedSumE (UnboxedTupE [Just off, Just errId]) 1 2

okPat :: Name -> Name -> Pat
okPat val pos = UnboxedSumP (UnboxedTupP [VarP val, VarP pos]) 2 2

okWildValPat :: Name -> Pat
okWildValPat pos = UnboxedSumP (UnboxedTupP [WildP, VarP pos]) 2 2

failPat :: Name -> Name -> Pat
failPat off errId = UnboxedSumP (UnboxedTupP [VarP off, VarP errId]) 1 2

strictVarP :: Name -> Pat
strictVarP n = BangP (VarP n)

-- | Check whether an 'NTSeq' statically ignores its incoming value.
seqIgnoresInput :: NTSeq StagedAct a r -> Bool
seqIgnoresInput = \case
  NTNil -> False
  NTCons _ (NTMap SSnd _) -> True
  NTCons _ _ -> False
  NTMap act rest -> ignoresInput act || seqIgnoresInput rest
  NTLoop _ _ -> False

-- | Check whether any live regex in a state has at least one non-RBot derivative.
hasNextStep :: [(Int, Regex)] -> Regex -> Regex -> Bool
hasNextStep active skipR rejR =
  let allRs = map snd active <> [skipR | skipR /= RBot] <> [rejR | rejR /= RBot]
      classes = charClassesMany allRs
   in any
        ( \c -> case BSet.firstByte c of
            Nothing -> False
            Just b ->
              any (\r -> deriv b r /= RBot) allRs
        )
        classes

contNeedsR :: ContKind -> Bool
contNeedsR = \case
  ContNone -> False
  ContReject -> False
  ContSkip -> True
  ContProd _ -> True

-- ---------------------------------------------------------------------------
-- Lifting ErrorItem & Error Table as a CAF
-- ---------------------------------------------------------------------------

liftErrorItem :: ErrorItem -> Exp
liftErrorItem = \case
  EndOfInput -> ConE 'EndOfInput
  UnexpectedByte w -> AppE (ConE 'UnexpectedByte) (LitE (IntegerL (fromIntegral w)))
  UnexpectedSlice bs ->
    AppE
      (ConE 'UnexpectedSlice)
      (AppE (VarE 'BS.pack) (ListE [LitE (IntegerL (fromIntegral w)) | w <- BS.unpack bs]))
  LabelItem s -> AppE (ConE 'LabelItem) (LitE (StringL s))
  TokenItem s -> AppE (ConE 'TokenItem) (LitE (StringL s))

liftErrorTable :: IM.IntMap [ErrorItem] -> Exp
liftErrorTable tbl =
  AppE
    (VarE 'buildErrorTable)
    ( ListE
        [ TupE
            [ Just (LitE (IntegerL (fromIntegral k)))
            , Just (ListE (map liftErrorItem items))
            ]
        | (k, items) <- IM.toAscList tbl
        ]
    )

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

-- | Generate a typed full-input fused parser with a default source name for errors.
generateFusedParserWithName ::
  forall s a.
  InputBackend s ->
  String ->
  FusedGrammar StagedAct s a ->
  Code Q (s -> Either ParseError a)
generateFusedParserWithName backend srcName fg =
  unsafeCodeCoerce $ buildParserExp backend ModeFull (LitE (StringL srcName)) fg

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
generateFusedPrefixParserWithName backend srcName fg =
  unsafeCodeCoerce $ buildParserExp backend ModePrefix (LitE (StringL srcName)) fg

-- | Count how many mutually recursive state functions codegen produces for a fused grammar
-- (useful for code-size diagnostics matching @flap@ Table 1).
countFusedStates :: InputBackend s -> FusedGrammar StagedAct s a -> Q Int
countFusedStates backend fg = do
  ownerName <- newName "owner"
  bufName <- newName "buf"
  endName <- newName "end"
  flip evalStateT (CGState M.empty [] 0) $ do
    _ <- ensureNTEntry backend ownerName bufName endName fg (unNTId fg.fusedStart)
    gets (M.size . cgStateNames)

-- | Build either a full-input or prefix fused parser TH 'Exp'.
buildParserExp ::
  forall s a.
  InputBackend s ->
  CodegenMode ->
  Exp ->
  FusedGrammar StagedAct s a ->
  Q Exp
buildParserExp backend mode srcNameExp fg = do
  errTableName <- newName "errTable"
  inpName <- newName "inp"
  ownerName <- newName "_owner"
  bufName <- newName "_buf"
  baseStartName <- newName "_start0"
  endName <- newName "_end"
  valName <- newName "resVal"
  posName <- newName "resPos"
  failOffName <- newName "failOff"
  failErrName <- newName "failErr"
  finalPosName <- newName "finalPos"

  (startFnName, mSkipFnName, decls) <- flip evalStateT (CGState M.empty [] 0) $ do
    sName <- ensureNTEntry backend ownerName bufName endName fg (unNTId fg.fusedStart)
    mSkip <-
      if mode == ModeFull && fg.fusedSkip /= RBot
        then Just <$> ensureTrailingSkipEntry backend ownerName bufName endName fg
        else pure Nothing
    ds <- gets (reverse . cgDecls)
    pure (sName, mSkip, ds)

  let startCall = app (VarE startFnName) [VarE baseStartName, VarE baseStartName]
      onSuccess = case mode of
        ModePrefix ->
          AppE
            (ConE 'Right)
            (TupE [Just (VarE valName), Just (backendDrop backend ownerName (VarE posName) (VarE endName))])
        ModeFull ->
          let checkEof pExp =
                CaseE
                  (app (VarE 'geInt#) [pExp, VarE endName])
                  [ Match (intPrimPat 1) (NormalB (AppE (ConE 'Right) (VarE valName))) []
                  , Match
                      WildP
                      ( NormalB
                          ( AppE
                              (ConE 'Left)
                              (backendColdTrailingError backend srcNameExp ownerName (VarE baseStartName) pExp)
                          )
                      )
                      []
                  ]
           in case mSkipFnName of
                Nothing -> checkEof (VarE posName)
                Just skipFn ->
                  CaseE
                    (app (VarE skipFn) [VarE posName, VarE posName])
                    [ Match (VarP finalPosName) (NormalB (checkEof (VarE finalPosName))) []
                    ]

      dispatchBody =
        LetE
          decls
          ( CaseE
              startCall
              [ Match
                  (failPat failOffName failErrName)
                  ( NormalB
                      ( AppE
                          (ConE 'Left)
                          ( backendColdError
                              backend
                              srcNameExp
                              ownerName
                              (VarE baseStartName)
                              (VarE failOffName)
                              (VarE failErrName)
                              (VarE errTableName)
                          )
                      )
                  )
                  []
              , Match (okPat valName posName) (NormalB onSuccess) []
              ]
          )

      innerLam =
        LamE
          [VarP inpName]
          (backendWithBuf backend inpName ownerName bufName baseStartName endName dispatchBody)

  pure $
    LetE
      [ValD (VarP errTableName) (NormalB (liftErrorTable fg.fusedErrorTable)) []]
      innerLam

-- ---------------------------------------------------------------------------
-- Entry-state builders
-- ---------------------------------------------------------------------------

ensureNTEntry ::
  InputBackend s ->
  Name ->
  Name ->
  Name ->
  FusedGrammar StagedAct s a ->
  Int ->
  CGM Name
ensureNTEntry backend ownerName bufName endName fg nid =
  case IM.lookup nid fg.fusedNTs of
    Nothing -> error ("Hasp.Codegen.Fused: missing NT #" <> show nid)
    Just (SomeFusedNT FusedNT{fntProds, fntSkip, fntReject}) -> do
      let initActive = [(idx, r) | (idx, FusedProd r _ _) <- zip [0 ..] fntProds, r /= RBot]
          sk =
            StateKey
              { skOwner = OwnerNT nid
              , skActive = initActive
              , skSkip = fntSkip
              , skReject = fntReject
              , skCont = ContNone
              }
      ensureState backend ownerName bufName endName fg sk

ensureLoopEntry ::
  InputBackend s ->
  Name ->
  Name ->
  Name ->
  FusedGrammar StagedAct s a ->
  Int ->
  CGM Name
ensureLoopEntry backend ownerName bufName endName fg lid =
  case IM.lookup lid fg.fusedLoops of
    Nothing -> error ("Hasp.Codegen.Fused: missing Loop #" <> show lid)
    Just (SomeFusedLoop (FusedLoop _ _ prods skipR rejR)) ->
      let initActive = [(idx, r) | (idx, FusedProd r _ _) <- zip [0 ..] prods, r /= RBot]
          sk =
            StateKey
              { skOwner = OwnerLoop lid
              , skActive = initActive
              , skSkip = skipR
              , skReject = rejR
              , skCont = ContNone
              }
       in ensureState backend ownerName bufName endName fg sk

ensureTrailingSkipEntry ::
  InputBackend s ->
  Name ->
  Name ->
  Name ->
  FusedGrammar StagedAct s a ->
  CGM Name
ensureTrailingSkipEntry backend ownerName bufName endName fg =
  let sk =
        StateKey
          { skOwner = OwnerTrailingSkip
          , skActive = []
          , skSkip = fg.fusedSkip
          , skReject = RBot
          , skCont = ContNone
          }
   in ensureState backend ownerName bufName endName fg sk

-- ---------------------------------------------------------------------------
-- Memoized State Function Emission
-- ---------------------------------------------------------------------------

ensureState ::
  InputBackend s ->
  Name ->
  Name ->
  Name ->
  FusedGrammar StagedAct s a ->
  StateKey ->
  CGM Name
ensureState backend ownerName bufName endName fg sk = do
  mExisting <- gets (M.lookup sk . cgStateNames)
  case mExisting of
    Just existingName -> pure existingName
    Nothing -> do
      idx <- gets cgNextIdx
      let prefix = case sk.skOwner of
            OwnerNT nid -> "nt" <> show nid <> "_s" <> show idx
            OwnerLoop lid -> "loop" <> show lid <> "_s" <> show idx
            OwnerTrailingSkip -> "tskip_s" <> show idx
      fnName <- lift (newName prefix)
      modify' $ \st ->
        st
          { cgStateNames = M.insert sk fnName st.cgStateNames
          , cgNextIdx = idx + 1
          }
      bodyDecl <- emitStateDecl backend ownerName bufName endName fg fnName sk
      modify' $ \st -> st{cgDecls = bodyDecl : st.cgDecls}
      pure fnName

emitStateDecl ::
  InputBackend s ->
  Name ->
  Name ->
  Name ->
  FusedGrammar StagedAct s a ->
  Name ->
  StateKey ->
  CGM Dec
emitStateDecl backend ownerName bufName endName fg fnName sk = do
  mAccName <- case sk.skOwner of
    OwnerLoop _ -> Just <$> lift (newName "acc")
    _ -> pure Nothing
  startName <- lift (newName "_s")
  mRName <-
    if contNeedsR sk.skCont
      then Just <$> lift (newName "_r")
      else pure Nothing
  iName <- lift (newName "_i")
  bName <- lift (newName "_b")

  let nextIExp = app (VarE 'addInt#) [VarE iName, intPrim 1]
      curRExp = maybe (VarE startName) VarE mRName

  eofExp <- emitFinish backend ownerName bufName endName fg sk.skOwner sk.skCont mAccName (VarE startName) curRExp

  -- Compute character classes and classify each transition
  let allRs =
        map snd sk.skActive
          <> [sk.skSkip | sk.skSkip /= RBot]
          <> [sk.skReject | sk.skReject /= RBot]
      classes = charClassesMany allRs

  classTargets <- mapM (classifyClass sk) classes

  -- Merge classes that share the exact same Target!
  let grouped :: [(Target, ByteSet)]
      grouped = M.toList $ M.fromListWith BSet.union [(t, cls) | (cls, t) <- classTargets]

  dispatchExp <- case grouped of
    [] -> pure eofExp
    [(singleTarget, _)] ->
      emitTarget backend ownerName bufName endName fg sk.skOwner mAccName (VarE startName) curRExp nextIExp eofExp singleTarget
    _ -> do
      -- Pick the target with the largest ByteSet (or TargetFinish on ties) as wildcard default
      let score (t, bs) = (BSet.size bs, t == TargetFinish)
          (defaultTarget, _) = maximumBy (comparing score) grouped
          explicitBranches =
            sortOn (\(_, bs) -> BSet.firstByte bs)
              [ (t, bs)
              | (t, bs) <- grouped
              , t /= defaultTarget
              ]
      defaultExp <-
        emitTarget backend ownerName bufName endName fg sk.skOwner mAccName (VarE startName) curRExp nextIExp eofExp defaultTarget
      branchExps <-
        mapM
          ( \(t, bs) -> do
              e <- emitTarget backend ownerName bufName endName fg sk.skOwner mAccName (VarE startName) curRExp nextIExp eofExp t
              pure (bs, e)
          )
          explicitBranches
      pure $
        LetE
          [ValD (VarP bName) (NormalB (backendReadByte backend bufName (VarE iName))) []]
          (emitByteDispatch bName branchExps defaultExp)

  let bodyExp =
        CaseE
          (app (VarE 'geInt#) [VarE iName, VarE endName])
          [ Match (intPrimPat 1) (NormalB eofExp) []
          , Match WildP (NormalB dispatchExp) []
          ]

      paramPats =
        maybe [] (\a -> [strictVarP a]) mAccName
          <> [VarP startName]
          <> maybe [] (\r -> [VarP r]) mRName
          <> [VarP iName]

  pure $ FunD fnName [Clause paramPats (NormalB bodyExp) []]

classifyClass :: StateKey -> ByteSet -> CGM (ByteSet, Target)
classifyClass sk cls =
  case BSet.firstByte cls of
    Nothing -> pure (cls, TargetFinish)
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
            then pure (cls, TargetFinish)
            else
              let (cont', updatedR) = case [pIdx | (pIdx, r') <- active', nullable r'] of
                    (pIdx : _) -> (ContProd pIdx, True)
                    []
                      | skipR' /= RBot && nullable skipR' -> (ContSkip, True)
                      | rejR' /= RBot && nullable rejR' -> (ContReject, False)
                      | otherwise -> (sk.skCont, False)
               in if not (hasNextStep active' skipR' rejR')
                    then pure (cls, TargetInlineFinish cont' updatedR)
                    else
                      let nextKey =
                            StateKey
                              { skOwner = sk.skOwner
                              , skActive = active'
                              , skSkip = skipR'
                              , skReject = rejR'
                              , skCont = cont'
                              }
                       in pure (cls, TargetCall nextKey updatedR)

emitTarget ::
  InputBackend s ->
  Name ->
  Name ->
  Name ->
  FusedGrammar StagedAct s a ->
  StateOwner ->
  Maybe Name ->
  Exp -> -- start#
  Exp -> -- curR#
  Exp -> -- i# + 1#
  Exp -> -- precomputed finishExp for TargetFinish
  Target ->
  CGM Exp
emitTarget backend ownerName bufName endName fg owner mAccName startExp curRExp nextIExp finishCurExp = \case
  TargetFinish -> pure finishCurExp
  TargetInlineFinish newCont updatedR ->
    let rExp' = if updatedR then nextIExp else curRExp
     in emitFinish backend ownerName bufName endName fg owner newCont mAccName startExp rExp'
  TargetCall nextKey updatedR -> do
    nextFn <- ensureState backend ownerName bufName endName fg nextKey
    let rExp' = if updatedR then nextIExp else curRExp
        args =
          maybe [] (\a -> [VarE a]) mAccName
            <> [startExp]
            <> [rExp' | contNeedsR nextKey.skCont]
            <> [nextIExp]
    pure $ app (VarE nextFn) args

-- ---------------------------------------------------------------------------
-- Emit Finish Action (when token scan completes or hits EOF / dead end)
-- ---------------------------------------------------------------------------

emitFinish ::
  InputBackend s ->
  Name ->
  Name ->
  Name ->
  FusedGrammar StagedAct s a ->
  StateOwner ->
  ContKind ->
  Maybe Name ->
  Exp -> -- start#
  Exp -> -- matchEnd# (r#)
  CGM Exp
emitFinish backend ownerName bufName endName fg owner cont mAccName startExp endPosExp =
  case owner of
    OwnerTrailingSkip ->
      case cont of
        ContSkip -> do
          skipEntry <- ensureTrailingSkipEntry backend ownerName bufName endName fg
          pure $ app (VarE skipEntry) [endPosExp, endPosExp]
        _ -> pure startExp
    OwnerNT nid ->
      case IM.lookup nid fg.fusedNTs of
        Nothing -> error ("Hasp.Codegen.Fused.emitFinish: missing NT #" <> show nid)
        Just _ ->
          -- Use case on existential SomeFusedNT directly (no unsafeCoerce needed!)
          emitNTFinish backend ownerName bufName endName fg nid cont startExp endPosExp
    OwnerLoop lid ->
      case mAccName of
        Nothing -> error "Hasp.Codegen.Fused.emitFinish: missing acc for OwnerLoop"
        Just accName ->
          emitLoopFinish backend ownerName bufName endName fg lid cont accName startExp endPosExp

emitNTFinish ::
  InputBackend s ->
  Name ->
  Name ->
  Name ->
  FusedGrammar StagedAct s a ->
  Int ->
  ContKind ->
  Exp ->
  Exp ->
  CGM Exp
emitNTFinish backend ownerName bufName endName fg nid cont startExp endPosExp =
  case IM.lookup nid fg.fusedNTs of
    Nothing -> error ("Hasp.Codegen.Fused: missing NT #" <> show nid)
    Just (SomeFusedNT FusedNT{fntErrorId, fntProds, fntEps}) ->
      case cont of
        ContSkip -> do
          entryFn <- ensureNTEntry backend ownerName bufName endName fg nid
          pure $ app (VarE entryFn) [endPosExp, endPosExp]
        ContNone -> emitEpsOrFail fntErrorId fntEps
        ContReject -> emitEpsOrFail fntErrorId fntEps
        ContProd pIdx ->
          case drop pIdx fntProds of
            (FusedProd _ payload tailSeq : _) -> do
              tokValExp <- emitPayload backend ownerName bufName payload (seqIgnoresInput tailSeq) startExp endPosExp
              emitNTSeq backend ownerName bufName endName fg tailSeq tokValExp endPosExp
            [] -> error ("Hasp.Codegen.Fused: out-of-bounds prod index " <> show pIdx)
 where
  emitEpsOrFail :: Int -> Maybe (StagedAct () r) -> CGM Exp
  emitEpsOrFail errId = \case
    Nothing -> pure $ failExp startExp (intPrim errId)
    Just epsAct -> do
      epsVal <- lift $ unTypeCode (applyStaged epsAct [||()||])
      pure $ okExp epsVal startExp

emitLoopFinish ::
  InputBackend s ->
  Name ->
  Name ->
  Name ->
  FusedGrammar StagedAct s a ->
  Int ->
  ContKind ->
  Name ->
  Exp ->
  Exp ->
  CGM Exp
emitLoopFinish backend ownerName bufName endName fg lid cont accName startExp endPosExp =
  case IM.lookup lid fg.fusedLoops of
    Nothing -> error ("Hasp.Codegen.Fused: missing Loop #" <> show lid)
    Just (SomeFusedLoop (FusedLoop _ stepAct prods _ _)) ->
      case cont of
        ContSkip -> do
          entryFn <- ensureLoopEntry backend ownerName bufName endName fg lid
          pure $ app (VarE entryFn) [VarE accName, endPosExp, endPosExp]
        ContNone -> pure $ okExp (VarE accName) startExp
        ContReject -> pure $ okExp (VarE accName) startExp
        ContProd pIdx ->
          case drop pIdx prods of
            (FusedProd _ payload tailSeq : _) -> do
              tokValExp <- emitPayload backend ownerName bufName payload (seqIgnoresInput tailSeq) startExp endPosExp
              itemName <- lift (newName "_item")
              nextPosName <- lift (newName "_p")
              failOffName <- lift (newName "_fo")
              failErrName <- lift (newName "_fe")
              seqExp <- emitNTSeq backend ownerName bufName endName fg tailSeq tokValExp endPosExp
              entryFn <- ensureLoopEntry backend ownerName bufName endName fg lid
              nextAccExp <- lift $ applyStagedExp stepAct (TupE [Just (VarE accName), Just (VarE itemName)])
              pure $
                CaseE
                  seqExp
                  [ Match (failPat failOffName failErrName) (NormalB (failExp (VarE failOffName) (VarE failErrName))) []
                  , Match
                      (okPat itemName nextPosName)
                      (NormalB (app (VarE entryFn) [nextAccExp, VarE nextPosName, VarE nextPosName]))
                      []
                  ]
            [] -> error ("Hasp.Codegen.Fused: out-of-bounds loop prod index " <> show pIdx)

-- ---------------------------------------------------------------------------
-- Payload Extraction & NTSeq Emission (with Dead-Payload & Tail-Call Opts)
-- ---------------------------------------------------------------------------

emitPayload ::
  InputBackend s ->
  Name ->
  Name ->
  FusedPayload StagedAct s x ->
  Bool -> -- True when the downstream NTSeq ignores its input!
  Exp -> -- tokStart#
  Exp -> -- tokEnd#
  CGM Exp
emitPayload backend ownerName bufName payload ignored startExp endPosExp
  | ignored = pure (ConE '())
  | otherwise = case payload of
      PayloadUnit -> pure (ConE '())
      PayloadConst c -> lift $ unTypeCode (applyStaged c [||()||])
      PayloadSlice -> pure (backendSlice backend ownerName startExp endPosExp)
      PayloadWith f ->
        let sliceExp = backendSlice backend ownerName startExp endPosExp
         in lift $ applyStagedExp f sliceExp
      PayloadInt -> pure (backendParseInt backend bufName startExp endPosExp)

applyStagedExp :: StagedAct x y -> Exp -> Q Exp
applyStagedExp SId e = pure e
applyStagedExp (SConst c) _ = unTypeCode c
applyStagedExp SFst (TupE [Just a, Just _]) = pure a
applyStagedExp SSnd (TupE [Just _, Just b]) = pure b
applyStagedExp (SComp g f) e = applyStagedExp f e >>= applyStagedExp g
applyStagedExp (SFirst f) (TupE [Just a, Just b]) = do
  a' <- applyStagedExp f a
  pure (TupE [Just a', Just b])
applyStagedExp (SSecond g) (TupE [Just a, Just b]) = do
  b' <- applyStagedExp g b
  pure (TupE [Just a, Just b'])
applyStagedExp SSwap (TupE [Just a, Just b]) = pure (TupE [Just b, Just a])
applyStagedExp act e =
  unTypeCode (applyStaged act (unsafeCodeCoerce (pure e)))

emitNTSeq ::
  InputBackend s ->
  Name ->
  Name ->
  Name ->
  FusedGrammar StagedAct s a ->
  NTSeq StagedAct x r ->
  Exp -> -- incoming value x
  Exp -> -- current pos#
  CGM Exp
emitNTSeq backend ownerName bufName endName fg seq0 valExp posExp = case seq0 of
  NTNil -> pure (okExp valExp posExp)
  -- Tail-call optimization: `tok *>> nt` compiles directly to a tail call!
  NTCons nid (NTMap SSnd NTNil) -> do
    ntFn <- ensureNTEntry backend ownerName bufName endName fg (unNTId nid)
    pure $ app (VarE ntFn) [posExp, posExp]
  -- Tail-call optimization: `NTLoop lid NTNil` compiles directly to a tail call!
  NTLoop lid NTNil -> do
    loopFn <- ensureLoopEntry backend ownerName bufName endName fg (unLoopId lid)
    pure $ app (VarE loopFn) [valExp, posExp, posExp]
  -- Discard incoming value immediately if followed by SSnd (zero tuple created!)
  NTCons nid (NTMap SSnd rest) -> do
    ntFn <- ensureNTEntry backend ownerName bufName endName fg (unNTId nid)
    xName <- lift (newName "_x")
    pName <- lift (newName "_p")
    foName <- lift (newName "_fo")
    feName <- lift (newName "_fe")
    contExp <- emitNTSeq backend ownerName bufName endName fg rest (VarE xName) (VarE pName)
    pure $
      CaseE
        (app (VarE ntFn) [posExp, posExp])
        [ Match (failPat foName feName) (NormalB (failExp (VarE foName) (VarE feName))) []
        , Match (okPat xName pName) (NormalB contExp) []
        ]
  -- Discard parsed child value immediately if followed by SFst (e.g. `p <<* tok RP`)!
  NTCons nid (NTMap SFst rest) -> do
    ntFn <- ensureNTEntry backend ownerName bufName endName fg (unNTId nid)
    pName <- lift (newName "_p")
    foName <- lift (newName "_fo")
    feName <- lift (newName "_fe")
    contExp <- emitNTSeq backend ownerName bufName endName fg rest valExp (VarE pName)
    pure $
      CaseE
        (app (VarE ntFn) [posExp, posExp])
        [ Match (failPat foName feName) (NormalB (failExp (VarE foName) (VarE feName))) []
        , Match (okWildValPat pName) (NormalB contExp) []
        ]
  NTCons nid rest -> do
    ntFn <- ensureNTEntry backend ownerName bufName endName fg (unNTId nid)
    xName <- lift (newName "_x")
    pName <- lift (newName "_p")
    foName <- lift (newName "_fo")
    feName <- lift (newName "_fe")
    contExp <- emitNTSeq backend ownerName bufName endName fg rest (TupE [Just valExp, Just (VarE xName)]) (VarE pName)
    pure $
      CaseE
        (app (VarE ntFn) [posExp, posExp])
        [ Match (failPat foName feName) (NormalB (failExp (VarE foName) (VarE feName))) []
        , Match (okPat xName pName) (NormalB contExp) []
        ]
  NTMap act rest -> do
    valExp' <- lift $ applyStagedExp act valExp
    emitNTSeq backend ownerName bufName endName fg rest valExp' posExp
  NTLoop lid rest -> do
    loopFn <- ensureLoopEntry backend ownerName bufName endName fg (unLoopId lid)
    accResName <- lift (newName "_accRes")
    pName <- lift (newName "_p")
    foName <- lift (newName "_fo")
    feName <- lift (newName "_fe")
    contExp <- emitNTSeq backend ownerName bufName endName fg rest (VarE accResName) (VarE pName)
    pure $
      CaseE
        (app (VarE loopFn) [valExp, posExp, posExp])
        [ Match (failPat foName feName) (NormalB (failExp (VarE foName) (VarE feName))) []
        , Match (okPat accResName pName) (NormalB contExp) []
        ]

-- ---------------------------------------------------------------------------
-- Optimal Byte & Range Dispatch Codegen
-- ---------------------------------------------------------------------------

{- | Emit compact unboxed byte dispatch for a list of @(ByteSet, branchExp)@
pairs plus a wildcard @defaultExp@.

Strategy:
  * If total explicit bytes across all non-default branches <= 16 (common for
    punctuation/keywords like @{ } [ ] : , ( )@), emit a direct unboxed
    @case b# of@ so GHC generates a tight comparison tree or jump table.
  * Otherwise, emit a chain of unboxed unsigned range checks (@inRange# b# lo# hi#@
    and @eqInt# b# c#@), binding shared branch bodies when a class has multiple ranges.
-}
emitByteDispatch :: Name -> [(ByteSet, Exp)] -> Exp -> Exp
emitByteDispatch bName branches defaultExp
  | totalBytes <= 16 =
      CaseE
        (VarE bName)
        ( [ Match (intPrimPat (fromIntegral w)) (NormalB branchExp) []
          | (bs, branchExp) <- branches
          , w <- BSet.toList bs
          ]
            <> [Match WildP (NormalB defaultExp) []]
        )
  | otherwise =
      foldr (emitRangeBranch bName) defaultExp branches
 where
  totalBytes = sum [BSet.size bs | (bs, _) <- branches]

emitRangeBranch :: Name -> (ByteSet, Exp) -> Exp -> Exp
emitRangeBranch bName (bs, branchExp) fallbackExp =
  foldr checkRange fallbackExp (BSet.toRanges bs)
 where
  checkRange :: (Word8, Word8) -> Exp -> Exp
  checkRange (lo, hi) nextExp
    | lo == hi =
        CaseE
          (app (VarE 'eqInt#) [VarE bName, intPrim (fromIntegral lo)])
          [ Match (intPrimPat 1) (NormalB branchExp) []
          , Match WildP (NormalB nextExp) []
          ]
    | otherwise =
        CaseE
          (app (VarE 'inRange#) [VarE bName, intPrim (fromIntegral lo), intPrim (fromIntegral hi)])
          [ Match (intPrimPat 1) (NormalB branchExp) []
          , Match WildP (NormalB nextExp) []
          ]
