{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Hasp.Codegen.Unfused (
  generateUnfusedParser,
) where

import Control.Monad.State.Strict (StateT, evalStateT, gets, lift, modify')
import qualified Data.IntMap.Strict as IM
import Data.List (maximumBy, sortOn)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import Data.Word (Word8)
import GHC.Exts (Int (..), Int#)
import Hasp.Action (StagedAct (..), applyStaged)
import Hasp.Backend (InputBackend (..))
import Hasp.DGNF (
  DGNF (..),
  LoopDef (..),
  NTDef (..),
  NTSeq (..),
  SomeLoopDef (..),
  SomeNTDef (..),
  TermProd (..),
  unLoopId,
  unNTId,
 )
import Hasp.Error (ErrorItem (..), ParseError)
import Hasp.Lexer (CanonicalLexer (..), LexAction (..), LexRule (..))
import Hasp.Regex (Regex (..), charClassesMany, deriv, nullable)
import Hasp.Regex.ByteSet (ByteSet)
import qualified Hasp.Regex.ByteSet as BSet
import Hasp.Runtime (addInt#, buildErrorTable, eqInt#, geInt#, inRange#)
import Hasp.Token (GCompare, GShow, Some, mkSome, showToken)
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
  Type (..),
  newName,
  unTypeCode,
  unsafeCodeCoerce,
 )
import Language.Haskell.TH.Syntax (liftTyped)
import Unsafe.Coerce (unsafeCoerce)

{- | Generate an **unfused** staged parser (@flap@ §6 ablation baseline):
  1. A staged derivative lexer produces a list of materialized tokens
     @(tagId :: Int, payload :: Any, tokOffset :: Int)@.
  2. A staged DGNF parser switches on @tagId@ and consumes the token list.
-}
generateUnfusedParser ::
  forall s t a.
  (GShow t, GCompare t) =>
  InputBackend s ->
  String ->
  CanonicalLexer StagedAct s t ->
  DGNF StagedAct t a ->
  Code Q (s -> Either ParseError a)
generateUnfusedParser InputBackend{..} srcName CanonicalLexer{canonSkip, canonTokenRules} DGNF{dgnfStart, dgnfNTs, dgnfLoops} =
  [||
  let errTable = $$(liftErrTable errEntries)
   in \inp ->
        $$( backendWithBuf [||inp||] $ \ownerCode bufCode baseStartCode endCode ->
              unsafeCodeCoerce $ do
                let lexEnv =
                      LexEnv
                        { lenvEnd = endCode
                        , lenvReadByte = backendReadByte bufCode
                        , lenvSlice = backendSlice ownerCode
                        , lenvParseInt = backendParseInt bufCode
                        }
                (lexEntryName, lexDecls) <- flip evalStateT (LexCG M.empty [] 0) $ do
                  let initActive = [(idx, r) | (idx, LexRule r _) <- zip [0 ..] canonTokenRules, r /= RBot]
                      initKey = LexStateKey initActive canonSkip LNone
                  entry <- ensureLexState lexEnv tokIdOf canonTokenRules canonSkip initKey
                  ds <- gets (reverse . lcgDecls)
                  pure (entry, ds)

                ntNames <- M.fromList <$> mapM (\nid -> (nid,) <$> newName ("unt_" <> show nid)) (IM.keys dgnfNTs)
                loopNames <- M.fromList <$> mapM (\lid -> (lid,) <$> newName ("uloop_" <> show lid)) (IM.keys dgnfLoops)

                ntDecls <- mapM (emitUnfusedNT tokIdOf ntNames loopNames) (IM.toAscList dgnfNTs)
                loopDecls <- mapM (emitUnfusedLoop tokIdOf ntNames loopNames) (IM.toAscList dgnfLoops)

                lexFailName <- newName "_lexFailOff"
                pFailOffName <- newName "_pFailOff"
                pFailErrName <- newName "_pFailErr"
                pValName <- newName "_pVal"
                pRemName <- newName "_pRem"
                remOffName <- newName "_remOff"
                toksName <- newName "_toks"

                baseE <- unTypeCode baseStartCode
                endE <- unTypeCode endCode

                let startNTName = ntNames M.! unNTId dgnfStart
                    lexCall = app (VarE lexEntryName) [baseE, baseE]
                    resolveOff offN =
                      unsafeCodeCoerce $
                        pure $
                          CaseE
                            (app (VarE 'eqInt#) [VarE offN, intPrim (-1)])
                            [ Match (intPrimPat 1) (NormalB endE) []
                            , Match WildP (NormalB (VarE offN)) []
                            ]

                lexErrE <-
                  unTypeCode $
                    backendColdError
                      (liftTyped srcName)
                      ownerCode
                      baseStartCode
                      (unsafeCodeCoerce (pure (VarE lexFailName)))
                      (unsafeCodeCoerce (pure (intPrim (-1))))
                      [||errTable||]

                parseErrE <-
                  unTypeCode $
                    backendColdError
                      (liftTyped srcName)
                      ownerCode
                      baseStartCode
                      (resolveOff pFailOffName)
                      (unsafeCodeCoerce (pure (VarE pFailErrName)))
                      [||errTable||]

                trailErrE <-
                  unTypeCode $
                    backendColdTrailingError
                      (liftTyped srcName)
                      ownerCode
                      baseStartCode
                      (unsafeCodeCoerce (pure (VarE remOffName)))

                pure $
                  LetE
                    (lexDecls <> ntDecls <> loopDecls)
                    ( CaseE
                        lexCall
                        [ Match
                            (ConP 'Left [] [ConP 'I# [] [VarP lexFailName]])
                            (NormalB (AppE (ConE 'Left) lexErrE))
                            []
                        , Match
                            (ConP 'Right [] [VarP toksName])
                            ( NormalB
                                ( CaseE
                                    (AppE (VarE startNTName) (VarE toksName))
                                    [ Match
                                        (ConP 'Left [] [TupP [ConP 'I# [] [VarP pFailOffName], ConP 'I# [] [VarP pFailErrName]]])
                                        (NormalB (AppE (ConE 'Left) parseErrE))
                                        []
                                    , Match
                                        (ConP 'Right [] [TupP [VarP pValName, VarP pRemName]])
                                        ( NormalB
                                            ( CaseE
                                                (VarE pRemName)
                                                [ Match (ConP '[] [] []) (NormalB (AppE (ConE 'Right) (VarE pValName))) []
                                                , Match
                                                    (InfixP (TupP [WildP, WildP, ConP 'I# [] [VarP remOffName]]) '(:) WildP)
                                                    (NormalB (AppE (ConE 'Left) trailErrE))
                                                    []
                                                ]
                                            )
                                        )
                                        []
                                    ]
                                )
                            )
                            []
                        ]
                    )
          )
  ||]
 where
  lexToks = [tk | LexRule _ act <- canonTokenRules, Just tk <- [actSomeTok act]]
  gramToks =
    [ mkSome tk
    | SomeNTDef NTDef{ntTerms} <- IM.elems dgnfNTs
    , TermProd tk _ <- ntTerms
    ]
      <> [ mkSome tk
         | SomeLoopDef (LoopDef _ _ terms _) <- IM.elems dgnfLoops
         , TermProd tk _ <- terms
         ]
  allToks = M.fromList (zip (M.keys (M.fromList [(tk, ()) | tk <- lexToks <> gramToks])) [0 :: Int ..])
  tokIdOf :: Some t -> Int
  tokIdOf tk = M.findWithDefault (-1) tk allToks

  actSomeTok :: LexAction StagedAct s t -> Maybe (Some t)
  actSomeTok = \case
    LexSkip -> Nothing
    LexEmitUnit tk -> Just (mkSome tk)
    LexEmitConst tk _ -> Just (mkSome tk)
    LexEmitSlice tk -> Just (mkSome tk)
    LexEmitWith tk _ -> Just (mkSome tk)
    LexEmitInt tk -> Just (mkSome tk)

  errEntries =
    [ (nid, buildExpected ntLabel ntTerms)
    | (nid, SomeNTDef NTDef{ntLabel, ntTerms}) <- IM.toAscList dgnfNTs
    ]

  buildExpected (Just lbl) _ = [LabelItem lbl]
  buildExpected Nothing terms = [TokenItem (showToken (mkSome tk)) | TermProd tk _ <- terms]

  liftErrItem = \case
    EndOfInput -> [||EndOfInput||]
    LabelItem s -> [||LabelItem $$(liftTyped s)||]
    TokenItem s -> [||TokenItem $$(liftTyped s)||]
    _ -> [||EndOfInput||]

  liftListC = foldr (\x xs -> [||$$x : $$xs||]) [||[]||]

  liftErrTable es =
    [||
    buildErrorTable
      $$( liftListC
            [ [||($$(liftTyped k), $$(liftListC (map liftErrItem items)))||]
            | (k, items) <- es
            ]
        )
    ||]

-- ---------------------------------------------------------------------------
-- Staged Lexer DFA Emission
-- ---------------------------------------------------------------------------

data LexEnv s = LexEnv
  { lenvEnd :: Code Q Int#
  , lenvReadByte :: Code Q Int# -> Code Q Int#
  , lenvSlice :: Code Q Int# -> Code Q Int# -> Code Q s
  , lenvParseInt :: Code Q Int# -> Code Q Int# -> Code Q Int
  }

data LexStateKey = LexStateKey
  { lskActive :: ![(Int, Regex)]
  , lskSkip :: !Regex
  , lskCont :: !LexCont
  }
  deriving (Eq, Ord, Show)

data LexCont
  = LNone
  | LSkip
  | LRule !Int
  deriving (Eq, Ord, Show)

data LexTarget
  = LFinish
  | LCall !LexStateKey !Bool
  deriving (Eq, Ord, Show)

data LexCG = LexCG
  { lcgNames :: !(M.Map LexStateKey Name)
  , lcgDecls :: ![Dec]
  , lcgNext :: !Int
  }

type LexM = StateT LexCG Q

app :: Exp -> [Exp] -> Exp
app = foldl AppE

intPrim :: Int -> Exp
intPrim n = LitE (IntPrimL (fromIntegral n))

intPrimPat :: Int -> Pat
intPrimPat n = LitP (IntPrimL (fromIntegral n))

intLit :: Int -> Exp
intLit n = SigE (LitE (IntegerL (fromIntegral n))) (ConT ''Int)

intPat :: Int -> Pat
intPat n = LitP (IntegerL (fromIntegral n))

ensureLexState ::
  LexEnv s ->
  (Some t -> Int) ->
  [LexRule StagedAct s t] ->
  Regex ->
  LexStateKey ->
  LexM Name
ensureLexState env tokIdOf rules skipR key = do
  mEx <- gets (M.lookup key . lcgNames)
  case mEx of
    Just n -> pure n
    Nothing -> do
      idx <- gets lcgNext
      fnName <- lift (newName ("ulex_s" <> show idx))
      modify' (\st -> st{lcgNames = M.insert key fnName st.lcgNames, lcgNext = idx + 1})
      decl <- emitLexStateDecl env tokIdOf rules skipR fnName key
      modify' (\st -> st{lcgDecls = decl : st.lcgDecls})
      pure fnName

emitLexStateDecl ::
  LexEnv s ->
  (Some t -> Int) ->
  [LexRule StagedAct s t] ->
  Regex ->
  Name ->
  LexStateKey ->
  LexM Dec
emitLexStateDecl env tokIdOf rules skipR fnName key = do
  startName <- lift (newName "_s")
  mRName <- case key.lskCont of
    LNone -> pure Nothing
    _ -> Just <$> lift (newName "_r")
  iName <- lift (newName "_i")
  bName <- lift (newName "_b")

  let nextI = app (VarE 'addInt#) [VarE iName, intPrim 1]
      curR = maybe (VarE startName) VarE mRName

  finishExp <- emitLexFinish env tokIdOf rules skipR key.lskCont (VarE startName) curR

  eofExp <- case key.lskCont of
    LNone ->
      pure $
        CaseE
          (app (VarE 'eqInt#) [VarE iName, VarE startName])
          [ Match (intPrimPat 1) (NormalB (AppE (ConE 'Right) (ConE '[]))) []
          , Match WildP (NormalB finishExp) []
          ]
    _ -> pure finishExp

  let allRs = map snd key.lskActive <> [key.lskSkip | key.lskSkip /= RBot]
      classes = charClassesMany allRs
      stepClass cls = case BSet.firstByte cls of
        Nothing -> (cls, LFinish)
        Just b ->
          let active' = [(idx, d) | (idx, r) <- key.lskActive, let !d = deriv b r, d /= RBot]
              !skipR' = if key.lskSkip == RBot then RBot else deriv b key.lskSkip
           in if null active' && skipR' == RBot
                then (cls, LFinish)
                else
                  let (cont', updR) = case [idx | (idx, r') <- active', nullable r'] of
                        (idx : _) -> (LRule idx, True)
                        []
                          | skipR' /= RBot && nullable skipR' -> (LSkip, True)
                          | otherwise -> (key.lskCont, False)
                   in (cls, LCall (LexStateKey active' skipR' cont') updR)
      grouped = M.toList $ M.fromListWith BSet.union [(t, cls) | (cls, t) <- map stepClass classes]

  let emitT = \case
        LFinish -> pure finishExp
        LCall nextK updR -> do
          nextFn <- ensureLexState env tokIdOf rules skipR nextK
          let r' = if updR then nextI else curR
              args = [VarE startName] <> [r' | nextK.lskCont /= LNone] <> [nextI]
          pure $ app (VarE nextFn) args

  readByteE <- lift $ unTypeCode (env.lenvReadByte (unsafeCodeCoerce (pure (VarE iName))))
  endE <- lift $ unTypeCode env.lenvEnd

  dispatchExp <- case grouped of
    [] -> pure finishExp
    [(t, _)] -> emitT t
    _ -> do
      let score (t, bs) = (BSet.size bs, t == LFinish)
          (defT, _) = maximumBy (comparing score) grouped
          explicit = sortOn (\(_, bs) -> BSet.firstByte bs) [(t, bs) | (t, bs) <- grouped, t /= defT]
      defE <- emitT defT
      brs <- mapM (\(t, bs) -> (bs,) <$> emitT t) explicit
      pure $
        LetE
          [ValD (VarP bName) (NormalB readByteE) []]
          (emitByteDispatch bName brs defE)

  let bodyExp =
        CaseE
          (app (VarE 'geInt#) [VarE iName, endE])
          [ Match (intPrimPat 1) (NormalB eofExp) []
          , Match WildP (NormalB dispatchExp) []
          ]
      pats = [VarP startName] <> maybe [] (\r -> [VarP r]) mRName <> [VarP iName]

  pure $ FunD fnName [Clause pats (NormalB bodyExp) []]

emitLexFinish ::
  LexEnv s ->
  (Some t -> Int) ->
  [LexRule StagedAct s t] ->
  Regex ->
  LexCont ->
  Exp ->
  Exp ->
  LexM Exp
emitLexFinish env tokIdOf rules skipR cont startExp endPosExp = do
  let initActive = [(idx, r) | (idx, LexRule r _) <- zip [0 ..] rules, r /= RBot]
      initKey = LexStateKey initActive skipR LNone
  case cont of
    LNone -> pure $ AppE (ConE 'Left) (AppE (ConE 'I#) startExp)
    LSkip -> do
      entry <- ensureLexState env tokIdOf rules skipR initKey
      pure $ app (VarE entry) [endPosExp, endPosExp]
    LRule rIdx -> do
      entry <- ensureLexState env tokIdOf rules skipR initKey
      restName <- lift (newName "_rest")
      errName <- lift (newName "_lerr")
      case drop rIdx rules of
        (LexRule _ act : _) -> do
          (tid, payloadExp) <- lift $ emitLexAction env tokIdOf act startExp endPosExp
          let tokTuple =
                TupE
                  [ Just (intLit tid)
                  , Just (AppE (VarE 'unsafeCoerce) payloadExp)
                  , Just (AppE (ConE 'I#) startExp)
                  ]
          pure $
            CaseE
              (app (VarE entry) [endPosExp, endPosExp])
              [ Match (ConP 'Left [] [VarP errName]) (NormalB (AppE (ConE 'Left) (VarE errName))) []
              , Match
                  (ConP 'Right [] [VarP restName])
                  (NormalB (AppE (ConE 'Right) (InfixE (Just tokTuple) (ConE '(:)) (Just (VarE restName)))))
                  []
              ]
        [] -> error ("Hasp.Codegen.Unfused: bad rule index " <> show rIdx)

emitLexAction ::
  LexEnv s ->
  (Some t -> Int) ->
  LexAction StagedAct s t ->
  Exp ->
  Exp ->
  Q (Int, Exp)
emitLexAction env tokIdOf act startExp endPosExp = do
  let startC = unsafeCodeCoerce (pure startExp)
      endC = unsafeCodeCoerce (pure endPosExp)
  case act of
    LexSkip -> error "Hasp.Codegen.Unfused: unexpected LexSkip in token rule"
    LexEmitUnit tk -> pure (tokIdOf (mkSome tk), ConE '())
    LexEmitConst tk c -> do
      v <- unTypeCode (applyStaged c [||()||])
      pure (tokIdOf (mkSome tk), v)
    LexEmitSlice tk -> do
      v <- unTypeCode (env.lenvSlice startC endC)
      pure (tokIdOf (mkSome tk), v)
    LexEmitWith tk f -> do
      v <- unTypeCode (applyStaged f (env.lenvSlice startC endC))
      pure (tokIdOf (mkSome tk), v)
    LexEmitInt tk -> do
      v <- unTypeCode (env.lenvParseInt startC endC)
      pure (tokIdOf (mkSome tk), v)

-- ---------------------------------------------------------------------------
-- Staged Unfused DGNF Parser Emission
-- ---------------------------------------------------------------------------

emitUnfusedNT ::
  (Some t -> Int) ->
  M.Map Int Name ->
  M.Map Int Name ->
  (Int, SomeNTDef StagedAct t) ->
  Q Dec
emitUnfusedNT tokIdOf ntNames loopNames (nid, SomeNTDef NTDef{ntTerms, ntEps}) = do
  tsName <- newName "_ts"
  tagName <- newName "_tag"
  payName <- newName "_pay"
  offName <- newName "_off"
  restName <- newName "_rest"

  eofRes <- case ntEps of
    Just epsAct -> do
      v <- unTypeCode (applyStaged epsAct [||()||])
      pure $ AppE (ConE 'Right) (TupE [Just v, Just (ConE '[])])
    Nothing ->
      pure $ AppE (ConE 'Left) (TupE [Just (intLit (-1)), Just (intLit nid)])

  defaultRes <- case ntEps of
    Just epsAct -> do
      v <- unTypeCode (applyStaged epsAct [||()||])
      pure $ AppE (ConE 'Right) (TupE [Just v, Just (VarE tsName)])
    Nothing ->
      pure $ AppE (ConE 'Left) (TupE [Just (VarE offName), Just (intLit nid)])

  termMatches <-
    mapM
      ( \(TermProd tok tailSeq) -> do
          let tid = tokIdOf (mkSome tok)
              coerced = AppE (VarE 'unsafeCoerce) (VarE payName)
          rhs <- emitUnfusedSeq ntNames loopNames tailSeq coerced (VarE restName)
          pure $ Match (intPat tid) (NormalB rhs) []
      )
      ntTerms

  let nonEmptyBody =
        CaseE
          (VarE tagName)
          (termMatches <> [Match WildP (NormalB defaultRes) []])
      body =
        CaseE
          (VarE tsName)
          [ Match (ConP '[] [] []) (NormalB eofRes) []
          , Match
              (InfixP (TupP [VarP tagName, VarP payName, VarP offName]) '(:) (VarP restName))
              (NormalB nonEmptyBody)
              []
          ]
  pure $ FunD (ntNames M.! nid) [Clause [VarP tsName] (NormalB body) []]

emitUnfusedLoop ::
  (Some t -> Int) ->
  M.Map Int Name ->
  M.Map Int Name ->
  (Int, SomeLoopDef StagedAct t) ->
  Q Dec
emitUnfusedLoop tokIdOf ntNames loopNames (lid, SomeLoopDef (LoopDef _ stepAct terms _)) = do
  accName <- newName "_acc"
  tsName <- newName "_ts"
  tagName <- newName "_tag"
  payName <- newName "_pay"
  restName <- newName "_rest"
  itemName <- newName "_item"
  nextTsName <- newName "_nts"
  errName <- newName "_err"
  let loopFn = loopNames M.! lid
      doneExp = AppE (ConE 'Right) (TupE [Just (VarE accName), Just (VarE tsName)])

  termMatches <-
    mapM
      ( \(TermProd tok tailSeq) -> do
          let tid = tokIdOf (mkSome tok)
              coerced = AppE (VarE 'unsafeCoerce) (VarE payName)
          seqExp <- emitUnfusedSeq ntNames loopNames tailSeq coerced (VarE restName)
          nextAcc <- unTypeCode (applyStaged stepAct (unsafeCodeCoerce (pure (TupE [Just (VarE accName), Just (VarE itemName)]))))
          let rhs =
                CaseE
                  seqExp
                  [ Match (ConP 'Left [] [VarP errName]) (NormalB (AppE (ConE 'Left) (VarE errName))) []
                  , Match
                      (ConP 'Right [] [TupP [VarP itemName, VarP nextTsName]])
                      (NormalB (app (VarE loopFn) [nextAcc, VarE nextTsName]))
                      []
                  ]
          pure $ Match (intPat tid) (NormalB rhs) []
      )
      terms

  let body =
        CaseE
          (VarE tsName)
          [ Match (ConP '[] [] []) (NormalB doneExp) []
          , Match
              (InfixP (TupP [VarP tagName, VarP payName, WildP]) '(:) (VarP restName))
              (NormalB (CaseE (VarE tagName) (termMatches <> [Match WildP (NormalB doneExp) []])))
              []
          ]
  pure $ FunD loopFn [Clause [BangP (VarP accName), VarP tsName] (NormalB body) []]

emitUnfusedSeq ::
  M.Map Int Name ->
  M.Map Int Name ->
  NTSeq StagedAct x r ->
  Exp ->
  Exp ->
  Q Exp
emitUnfusedSeq ntNames loopNames seq0 valExp tsExp = case seq0 of
  NTNil -> pure $ AppE (ConE 'Right) (TupE [Just valExp, Just tsExp])
  NTCons nid rest -> do
    xName <- newName "_x"
    ts' <- newName "_ts"
    errName <- newName "_err"
    cont <- emitUnfusedSeq ntNames loopNames rest (TupE [Just valExp, Just (VarE xName)]) (VarE ts')
    pure $
      CaseE
        (AppE (VarE (ntNames M.! unNTId nid)) tsExp)
        [ Match (ConP 'Left [] [VarP errName]) (NormalB (AppE (ConE 'Left) (VarE errName))) []
        , Match (ConP 'Right [] [TupP [VarP xName, VarP ts']]) (NormalB cont) []
        ]
  NTMap act rest -> do
    v' <- unTypeCode (applyStaged act (unsafeCodeCoerce (pure valExp)))
    emitUnfusedSeq ntNames loopNames rest v' tsExp
  NTLoop lid rest -> do
    accRes <- newName "_ar"
    ts' <- newName "_ts"
    errName <- newName "_err"
    cont <- emitUnfusedSeq ntNames loopNames rest (VarE accRes) (VarE ts')
    pure $
      CaseE
        (app (VarE (loopNames M.! unLoopId lid)) [valExp, tsExp])
        [ Match (ConP 'Left [] [VarP errName]) (NormalB (AppE (ConE 'Left) (VarE errName))) []
        , Match (ConP 'Right [] [TupP [VarP accRes, VarP ts']]) (NormalB cont) []
        ]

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
  | otherwise = foldr (emitRangeBranch bName) defaultExp branches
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
