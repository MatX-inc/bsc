module AConv (aConv, aTypeConv, isLocalAId) where

import Util(itos, headOrErr, initOrErr, lastOrErr, log2, concatMapM, makePairs)
import qualified Data.Map as M
import qualified Data.Set as S
import Control.Monad(when, unless, liftM, forM, zipWithM, foldM)
import Control.Monad.Except(throwError)
import Control.Monad.State(StateT, runStateT, gets, get, put)
import Control.Monad.Reader(ReaderT, runReaderT, withReaderT, ask)
import PPrint(ppReadable, ppString)
import PFPrint(pfpString)
import Position
import Id
import FStringCompat
import Flags(Flags)
import PreStrings(sSigned)
import PreIds(idBit, idActionValue_, idAVAction_, idAVValue_, idClockOsc, idClockGate,
              idInout_, idPrimArray, idPrimPair, idPrimFst, idPrimSnd, idPrimUnit)
import Pragma
import DefProp(DefProp(..), defPropsHasNoCSE)
import Error(internalError, EMsg, WMsg, ErrMsg(..),
             ErrorHandle, bsError, bsWarning)
import ISyntax
import ISyntaxUtil
import ITransform(iTransExpr, iTransBoolExpr)
import Data.Bits(shiftL)
import qualified Data.List as L
import Data.List(genericLength, nub)
import Data.Maybe(fromMaybe, listToMaybe)
import IntLit(IntLit(..), ilDec, ilSizedDec, ilBin)
import ASyntax
import ASyntaxUtil
import GenWrapUtils(isGenId, dropGenSuffixId)
import Prim
import VModInfo(lookupOutputClockWires, lookupOutputResetWire,
                lookupIfcInoutWire, vArgs, VArgInfo(..),
                vName, vFields, VFieldInfo(..), VName(..), getVNameString)
import SignalNaming
import InstNodes(mkInstTree)
import LinForm(termsLF)
import SizeDomain(SizeDomain, ReqDomain, CmpOp(..), Itv(..), SatResult(..),
                  sdParams, sdParamSet, addSizeFacts, isDomainEmpty,
                  mkSizeDomainFromFacts, mkReqDomain, evalItv, decideCmp,
                  decideCmpBounded, projectBoundedSize,
                  ProjReqResult(..), projectBoundedReqEx, expandMul,
                  sizeLowerBound, reqLowerBound, reqMayBeZero,
                  recordReq, getSizeReqs, solveSizeDomain,
                  iTypeOpReqs, aSizeOpReqs, aSizeIntermReqs, aSizeVerilogWidthReqs)
import SizeParamSupport(SizePolyReason(..), sizePolyUnsupported)

-- import Wires

-- Used by commented-out makeIdMap
--import Data.Char(isDigit)
--import Util(sortGroup)
--import PreStrings(fsUnderscore)

--import Debug.Trace


-- =====
-- Naming conventions

-- XXXX  This will need overhauling

aconvPref :: String
aconvPref = "__d"

-- This is used by AExpand
isLocalAId :: Id -> Bool
isLocalAId i = isBadId i || isFromRHSId i

-- =====

-----
-- Conversion monad.

type CSEMap = M.Map AExpr (AId, AType, AExpr)

type IEDefMap = M.Map Id (AExpr, [DefProp])
data AState = AState {
        errHandle :: ErrorHandle,
        varNo :: !Int, -- for new variable names
        cseMap :: CSEMap, -- for CSE
        lpCseMap :: CSEMap, -- for localparam CSE in parameter/$clog2 positions
        lpDefList :: [ADef], -- localparam defs in creation (dependency) order
        stVarMap :: IdMap, -- I-expr names to A-expr names
        ieDefMap :: IEDefMap, -- accumulated definitions
        flags :: Flags, -- to hold the flags on the Monad
        sizeParamList :: [Id], -- module size parameter Ids in declaration order
        sizeParamSet :: S.Set Id, -- module size parameter Ids
        acSizeDomain :: SizeDomain, -- module numeric proviso/requirement domain
        acReqDomain :: ReqDomain, -- module requirement-derived domain (for unconditional non-zero guards)
        sizeReqs :: [SizeReq], -- size requirements collected during AConv
        acGenBlocks :: [AGenBlock], -- parameterized generate-for blocks
        acGenVars :: M.Map Id (ASize, ASize), -- active generate-for loop genvars with [lo, hi] bounds
        acBranchGuards :: [(ASize, ASize)], -- active PrimIf reachability guards (a >= b) over genvars
        acLocalVars :: M.Map Id AExpr, -- local let-bound gen-block variables
        wmsgs :: [WMsg] -- to hold accumulated warnings
        }

type IdMap = M.Map Id Id

type M = ReaderT Bool (StateT AState (Either EMsg))

aInitState :: ErrorHandle -> IdMap -> Flags -> [Id] -> SizeDomain -> ReqDomain -> AState
aInitState errh svm flags splist sd rd =
    AState {
             errHandle = errh,
             varNo = 1,
             cseMap = M.empty,
             lpCseMap = M.empty,
             lpDefList = [],
             stVarMap = svm,
             ieDefMap = M.empty,
             flags = flags,
             sizeParamList = splist,
             sizeParamSet = S.fromList splist,
             acSizeDomain = sd,
             acReqDomain = rd,
             sizeReqs = [],
             acGenBlocks = [],
             acGenVars = M.empty,
             acBranchGuards = [],
             acLocalVars = M.empty,
             wmsgs = []
           }

getMap :: M (M.Map AExpr (AId, AType, AExpr))
getMap = liftM cseMap (get)

-- generate an identifier from an expression and add a unique suffix:
-- e.g., x_PLUS_5__d323
newAIdFromAExpr :: Position -> AExpr -> M AId
newAIdFromAExpr p expr = do
        s <- get
        let n = varNo s
            new_name = signalNameFromAExpr expr ++ "_" ++ aconvPref ++ itos n
            new_id = setFromRHSId $ mkId p (mkFString new_name)
            new_id' = if (isSignCast expr)
                      then setSignedId new_id
                      else new_id
        put (s { varNo = n+1 })
        return new_id'
  where isSignCast (AFunCall { ae_funname = name }) = name == sSigned
        isSignCast _ = False

addMap :: AExpr -> AId -> AType -> M ()
addMap e i t = do
        s <- get
        put (s { cseMap = M.insert e (i, t, e) (cseMap s) })

findLocalParam :: AExpr -> AType -> Position -> M (AId, AType, AExpr)
findLocalParam e t pos = do
        m <- gets lpCseMap
        case M.lookup e m of
         Just ite -> return ite
         Nothing -> do
                i <- newAIdFromAExpr pos e
                s <- get
                put (s { lpCseMap = M.insert e (i, t, e) (lpCseMap s)
                       , lpDefList = ADef i t e [DefP_LocalParam] : lpDefList s })
                return (i, t, e)

transId :: Id -> M Id
transId i = do s <- get
               return (trId (stVarMap s) i)

getDA :: M IEDefMap
getDA = liftM ieDefMap (get)

addDA :: Id -> AExpr -> [DefProp] -> M ()
addDA i e p = do s <- get
                 -- traceM $ "addDa adding " ++ ppReadable (i,p)
                 put (s { ieDefMap = M.insert i (e,p) (ieDefMap s) })

addWarning :: WMsg -> M ()
addWarning w = do s <- get
                  put (s {wmsgs = w:(wmsgs s)})

-- Universally project a SizeReq over active generate-for loop genvars (with
-- any branch reachability guards `a >= b`), returning module-parameter-only
-- requirements or a clean unsupported error if projection is non-exact or leaks
-- a genvar.
projectGenSizeReq :: SizeDomain
                  -> M.Map Id (ASize, ASize)
                  -> [(ASize, ASize)]
                  -> SizeReq
                  -> Either EMsg [SizeReq]
projectGenSizeReq sd bmap branchGuards req0
    | M.null bmap && null branchGuards = Right [req0]
    | S.disjoint reqVars bkeys && null branchGuards = Right [req0]
    | isDomainEmpty bsd ||
      decideCmpBounded bsd bmap CmpLE (sr_rhs req0) (sr_lhs req0) == Just True = Right []
    | otherwise =
        case projectBoundedReqEx bsd bmap req0 of
          ProjExact req  -> finalize True req
          ProjApprox req -> finalize False req
          ProjUnprojectable ->
              Left (sizePolyUnsupported (sr_pos req0) SPRSymIdxReq (sdParams sd))
  where
    bkeys = M.keysSet bmap
    pSet  = sdParamSet sd
    reqVars = S.union (freeSizeVars (sr_lhs req0)) (freeSizeVars (sr_rhs req0))
    varGuards =
        [ (normSizeExpr maxDiff, SizeConst 0)
        | v <- S.toList (S.intersection reqVars bkeys)
        , Just (lo, hi) <- [M.lookup v bmap]
        , let restMap = M.delete v bmap
        , Just (_, maxDiff) <- [projectBoundedSize sd restMap (normSizeExpr (hi - lo))]
        , S.disjoint (freeSizeVars maxDiff) bkeys
        ]
    allGuards = branchGuards ++ varGuards
    bsd = if null allGuards
          then sd
          else addSizeFacts [ SFGe a b | (a, b) <- allGuards ] sd
    finalize isExact req =
        let fvs = S.union (freeSizeVars (sr_lhs req)) (freeSizeVars (sr_rhs req))
            hasLeakedVar =
                not (S.disjoint fvs bkeys) ||
                (not (null (sdParams sd)) && not (S.isSubsetOf fvs pSet))
        in  if hasLeakedVar
              then Left (sizePolyUnsupported (sr_pos req0) SPRSymIdxReq (sdParams sd))
            else if isDomainEmpty bsd ||
                    decideCmp bsd CmpLE (sr_rhs req) (sr_lhs req) == Just True
              then Right []
            else if not isExact
              then Left (sizePolyUnsupported (sr_pos req0) SPRSymIdxReq (sdParams sd))
            else
              let anyGuardFalse =
                      any (\(a, b) -> decideCmp sd CmpLT a b == Just True) allGuards
                  guardActive (a, b) =
                      decideCmp sd CmpLE b a /= Just True &&
                      decideCmp (addSizeFacts [SFGe (normSizeExpr (b - SizeConst 1)) a] sd)
                                CmpLE (sr_rhs req) (sr_lhs req) /= Just True
                  activeGuards = filter guardActive allGuards
              in  if anyGuardFalse
                    then Right []
                  else if null activeGuards
                    then Right [req]
                  else
                    let l  = sr_lhs req
                        r  = sr_rhs req
                        y  = normSizeExpr (r - l)
                        xs = [ normSizeExpr (a - b + SizeConst 1) | (a, b) <- activeGuards ]
                        reqCond =
                          if decideCmp bsd CmpLE (SizeConst 1) y == Just True
                            then case activeGuards of
                                   [(a, b)] ->
                                       req { sr_lhs = normSizeExpr (b - SizeConst 1)
                                           , sr_rhs = a }
                                   _ ->
                                       case xs of
                                         (x0:xrest) ->
                                             req { sr_lhs = SizeConst 0
                                                 , sr_rhs = L.foldl' sizeMin x0 xrest }
                                         [] -> req
                            else req { sr_lhs = SizeConst 0
                                     , sr_rhs = L.foldl' sizeMin y xs }
                    in  Right [reqCond]

-- Refine active genvar bounds across a symbolic Integer comparison condition
-- (including PrimBNot/PrimBAnd/PrimBOr) so guarded slices like
-- `if (gi == 0) 0 else x[gi*8-1:(gi-1)*8]` verify cleanly in AConv.
refineACGenVars :: SizeDomain
                -> M.Map Id (ASize, ASize)
                -> IExpr a
                -> (Maybe (M.Map Id (ASize, ASize), [(ASize, ASize)]),
                    Maybe (M.Map Id (ASize, ASize), [(ASize, ASize)]))
refineACGenVars sd bmap0 cnd0
    | M.null bmap0 = (Nothing, Nothing)
    | otherwise = go cnd0
  where
    mergeRef Nothing m2 = m2
    mergeRef m1 Nothing = m1
    mergeRef (Just (m1, g1)) (Just (m2, g2)) =
        Just (M.unionWith (\(lo1, hi1) (lo2, hi2) -> (sizeMax lo1 lo2, sizeMin hi1 hi2)) m1 m2,
              g1 ++ g2)

    projectGuard exclV a b =
        let restMap = M.delete exclV bmap0
            diff = normSizeExpr (a - b)
        in  if M.null restMap || S.disjoint (freeSizeVars diff) (M.keysSet restMap)
              then if S.notMember exclV (freeSizeVars diff)
                     then [(a, b)]
                     else []
              else case projectBoundedSize sd restMap diff of
                     Just (_, maxDiff)
                       | S.disjoint (freeSizeVars maxDiff) (M.keysSet bmap0) ->
                           [(normSizeExpr maxDiff, SizeConst 0)]
                     _ -> []

    finalizeGuards Nothing = Nothing
    finalizeGuards (Just (m', gs)) =
        let intervalGs =
                concat [ projectGuard v hi' lo'
                       | (v, (lo', hi')) <- M.toList m'
                       , case M.lookup v bmap0 of
                           Just (lo0, hi0) -> lo' /= lo0 || hi' /= hi0
                           Nothing         -> False ]
        in  Just (m', gs ++ intervalGs)

    go (ICon _ (ICValue { iValDef = d })) = go d
    go (IAps (ICon _ (ICPrim _ PrimBNot)) _ [inner]) =
        let (t, f) = go inner in (f, t)
    go (IAps (ICon _ (ICPrim _ PrimBAnd)) _ [x, y]) =
        let (tX, _) = go x
            (tY, _) = go y
        in  (finalizeGuards (mergeRef tX tY), Nothing)
    go (IAps (ICon _ (ICPrim _ PrimBOr)) _ [x, y]) =
        let (_, eX) = go x
            (_, eY) = go y
        in  (Nothing, finalizeGuards (mergeRef eX eY))
    go (IAps (ICon _ (ICPrim _ op)) _ [e1, e2])
      | op `elem` [PrimIntegerEQ, PrimIntegerLE, PrimIntegerLT]
      , Just s1 <- iExprToIntSize e1
      , Just s2 <- iExprToIntSize e2 =
        let diff = expandMul (normSizeExpr (SizeSub s1 s2))
            lf   = toSizeLin diff
            gvTerms = [ (v, c) | (SizeVar v, c) <- termsLF lf, M.member v bmap0 ]
        in  case gvTerms of
              [(v, coeff)]
                | coeff == 1 || coeff == (-1)
                , Just (lo, hi) <- M.lookup v bmap0 ->
                  let rhs = if coeff == 1
                              then normSizeExpr (SizeSub (SizeVar v) diff)
                              else normSizeExpr (SizeAdd (SizeVar v) diff)
                      mkRes lo' hi' =
                          let m' = M.insert v (lo', hi') bmap0
                              gs = projectGuard v hi' lo'
                          in  Just (m', gs)
                  in  if S.member v (freeSizeVars rhs)
                        then (Nothing, Nothing)
                        else case (op, coeff == 1) of
                          (PrimIntegerEQ, _) ->
                              let tRes = mkRes (sizeMax lo rhs) (sizeMin hi rhs)
                                  eRes
                                    | decideCmp sd CmpEQ rhs lo == Just True =
                                        mkRes (normSizeExpr (lo + SizeConst 1)) hi
                                    | decideCmp sd CmpEQ rhs hi == Just True =
                                        mkRes lo (normSizeExpr (hi - SizeConst 1))
                                    | otherwise = Nothing
                              in  (tRes, eRes)
                          (PrimIntegerLE, True) ->
                              (mkRes lo (sizeMin hi rhs),
                               mkRes (sizeMax lo (normSizeExpr (rhs + SizeConst 1))) hi)
                          (PrimIntegerLE, False) ->
                              (mkRes (sizeMax lo rhs) hi,
                               mkRes lo (sizeMin hi (normSizeExpr (rhs - SizeConst 1))))
                          (PrimIntegerLT, True) ->
                              (mkRes lo (sizeMin hi (normSizeExpr (rhs - SizeConst 1))),
                               mkRes (sizeMax lo rhs) hi)
                          (PrimIntegerLT, False) ->
                              (mkRes (sizeMax lo (normSizeExpr (rhs + SizeConst 1))) hi,
                               mkRes lo (sizeMin hi rhs))
                          _ -> (Nothing, Nothing)
              _ -> (Nothing, Nothing)
    go _ = (Nothing, Nothing)

addSizeReq :: SizeReq -> M ()
addSizeReq r = do
    s <- get
    case projectGenSizeReq (acSizeDomain s) (acGenVars s) (acBranchGuards s) r of
      Left emsg -> throwError emsg
      Right rs  -> put (s { sizeReqs = rs ++ sizeReqs s })

addGenBlock :: AGenBlock -> M ()
addGenBlock gb = do
    s <- get
    put (s { acGenBlocks = gb : acGenBlocks s })

withACGenVar :: Id -> ASize -> ASize -> M a -> M (a, [ADef])
withACGenVar gvId lo hi act = do
    s0 <- get
    put (s0 { sizeParamSet   = S.insert gvId (sizeParamSet s0)
            , acGenVars      = M.insert gvId (lo, hi) (acGenVars s0)
            , acBranchGuards = []
            , acLocalVars    = M.empty
            , lpCseMap       = M.empty
            , lpDefList      = [] })
    res <- act
    s1 <- get
    let localLps = reverse (lpDefList s1)
    put (s1 { sizeParamSet   = sizeParamSet s0
            , acGenVars      = acGenVars s0
            , acBranchGuards = acBranchGuards s0
            , acLocalVars    = acLocalVars s0
            , lpCseMap       = lpCseMap s0
            , lpDefList      = lpDefList s0 })
    return (res, localLps)

-- Lower a generate-for expression body whose shared genvar-dependent DAG nodes
-- were hoisted by `inlineGenVarRefs` into a linear `ILam` let-chain.
aGenExpr :: Bool -> IExpr a -> M AExpr
aGenExpr isConstParam (ICon _ (ICValue { iValDef = d })) = aGenExpr isConstParam d
aGenExpr isConstParam (IAps (ILam lid ty inner) [] [rhs]) = do
    rhs' <- aExpr rhs
    let ty' = aTypeConv lid ty
        props = if isConstParam then [DefP_LocalParam] else []
    aid <- newGenOutId (getIdPosition lid) "gen_let"
    s0 <- get
    put (s0 { lpDefList   = ADef aid ty' rhs' props : lpDefList s0
            , acLocalVars = M.insert lid (ASDef ty' aid) (acLocalVars s0) })
    aGenExpr isConstParam inner
aGenExpr _ e = aExpr e

newGenOutId :: Position -> String -> M AId
newGenOutId pos prefix = do
    s <- get
    let n = varNo s
        new_id = setFromRHSId $ mkId pos (mkFString (prefix ++ aconvPref ++ itos n))
    put (s { varNo = n + 1 })
    return new_id


getFlags :: M Flags
getFlags = liftM flags (get)

{-
getWMsgs :: M [WMsg]
getWMsgs = M $ \ s -> (s, wmsgs s)
-}

-----

aConv :: ErrorHandle -> [PProp] -> Flags -> IModule a -> IO APackage
aConv errh pps flags imod =
    let itr = makeIdMap (map fst (imod_state_insts imod))
        splist = map fst (imod_type_args imod)
        sd0 = mkSizeDomainFromFacts splist (imod_size_facts imod) []
        rd0 = mkReqDomain splist (imod_size_reqs imod)
        state = aInitState errh itr flags splist sd0 rd0
    in  case runStateT (runReaderT (aDo imod) False) state of
          Left emsg -> bsError errh [emsg]
          Right (apkg, s) ->
              do
                  let wmessages = wmsgs s
                  when ((not . null) wmessages) $ bsWarning errh wmessages
                  return apkg


-- This checks for methods which are calling tasks or foreign functions.
-- Such calls cannot be guaranteed to output in TRS order, and thus a
-- warning is issued.  This returns a list of offending methods and the
-- positions of task/function calls inside them.
checkForeign :: AIFace -> M [(AId, [Position])]
checkForeign (AIDef { }) = return []
checkForeign (AIClock { }) = return []
checkForeign (AIReset { }) = return []
checkForeign (AIInout { }) = return []
checkForeign a@(AIAction { }) =
    checkForeignInRules (aif_name a) (aif_body a)
checkForeign a@(AIActionValue { }) =
    checkForeignInRules (aif_name a) (aif_body a)

checkForeignInRules :: AId -> [ARule] -> M [(AId, [Position])]
checkForeignInRules method rs =
    let foreign_poss =
            [getPosition i | (ARule { arule_actions = as }) <- rs,
                             (AFCall { aact_objid = i }) <- as] ++
            -- task actions are foreign function calls too
            [getPosition i | (ARule { arule_actions = as }) <- rs,
                             (ATaskAction { aact_objid = i }) <- as]
        filtered_poss = nub $ filter isUsefulPosition foreign_poss
    in  if (not (null foreign_poss))
        then return [(method, filtered_poss)]
        else return []


aDo :: IModule a -> M APackage
aDo imod@(IModule mi fmod be wi ps iks its clks rsts itvs pts idefs rs ifc ffcalNo cmap imod_reqs _imod_facts) = do
        flags <- getFlags

        -- AVInst keeps the types of method ports
        let tsConv :: Id -> [IType] -> ([[AType]], Maybe AType, [AType])
            tsConv i ts =
                let inputs = initOrErr "tsConv" ts
                    res = lastOrErr "tsConv" ts
                    in_types = map (aTupleTypesConv i) inputs
                    (en_type, val_type)
                      | isitActionValue_ res
                          = (Just (ATBit 1), aTupleTypesConv i (getAV_Type res))
                      | isActionType res
                          = (Just (ATBit 1), [])
                      | otherwise
                          = (Nothing, aTupleTypesConv i res)
                in (in_types, en_type, val_type)

        let (IRules sps irule_list) = rs
        arule_list <- mapM aRule irule_list
        --trace ("aDo rules extracted") $ return ()

        let lookupInstPorts  i = fromMaybe (M.empty) (M.lookup i pts)
            convStateInst (i0, IStateVar _b ui _ v es sargs t tss _ _ _hnames) = do
                i <- transId i0
                case isGenStateArrayModName (getVNameString (vName v)) of
                  Just regKind -> do
                      let i' = addIdProp i IdPProbe
                          lenSz = fromMaybe (internalError "AConv.aDo: missing gen state array len")
                                            (lookup (VName "len") sargs)
                          elemSz = fromMaybe (internalError "AConv.aDo: missing gen state array width")
                                             (lookup (VName "width") sargs)
                          argPairs = zip (vArgs v) es
                          gvId = case [ vid | (Param (VName "genvar"), ICon vid (ICSize _ (SizeVar _))) <- argPairs ] of
                                   (vid:_) -> vid
                                   [] -> internalError ("AConv.aDo: missing genvar for " ++ ppReadable i0)
                          mInitExpr = listToMaybe [ e | (Param (VName "init"), e) <- argPairs ]
                          clkExpr = case [ e | (ClockArg _, e) <- argPairs ] of
                                      (e:_) -> e
                                      [] -> internalError ("AConv.aDo: missing CLK for " ++ ppReadable i0)
                          mRstExpr = listToMaybe [ e | (ResetArg _, e) <- argPairs ]
                      (mInitA, initLps) <- case mInitExpr of
                                             Just e -> do
                                               let len' = normSizeExpr lenSz
                                               (e', lps) <- withACGenVar gvId (SizeConst 0) (normSizeExpr (len' - SizeConst 1))
                                                                         (withReaderT (const True) (aGenExpr True e))
                                               return (Just e', lps)
                                             Nothing -> return (Nothing, [])
                      clkA <- aExpr clkExpr
                      mRstA <- forM mRstExpr aExpr
                      let findMeth nm =
                              case [ vf_name fld | fld@(Method {}) <- vFields v
                                                 , getIdBaseString (vf_name fld) == nm ] of
                                (mid:_) -> mid
                                [] -> internalError ("AConv.aDo: missing method " ++ nm ++ " on " ++ ppReadable i0)
                          readId  = findMeth "read"
                          writeId = findMeth "write"
                          qOutId   = mkMethId i' readId  Nothing (MethodResult Nothing)
                          dInId    = mkMethId i' writeId Nothing (MethodArg 1 Nothing)
                          laneEnId = mkMethId i' writeId Nothing (MethodArg 2 Nothing)
                          enId     = mkMethId i' writeId Nothing MethodEnable
                          gb = AGenStateArray {
                                   ags_name       = i',
                                   ags_kind       = regKind,
                                   ags_var        = gvId,
                                   ags_len        = normSizeExpr lenSz,
                                   ags_elem_w     = normSizeExpr elemSz,
                                   ags_init       = mInitA,
                                   ags_clk        = clkA,
                                   ags_rst        = mRstA,
                                   ags_q_out      = qOutId,
                                   ags_d_in       = dInId,
                                   ags_lane_en    = laneEnId,
                                   ags_en         = enId,
                                   ags_local_defs = initLps
                               }
                      return (Left gb)
                  Nothing -> do
                      let portTypes = lookupInstPorts (Just i0)
                      es' <- zipWithM aExprArg (vArgs v) es
                      return (Right (AVInst (addIdProp i IdPProbe)
                                            (aTypeConv i t)
                                            ui
                                            (map (tsConv i) tss)
                                            portTypes
                                            v
                                            es'
                                            sargs
                                            []))
        instResults <- mapM convStateInst itvs
        let stateGenBlocks = [ gb | Left gb <- instResults ]
            aitvs          = [ avi | Right avi <- instResults ]

        aifc <- mapM (aIface flags) ifc

        -- Check whether there are any methods calling tasks or foreign funcs,
        -- which need to be warned about
        methodss_to_warn <- mapM checkForeign aifc
        let methods_to_warn = concat methodss_to_warn
            meth_info_digested =
                map (\(i,poss) -> (pfpString i, getPosition i, poss))
                    methods_to_warn
        when (not (null methods_to_warn)) $
            addWarning (getPosition mi, WFCall meth_info_digested)

        -- any defs that have the keepEvenUnused property should be forced
        -- to be kept by calling aEDef to add them to maps in the monad
        -- (the result of aEDef is not needed, just the side effects)
        sequence_ [aEDef i e props | IDef i _ e props <- idefs,
                                     hasIdProp i IdP_keepEvenUnused ]

        defMap <- getDA
        cseMap <- getMap
        lpList <- gets lpDefList
        -- traceM $ "defMap = " ++ ppReadable defMap
        -- traceM $ "cseMap = " ++ ppReadable cseMap

        -- Restore original names to CSEd definitions, when possible.
        -- But prevent non-CSE defs from becoming CSE'd into other expressions.
        -- Similar to what is being done in ITransform, in iTransFixupDefNames.
        --
        let -- because we use "aSubst" to perform the substitution,
            -- we are doing an Id-to-Expr subst (not Id-to-Id) so we need to
            -- know the type in order to create the ASDef expr
            cse_ids_map :: M.Map AId (AType, [(AId, [DefProp])])
            cse_ids_map =
                let combineFn (t1, ips1) (_, ips2) = (t1, ips1 ++ ips2)
                in  M.fromListWith  combineFn
                        [ (cse_name, (ty, [(def_name, props)]))
                          | (def_name, ((ASDef ty cse_name), props))
                                <- M.toList defMap ]

            rename_map :: M.Map AId (AType, AId)
            rename_map =
                let -- the CSE name was generated with "newAIdFromAExpr"
                    pickId cse_id (ty, def_ips) =
                        -- filter out the non-CSE defs
                        case (filter (not . defPropsHasNoCSE . snd) def_ips) of
                          -- if they're all non-CSE, keep the CSE name
                          [] -> (ty, cse_id)
                          -- otherwise, filter out the bad names
                          names -> case (filter (not . isBadId . fst) names) of
                                     -- if they're all bad, use the CSE name
                                     [] -> (ty, cse_id)
                                     -- otherwise, take the first def name
                                     ((def_id, _):_) -> (ty, def_id)
                in  M.mapWithKey pickId cse_ids_map

            rename_id name = case (M.lookup name rename_map) of
                               Just (_, new_name) -> new_name
                               Nothing -> name

            -- replace refs to CSE'd names with references to the new name
            subst_map :: M.Map AId AExpr
            subst_map =
                let mapFn (ty, new_name) = ASDef ty new_name
                in  M.map mapFn rename_map

        --traceM("rename_map = " ++ ppReadable (M.toList rename_map))
        --traceM("subst_map = " ++ ppReadable (M.toList subst_map))

        let local_defs :: [ADef]
            local_defs =
                let defs_from_cse =
                        -- XXX props are lost on CSE'd defs
                        [ ADef (rename_id i) t (aSubst subst_map e) []
                          | (_, (i, t, e)) <- M.toList cseMap ]
                    non_cse_defs =
                        [ ADef i (ae_type e) (aSubst subst_map e) props
                          | (i, (e, props)) <- M.toList defMap,
                            defPropsHasNoCSE props ]
                    lp_defs = reverse lpList
                in  lp_defs ++ defs_from_cse ++ non_cse_defs

        reset_list <- mapM (\ir -> do ar <- aReset ir
                                      return (getResetId ir, ar))
                           rsts

        clock_domains <- mapM (\(d, ics) -> do acs <- mapM aClock ics
                                               return (d, acs))
                              clks

        exprGenBlocks <- gets (reverse . acGenBlocks)
        let modName = unQualId (dropGenSuffixId mi)
            apkg_inps = map aAbstractInput its
            apkg_insts = aSubst subst_map aitvs
            apkg_ifcs = aSubst subst_map aifc
            apkg_rules' = aSubst subst_map arule_list
            apkg_gblocks = aSubst subst_map (stateGenBlocks ++ exprGenBlocks)
            paramIds = [ i | (i, _) <- iks ]

        aconv_reqs <- gets sizeReqs
        sd0 <- gets acSizeDomain
        final_reqs <-
            if null paramIds
            then return []
            else do
              sweep_reqs <- case collectAPackageSizeReqs sd0 apkg_inps apkg_ifcs apkg_insts local_defs apkg_rules' apkg_gblocks of
                              Left emsg -> throwError emsg
                              Right rs' -> return rs'
              let itype_op_reqs = collectIModuleTypeOpReqs its itvs idefs rs ifc
                  allRawReqs = imod_reqs ++ itype_op_reqs ++ reverse aconv_reqs ++ sweep_reqs
                  addReq r sd =
                      case recordReq r sd of
                        Right sd' -> Right sd'
                        Left bad  -> Left [bad]
                  res = do sd <- foldM (flip addReq) sd0 allRawReqs
                           case solveSizeDomain sd of
                             UnsatProven bads -> Left bads
                             SatWitness _     -> Right (getSizeReqs sd)
                             SatUnknown       -> Right (getSizeReqs sd)
              case res of
                Right reqs -> return reqs
                Left bads  ->
                    let fmtReq r = showSizeReqCond r ++ " (" ++ ppSizeReason (sr_reason r) ++ ")"
                        msgs = if null bads
                               then ["contradictory module size constraints"]
                               else map fmtReq bads
                    in  throwError (getPosition mi,
                                    ESizeRequirementImpossible (getIdBaseString modName) msgs)

        return  (APackage { apkg_name = modName,
                            apkg_is_wrapped = fmod,
                            apkg_backend = be,
                            apkg_size_params = paramIds,
                            apkg_size_reqs = final_reqs,
                            apkg_unspec_to = Nothing,
                            apkg_inputs = apkg_inps,
                            apkg_external_wires = wi,
                            apkg_external_wire_types = lookupInstPorts Nothing,
                            apkg_clock_domains = clock_domains,
                            apkg_reset_list = reset_list,
                            apkg_state_instances = apkg_insts,
                            apkg_local_defs = local_defs,
                            apkg_rules = apkg_rules',
                            apkg_schedule_pragmas = sps,
                            apkg_interface = apkg_ifcs,
                            apkg_inst_comments = cmap,
                            apkg_inst_tree = mkInstTree imod,
                            apkg_proof_obligations = [],
                            apkg_gen_blocks = apkg_gblocks })

aAbstractInput :: IAbstractInput -> AAbstractInput
aAbstractInput (IAI_Port (i,t)) = (AAI_Port (i, aTypeConv i t))
aAbstractInput (IAI_Clock osc mgate) = (AAI_Clock osc mgate)
aAbstractInput (IAI_Reset r) = (AAI_Reset r)
aAbstractInput (IAI_Inout r n) =
    case iTypeToSizeExpr n of
      Just sz -> AAI_Inout r sz
      Nothing -> internalError ("aAbstractInput: bad Inout_ size: " ++ ppReadable (r, n))

aIface :: Flags -> IEFace a -> M AIFace
aIface flags iface@(IEFace i its maybe_e maybe_rs wp fi) = do
        --trace ("enter " ++ ppReadable i) $ return ()
        -- `its` is grouped by source-language argument (one inner list per
        -- argument); aif_inputs keeps that grouping, with one inner list of
        -- ports per argument (a singleton for an unsplit argument, several for
        -- a struct/tuple argument split into multiple ports by SplitPorts).
        let its' = [ [ (arg_i, aTypeConv arg_i arg_t)
                     | (arg_i, arg_t) <- group ]
                   | group <- its ]
            g = if isRdyId i then aSBool True else ASDef aTBool (mkRdyId i)
        case (maybe_e, maybe_rs) of
          (Nothing, Nothing) -> internalError ("AConv.aIface nothing in it "
                                              ++ ppReadable iface)
          (Just (e, t), Nothing)
            | t == itClock
            -> do
              ac <- case e of
                      ICon _ (ICClock { iClock = c }) -> aClock c
                      _ -> internalError ("AConv.aIface not clock " ++ ppReadable e)
              return $ AIClock i ac fi
            | t == itReset
            -> do
              ar <- case e of
                      ICon _ (ICReset { iReset = r }) -> aReset r
                      _ -> internalError ("AConv.aIFace not reset " ++ ppReadable e)
              return $ AIReset i ar fi
            | isitInout_ t
            -> do
              ar <- case e of
                      ICon _ (ICInout { iInout = r }) -> aInout r
                      _ -> internalError ("AConv.aIFace not inout " ++ ppReadable e)
              return $ AIInout i ar fi
            | t == itAction
              -> internalError ("AConv.aIFace actions should have become rules "
                                ++ ppReadable iface)
            | otherwise
            -> do
              ae <- aExpr e
              return (AIDef i its' wp g (ADef i (aTypeConv i t) ae []) fi [])

          (Nothing, Just rs) -> do
                                   arule_list <- mapM aRule (extractRules rs)
                                   --trace ("exit " ++ ppReadable i) $ return ()
                                   return $ AIAction its' wp g i arule_list fi


          (Just (val_, t), Just rs) -> do
                                   arule_list <- mapM aRule (extractRules rs)
                                   ae <- aExpr val_
                                   --trace ("exit av " ++ ppReadable i) $ return ()
                                   return (AIActionValue its' wp g i arule_list
                                           (ADef i (aTypeConv i t) ae []) fi )
                                   -- should internalError if size(val_)==0 XXX

aRule :: IRule a -> M ARule
aRule (IRule i rps s wp p a orig isl) = do
        --trace ("enter rule " ++ ppReadable i) $ return ()
        p' <- aSExpr p
        as' <- aAction i a
        -- traceM $ "exit rule " ++ ppReadable i
        return (ARule i rps s wp p' as' [] orig)

aReset :: IReset a -> M AReset
aReset r = do
  -- traceM (ppReadable r)
  r' <- case (getResetWire r) of
          IAps (ICon i (ICSel { iConType = itReset })) _ [(ICon vid (ICStateVar {iVar = sv}))] ->
            let i_rstn = lookupOutputResetWire i (getVModInfo sv)
            in  return (mkOutputWire vid i_rstn)
          ICon idNoReset (ICPrim itBit1 PrimResetUnassertedVal) -> do
            return (APrim idNoReset aTBool  PrimResetUnassertedVal [])
          wire_exp -> aSExpr wire_exp
  return (AReset r')

aInout :: IInout a -> M AInout
aInout r = do
  -- traceM (ppReadable r)
  r' <- case (getInoutWire r) of
          e@(IAps (ICon i (ICSel {})) _ [(ICon vid (ICStateVar {iVar = sv}))])
              -> let t = iGetType e
                     i_iot = lookupIfcInoutWire i (getVModInfo sv)
                 in  if (isitInout_ t)
                     then case iTypeToSizeExpr (getInout_Size t) of
                            Just sz -> return (mkIfcInoutN sz vid i_iot)
                            Nothing -> internalError ("aInout: bad Inout_ size: " ++ ppReadable e)
                     else internalError ("aInout: sel not Inout_ type: " ++
                                         ppReadable e)
          e@(ICon _ (ICModPort t)) ->
              if (isitInout_ t)
              then aSExpr e
              else internalError ("aInout: modport not Inout_ type: " ++
                                  ppReadable e)
          e -> internalError ("aInout: unexpected IExpr: " ++ ppReadable e)
  return (AInout r')

aClock :: IClock a -> M AClock
aClock c = do
  case getClockWires c of
    IAps (ICon _ (ICTuple {fieldIds = [f_osc, f_gate]})) _ [e_osc, e_gate] |
      f_osc == idClockOsc && f_gate == idClockGate -> do
        a_osc  <- aSExpr e_osc
        a_gate <- aSExpr e_gate
        return (AClock { aclock_osc = a_osc, aclock_gate = a_gate })
    -- output clock fields
    IAps (ICon i (ICSel { iConType = itClock })) _ [(ICon vid (ICStateVar {iVar = sv}))] ->
        let (i_osc, mi_gate) = lookupOutputClockWires i (getVModInfo sv)
            osc_aexpr = mkOutputWire vid i_osc
            gate_aexpr = case (mi_gate) of
                             Nothing -> aTrue
                             Just i_gate -> -- mkOutputWire vid i_gate
                                            AMGate aTBool vid i
        in  return (AClock { aclock_osc = osc_aexpr,
                             aclock_gate = gate_aexpr })
    _ -> internalError ("AConv.ASClock: " ++ (show c))

-- A wrapped method has () for arguments that have no non-empty ports,
-- we drop them when converting to ASyntax.
dropPrimUnitArgs :: [IExpr a] -> [IExpr a]
dropPrimUnitArgs = filter (not . isPrimUnitArg)
  where
    isPrimUnitArg (ICon i _) = i == idPrimUnit
    isPrimUnitArg _          = False

aSExpr :: IExpr a -> M AExpr
aSExpr e = do
        e' <- aExpr e
        noCSE <- ask
        case e' of
         (ASInt _ _ _) -> return e'
         (ASDef _ _) -> return e'
         (ASPort _ _) -> return e'
         (ASParam _ _) -> return e'
         (ASStr _ _ _) -> return e'
         (ASAny _ _) -> return e'
         (ASClock _ _) -> return e'
         (ASReset _ _) -> return e'
         (ASInout _ _) -> return e'
         _ | noCSE -> return e'
         _ -> do
                (i, t, e'') <- find e' (aType e') (getIExprPosition e)
                return (ASDef t i)

aExprArg :: VArgInfo -> IExpr a -> M AExpr
aExprArg (Param _) = aExprNoCSE
aExprArg _         = aExpr

aExprNoCSE :: IExpr a -> M AExpr
aExprNoCSE e = withReaderT (const True) (aExpr e)

-- Check whether every non-linear suboperation in an ASize has provably
-- non-negative operands, so unsigned `sizeToAExpr` lowering is sound.
allNonNegSizeOps :: SizeDomain -> ASize -> Bool
allNonNegSizeOps sd = go
  where
    isNonNeg x = decideCmp sd CmpLE (SizeConst 0) x == Just True
    go (SizeConst _)    = True
    go (SizeVar _)      = True
    go (SizeAdd a b)    = go a && go b
    go (SizeSub a b)    = go a && go b
    go (SizeMul a b)    = go a && go b
    go (SizeDiv a b)    = isNonNeg a && decideCmp sd CmpLE (SizeConst 1) b == Just True && go a && go b
    go (SizeLog2 a)     = decideCmp sd CmpLE (SizeConst 1) a == Just True && go a
    go (SizeExp2 a)     = isNonNeg a && go a
    go (SizeMax a b)    = isNonNeg a && isNonNeg b && go a && go b
    go (SizeMin a b)    = isNonNeg a && isNonNeg b && go a && go b
    go (SizeIDiv _ _ _) = False

-- Recognize an IExpr as a static size expression strictly from integer literals
-- and exact ICSize nodes whose suboperations are safe for unsigned sizeToAExpr
-- lowering (never decoding arbitrary bit-vector arithmetic, signed min/max, or
-- SizeIDiv). Value parameters (ICModParam) return Nothing so they stay on the
-- dynamic extract path.
iExprToSizeExpr :: SizeDomain -> IExpr a -> Maybe ASize
iExprToSizeExpr _  (ICon _ (ICInt { iVal = IntLit _ _ n })) = Just (SizeConst n)
iExprToSizeExpr sd (ICon _ (ICSize { iConType = ty, iSizeVal = sz }))
    | allNonNegSizeOps sd sz &&
      (decideCmp sd CmpLE (SizeConst 0) sz == Just True || isBit32 ty) = Just sz
  where
    isBit32 (ITAp _ (ITNum 32)) = True
    isBit32 _                   = False
iExprToSizeExpr sd (ICon _ (ICValue { iValDef = e })) = iExprToSizeExpr sd e
iExprToSizeExpr _  _                                  = Nothing

-- Extract an exact Integer-origin or literal bit-extract bound (including
-- SizeIDiv and signed min/max) so SRExtractBounds contracts are preserved
-- even when PrimExtract takes the dynamic lowering fallback.
iExprToBoundSize :: IExpr a -> Maybe ASize
iExprToBoundSize (ICon _ (ICInt { iVal = IntLit _ _ n })) = Just (SizeConst n)
iExprToBoundSize (ICon _ (ICSize { iConType = ITAp _ (ITNum 32), iSizeVal = sz })) = Just sz
iExprToBoundSize (ICon _ (ICValue { iValDef = e })) = iExprToBoundSize e
iExprToBoundSize _ = Nothing

-- Extract an exact ASize from an Integer-typed IExpr (ICInt or ICSize,
-- unwrapping ICValue) for lowering symbolic Integer comparisons to hardware Bool.
iExprToIntSize :: IExpr a -> Maybe ASize
iExprToIntSize (ICon _ (ICInt { iVal = IntLit _ _ n })) = Just (SizeConst n)
iExprToIntSize (ICon _ (ICSize { iSizeVal = sz }))      = Just sz
iExprToIntSize (ICon _ (ICValue { iValDef = e }))       = iExprToIntSize e
iExprToIntSize _                                        = Nothing

-- Canonicalize a static size-parameter extract so every resulting PrimExtract
-- node is an exact slice of width hi - lo + 1 (matching literal-index extract
-- semantics: slice, then zero-extend or resize to the expected result width).
mkStaticExtractM :: Id -> ASize -> AExpr -> ASize -> ASize -> M AExpr
mkStaticExtractM i sz2 e' hi lo = do
    let r = hi - lo + 1
        pos = getIdPosition i
        srcSz = aSize e'
        mkSimple expr = do
            noCSE <- ask
            if noCSE
              then return expr
              else do
                (aid, ty, _) <- find expr (aType expr) pos
                return (ASDef ty aid)
    when (not (isConcreteSize lo && isConcreteSize hi && isConcreteSize srcSz)) $ do
        addSizeReq (SizeReq lo (SizeConst 0) pos SRExtractBounds)
        addSizeReq (SizeReq hi lo pos SRExtractBounds)
        addSizeReq (SizeReq (srcSz - 1) hi pos SRExtractBounds)
    sd <- gets acSizeDomain
    case decideCmp sd CmpLE r sz2 of
      Just False ->
          throwError (pos, EGeneric ("Bluespec evaluation-time error: Bit range [" ++
                                     ppString hi ++ ":" ++ ppString lo ++ "] selects " ++
                                     ppString r ++ " bits but only " ++ ppString sz2 ++
                                     " bits are expected from the result"))
      Nothing ->
          addSizeReq (SizeReq sz2 r pos SRExtractBounds)
      Just True ->
          return ()
    case compareSize r 0 of
      SizeEQ -> return (ASInt i (ATBit sz2) (ilDec 0))
      _ ->
        let slice = APrim i (ATBit r) PrimExtract [e', sizeToAExpr hi, sizeToAExpr lo]
        in case compareSize sz2 r of
             SizeEQ -> return slice
             SizeGT -> do
               slice' <- mkSimple slice
               return (APrim i (ATBit sz2) PrimZeroExt [slice'])
             _ -> do
               -- Result width vs slice width not syntactically equal/greater
               -- (though sz2 >= r is enforced by SizeReq above): zero-extend
               -- to r + sz2 and take [sz2-1:0] so both extracts are canonical
               -- static slices and never generate a negative repeat.
               slice' <- mkSimple slice
               wide' <- mkSimple (APrim i (ATBit (r + sz2)) PrimZeroExt [slice'])
               return (APrim i (ATBit sz2) PrimExtract [wide', sizeToAExpr (sz2 - 1), aNat 0])

aExpr :: IExpr a -> M AExpr
aExpr exp@(IAps (ICon isel (ICPrim _ PrimSelect)) [ITNum i1, ITNum i2, ITNum i3] [e]) = do
        e' <- aSExpr e
        if i2 < i3 && i3-i2 >= i1
           then
            return $ APrim isel (ATBit (fromInteger i1)) PrimExtract [e', aNat (i1+i2-1), aNat i2]
           else
            internalError ("aExpr select: bad bit selection\n" ++
                           ppReadable (getIdPosition isel) ++ ppReadable exp)
aExpr exp@(IAps (ICon isel (ICPrim _ PrimSelect)) [t1, t2, t3] [e])
    | Just k <- iTypeToSizeExpr t1
    , Just i <- iTypeToSizeExpr t2 = do
        e' <- aSExpr e
        let pos = getIdPosition isel
            hi = sizeToAExpr (k + i - 1)
            lo = sizeToAExpr i
        if k == SizeConst 0
          then return $ ASInt isel (ATBit (SizeConst 0)) (ilDec 0)
          else do
            case iTypeToSizeExpr t3 of
              Just tot | not (isConcreteSize k && isConcreteSize i && isConcreteSize tot) -> do
                  addSizeReq (SizeReq k (SizeConst 1) pos SRExtractBounds)
                  addSizeReq (SizeReq i (SizeConst 0) pos SRExtractBounds)
                  addSizeReq (SizeReq tot (k + i) pos SRExtractBounds)
              _ -> return ()
            return $ APrim isel (ATBit k) PrimExtract [e', hi, lo]
aExpr (IAps (ICon i (ICPrim _ PrimExtract)) [t1, _, t2] [e,h,l])
    | Just sz2 <- iTypeToSizeExpr t2 = do
        spset <- gets sizeParamSet
        sd <- gets acSizeDomain
        case (if S.null spset then Nothing else (,) <$> iExprToSizeExpr sd h <*> iExprToSizeExpr sd l) of
          Just (hi, lo) -> do
            e' <- aSExpr e
            mkStaticExtractM i sz2 e' hi lo
          Nothing -> do
            when (not (S.null spset)) $
              case iTypeToSizeExpr t1 of
                Just srcSz -> do
                  let pos = getPosition i
                      mh = iExprToBoundSize h
                      ml = iExprToBoundSize l
                      recBound mb = case mb of
                        Just bsz | not (isConcreteSize srcSz && isConcreteSize bsz) -> do
                            addSizeReq (SizeReq bsz (SizeConst 0) pos SRExtractBounds)
                            addSizeReq (SizeReq (srcSz - 1) bsz pos SRExtractBounds)
                        _ -> return ()
                  recBound mh
                  recBound ml
                  case (mh, ml) of
                    (Just hi, Just lo)
                      | not (isConcreteSize hi && isConcreteSize lo && isConcreteSize srcSz) -> do
                          addSizeReq (SizeReq hi lo pos SRExtractBounds)
                          let r = hi - lo + 1
                          case decideCmp sd CmpLE r sz2 of
                            Just False ->
                                throwError (pos, EGeneric ("Bluespec evaluation-time error: Bit range [" ++
                                                           ppString hi ++ ":" ++ ppString lo ++ "] selects " ++
                                                           ppString r ++ " bits but only " ++ ppString sz2 ++
                                                           " bits are expected from the result"))
                            Nothing -> addSizeReq (SizeReq sz2 r pos SRExtractBounds)
                            Just True -> return ()
                    _ -> return ()
                Nothing -> return ()
            case t1 of
              ITNum i1 -> do
                let n = log2 i1
                errh <- gets errHandle
                es' <- mapM aSExpr [e, eTrunc errh n h, eTrunc errh n l]
                return $ APrim i (ATBit sz2) PrimExtract es'
              _ -> do
                es' <- mapM aSExpr [e, h, l]
                return $ APrim i (ATBit sz2) PrimExtract es'
-- XXX we can remove PrimRange here, or keep it
aExpr (IAps (ICon i (ICPrim _ PrimRange)) _ [_,_,e]) =
        aSExpr e
-- XXX hack to get strings into the compiler (masquerade as integers or bits)
aExpr (IAps (ICon i1 (ICPrim _ PrimIntegerToBit)) _ [IAps (ICon i2 (ICPrim _ PrimStringToInteger)) _ [s]]) =
        aExpr s
-- special case for sign extension, since it depends on the type information
aExpr e@(IAps (ICon i (ICPrim _ PrimSignExt)) [_,_,t] es)
    | Just sz <- iTypeToSizeExpr t = do
        es' <- mapM aSExpr es
        return $ APrim i (ATBit sz) PrimSignExt es'
-- bit-vector replication `{n{e}}`
aExpr (IAps (ICon i (ICPrim _ PrimRepeat)) [n_t, _w_t, vsz_t] [e])
    | Just nSz <- iTypeToSizeExpr n_t
    , Just vszSz <- iTypeToSizeExpr vsz_t = do
        e' <- aSExpr e
        let n' = normSizeExpr nSz
            vsz' = normSizeExpr vszSz
        if n' == SizeConst 0 || vsz' == SizeConst 0
          then return $ ASInt i (ATBit vsz') (ilSizedDec 0 0)
          else if n' == SizeConst 1
          then return e'
          else do
            when (not (isConcreteSize n')) $
                addSizeReq (SizeReq n' (SizeConst 1) (getIdPosition i) (SRNonZeroWidth "repeat count"))
            return $ APrim i (ATBit vsz') PrimRepeat [sizeToAExpr n', e']
-- Parameterized generate-for bit-vector pack: lower body under noCSE with gvId
-- active, emit an AGenPack block, and return its packed output ASDef.
aExpr (IAps (ICon ci (ICPrim _ PrimGenPack)) [len_t, sa_t, vsz_t]
            [ICon gvId (ICSize _ (SizeVar _)), body])
    | Just lenSz <- iTypeToSizeExpr len_t
    , Just elemSz <- iTypeToSizeExpr sa_t
    , Just totSz <- iTypeToSizeExpr vsz_t = do
        let len'  = normSizeExpr lenSz
            elem' = normSizeExpr elemSz
            tot'  = normSizeExpr totSz
            pos   = getIdPosition ci
        (body', bodyLps) <- withACGenVar gvId (SizeConst 0) (normSizeExpr (len' - SizeConst 1))
                                         (withReaderT (const True) (aGenExpr False body))
        outId <- newGenOutId pos "gen_pack"
        addGenBlock (AGenPack {
            agp_out        = outId,
            agp_var        = gvId,
            agp_len        = len',
            agp_elem_w     = elem',
            agp_body       = body',
            agp_local_defs = bodyLps
        })
        return (ASDef (ATBit tot') outId)
-- Parameterized generate-for associative reduction: lower body under noCSE with
-- gvId active, emit an AGenReduce block, and return its result ASDef.
aExpr (IAps (ICon ci (ICPrim _ PrimGenReduce)) [len_t, w_t]
            (ICon _ (ICInt { iVal = IntLit _ _ opCode }) :
             ICon gvId (ICSize _ (SizeVar _)) : body : rest))
    | Just redOp <- intToGenReduceOp opCode
    , Just lenSz <- iTypeToSizeExpr len_t
    , Just elemSz <- iTypeToSizeExpr w_t = do
        let len'  = normSizeExpr lenSz
            elem' = normSizeExpr elemSz
            pos   = getIdPosition ci
        (body', bodyLps) <- withACGenVar gvId (SizeConst 0) (normSizeExpr (len' - SizeConst 1))
                                         (withReaderT (const True) (aGenExpr False body))
        mInit' <- case rest of
                    [initE] -> Just <$> aSExpr initE
                    []      -> return Nothing
                    _       -> internalError ("AConv.aExpr PrimGenReduce: unexpected args")
        outId <- newGenOutId pos "gen_red"
        addGenBlock (AGenReduce {
            agr_out        = outId,
            agr_var        = gvId,
            agr_len        = len',
            agr_elem_w     = elem',
            agr_op         = redOp,
            agr_init       = mInit',
            agr_body       = body',
            agr_local_defs = bodyLps
        })
        return (ASDef (ATBit elem') outId)
-- Lower undecided symbolic Integer comparisons (==, <=, <) over ICSize values
-- to 64-bit hardware Bit 1 comparisons, recording 64-bit intermediate width
-- requirements on both operands.
aExpr (IAps (ICon i (ICPrim _ op)) _ [e1, e2])
    | op `elem` [PrimIntegerEQ, PrimIntegerLE, PrimIntegerLT]
    , Just s1 <- iExprToIntSize e1
    , Just s2 <- iExprToIntSize e2 = do
        sd <- gets acSizeDomain
        gvMap <- gets acGenVars
        let pos = getIdPosition i
            isNonNeg x =
                case projectBoundedSize sd gvMap x of
                  Just (lo, _) ->
                      decideCmp sd CmpLE (SizeConst 0) lo == Just True ||
                      case evalItv sd lo of
                        Itv (Just v) _ -> v >= 0
                        _              -> False
                  Nothing -> False
            needSigned = not (isNonNeg s1 && isNonNeg s2)
            minVal = if needSigned then -(1 `shiftL` 63) else 0
            maxVal = if needSigned then (1 `shiftL` 63) - 1 else (1 `shiftL` 64) - 1
            addBounds x = do
                let Itv mLo mHi = evalItv sd x
                when (needSigned && not (maybe False (>= minVal) mLo)) $
                    addSizeReq (SizeReq x (SizeConst minVal) pos (SRIntermWidth 64))
                unless (maybe False (<= maxVal) mHi) $
                    addSizeReq (SizeReq (SizeConst maxVal) x pos (SRIntermWidth 64))
                mapM_ addSizeReq (aSizeIntermReqs sd pos (SizeConst 64) x)
            mkSimple expr = case expr of
                ASInt {}   -> return expr
                ASDef {}   -> return expr
                ASPort {}  -> return expr
                ASParam {} -> return expr
                _ -> do
                    noCSE <- ask
                    (aid, ty, _) <- if noCSE
                                      then findLocalParam expr (aType expr) pos
                                      else find expr (aType expr) pos
                    return (ASDef ty aid)
        addBounds s1
        addBounds s2
        ea <- aSizeToAExpr sd i pos (SizeConst 64) s1 >>= mkSimple
        eb <- aSizeToAExpr sd i pos (SizeConst 64) s2 >>= mkSimple
        let aop = case (op, needSigned) of
                    (PrimIntegerEQ, _)     -> PrimEQ
                    (PrimIntegerLT, True)  -> PrimSLT
                    (PrimIntegerLT, False) -> PrimULT
                    (PrimIntegerLE, True)  -> PrimSLE
                    (PrimIntegerLE, False) -> PrimULE
                    _                      -> internalError ("AConv.aExpr: unexpected Integer cmp: " ++ show op)
        return (APrim i aTBool aop [ea, eb])
aExpr (IAps (ICon i (ICPrim _ PrimIf)) ts [c, thn, els]) = do
        gvMap <- gets acGenVars
        if M.null gvMap
          then do
            es' <- mapM aSExpr [c, thn, els]
            return $ APrim i (primType PrimIf ts es') PrimIf es'
          else do
            sd <- gets acSizeDomain
            c' <- aSExpr c
            let (mThn, mEls) = refineACGenVars sd gvMap c
                withRef Nothing act = act
                withRef (Just (m', gs')) act = do
                    s0 <- get
                    put (s0 { acGenVars = m', acBranchGuards = gs' ++ acBranchGuards s0 })
                    r <- act
                    s1 <- get
                    put (s1 { acGenVars = acGenVars s0, acBranchGuards = acBranchGuards s0 })
                    return r
            thn' <- withRef mThn (aSExpr thn)
            els' <- withRef mEls (aSExpr els)
            let es' = [c', thn', els']
            return $ APrim i (primType PrimIf ts es') PrimIf es'
aExpr e@(IAps (ICon i (ICPrim _ p)) ts es) | realPrim p = do
        es' <- mapM aSExpr (if p `elem` assocPrims then concatMap (joinOp p) es else es)
        --traceM (ppReadable (es, es'))
        return $ APrim i (primType p ts es') p es'

-- error if "avValue_" is applied to too many arguments
-- (so that the following other case arms can assume this check)
aExpr (IAps (ICon i (ICSel { })) ts (e:es))
    | (i == idAVValue_) && (not (null es))
    = internalError ("aExpr: too many arguments to avValue_: " ++
                     ppReadable es)

aExpr e@(IAps (ICon _ (ICSel {})) _ _) = aSelExpr sels selExpr
    where
      (sels, selExpr) = unfoldICSel e

      unfoldICSel :: IExpr a -> ([(Id, AType)], [IExpr a])
      unfoldICSel e@(IAps (ICon i (ICSel {})) _ [e']) =
          let (sels, a) = unfoldICSel e'
          in  ((i, aTypeConvE e $ iGetType e) : sels, a)
      unfoldICSel e@(IAps (ICon i (ICSel {})) _ a@(_:_)) =
          ([(i, aTypeConvE e $ iGetType e)], a)
      -- a selector is always applied to at least its object operand
      unfoldICSel e@(IAps (ICon _ (ICSel {})) _ []) =
          internalError ("AConv.unfoldICSel: ICSel applied to no arguments:\n" ++
                         ppReadable e)
      unfoldICSel e = ([], [e])

aExpr (IAps (ICon _ (ICCon { iConType = ITAp _ t, conTagInfo = cti })) _ _) | t == itBit1 =
        return $ aSBool (conNo cti /= 0)
aExpr e@(IAps (ICon i (ICForeign { fName = name, isC = isC, foports = Nothing})) ts es) = do
        es' <- mapM aSExpr es
        -- XXX should this ever happen?
        -- assume we do not need applied types,
        -- the foreign function is truly polymorphic
        --let ns = [ n | ITNum n <- ts]
        --traceM("AFunCall1: " ++ name)
        return $ AFunCall (aTypeConvE e (iGetType e)) i name isC es'
aExpr e@(IAps (ICon i (ICForeign { fName = name, isC = False, foports = (Just ops),
                                   fTyVarNames = tvns })) ts es) = do
        es' <- mapM aSExpr es
        let nvals = [ n | ITNum n <- ts ]
        ns <- if length tvns == length nvals
                then return (zip tvns nvals)
                else do
                  splist <- gets sizeParamList
                  if null splist
                    then internalError ("AConv.aExpr ANoInlineFunCall: " ++
                                        "parameter names do not pair with values: " ++
                                        ppReadable (name, tvns, nvals))
                    else throwError (sizePolyUnsupported (getPosition i)
                                                         SPRForeignVerilogFn
                                                         splist)
        let t = aTypeConvE e (iGetType e)
            -- because Classic allows foreign functions to be declared,
            -- we need to check if this is a genwrap generated function
            i' = if isGenId i
                 then dropGenSuffixId i
                 else i
        --traceM("AFunCall2: " ++ name)
        return $ ANoInlineFunCall t i'
                   (ANoInlineFun name ns ops Nothing) es'

aExpr e@(IAps (ICon i _) _ _) | i == idPrimPair = do
        let at = aTypeConvE e (iGetType e)
        aes <- aTupleExpr e
        return (ATuple at aes)

aExpr e@(ICon v (ICModPort { iConType = t })) = return (ASPort (aTypeConvE e t) v)
aExpr e@(ICon v (ICModParam { iConType = t })) = do
        mLocal <- gets (M.lookup v . acLocalVars)
        return (fromMaybe (ASParam (aTypeConvE e t) v) mLocal)
aExpr e@(ICon v (ICMethArg { iConType = t })) = return (ASPort (aTypeConvE e t) v)
aExpr (ICon i (ICValue { iValDef = e })) = aEDef i e []
-- ^this destroys defprops, add them back with "union" in aEDef.
aExpr e@(ICon id (ICInt { iConType = t, iVal = i })) = return $ ASInt id (aTypeConvE e t) i
aExpr e@(ICon cid (ICSize { iConType = t, iSizeVal = sz })) =
    case aTypeConvE e t of
      ATBit dstSz -> do
        sd <- gets acSizeDomain
        aSizeToAExpr sd cid (getPosition cid) dstSz sz
      at -> internalError ("AConv.aExpr: non-Bit ICSize type: " ++ ppReadable (cid, at, sz))
aExpr e@(ICon id (ICReal { iConType = t, iReal = r})) = return $ ASReal id (aTypeConvE e t) r
aExpr e@(ICon id (ICString { iConType = t, iStr = s })) = return $ ASStr id (aTypeConvE e t) s
aExpr e@(ICon _ (ICChar { })) =
  internalError ("aExpr: ICChar: " ++ ppReadable e)
aExpr e@(ICon id (ICUndet { iConType = t, iuKind = u, imVal = mv })) | t /= itString = --trace ("ICAny: " ++ ppDebug e) $
  do mv' <- forM mv aSExpr
     return (ASAny (aTypeConvE e t) mv')
aExpr e@(ICon id (ICUndet { iConType = t })) | t == itString =
  throwError (getPosition id, EGeneric "Attempt to use a raw undetermined string")

aExpr e@(ICon i (ICForeign { iConType = t, fName = name, isC = isC, foports = Nothing})) =
        --trace("AFunCall3: " ++ name) $
        return $ AFunCall (aTypeConvE e t) i name isC []
aExpr e@(ICon i (ICForeign { iConType = t, fName = name, isC = False, foports = (Just ops)})) = do
        let i' = if isGenId i
                 then dropGenSuffixId i
                 else i
        --traceM("AFunCall4: " ++ name)
        return $ ANoInlineFunCall (aTypeConvE e t) i'
                   (ANoInlineFun name [] ops Nothing) []
aExpr e@(IAps (ICon _ (ICUndet { })) _ _) =
    internalError ("AConv.ICUndet application " ++ ppReadable e)

aExpr e@(ICon _ (ICClock { iConType = itClock, iClock = c})) = do
  let at = aTypeConvE e itClock
  ac <- aClock c
  return (ASClock at ac)

aExpr e@(ICon _ (ICReset { iConType = t, iReset = r})) =
   do let at = aTypeConvE e t
      ar <- aReset r
      return (ASReset at ar)

aExpr e@(ICon _ (ICInout { iConType = it, iInout = i})) | (isitInout_ it) = do
  let at = aTypeConvE e it
  ai <- aInout i
  return (ASInout at ai)

aExpr (ICon i _) | i == idPrimUnit = return $ ASInt i (ATBit 0) (ilDec 0)

aExpr e = internalError
              ("AConv.aExpr at " ++ ppString p ++ ":" ++ ppReadable e ++ "\n" ++
               (show p) ++ ":" ++ (showTypeless e))
    where p = getIExprPosition e

aTupleExpr :: IExpr a -> M [AExpr]
aTupleExpr (IAps (ICon i _) [t1, t2] [e1, e2]) | i == idPrimPair = do
        ae1 <- aSExpr e1
        ae2 <- aTupleExpr e2
        return (ae1:ae2)
aTupleExpr (ICon i _) | i == idPrimUnit = return []
aTupleExpr e = fmap (:[]) (aSExpr e)

-- the PrimFst/PrimSnd selectors that project an element out of a
-- tuple-returning method's result
isTupleSelector :: Id -> Bool
isTupleSelector s = s == idPrimFst || s == idPrimSnd

aSelExpr :: [(Id, AType)] -> [IExpr a] -> M AExpr

-- value part of ActionValue task without arguments
aSelExpr [(m, t)] [(ICon i (ICForeign {fName = name,
                                       isC = isC,
                                       foports = Nothing,
                                       fcallNo = mn}))]
    | m == idAVValue_ =
    let n = case (mn) of
                Nothing -> internalError
                               ("aExpr: avValue_ on ICForeign without fcallNo")
                Just val -> val
    in
        return (ATaskValue t i name isC n)

-- value part of ActionValue task with arguments
aSelExpr [(m, t)] [(IAps (ICon i (ICForeign {fName = name,
                                             isC = isC,
                                             foports = Nothing,
                                             fcallNo = mn})) fts fes)]
    | m == idAVValue_ =
    let n = case (mn) of
                Nothing -> internalError
                               ("aExpr: avValue_ on ICForeign without fcallNo")
                Just val -> val
    in
        -- the value side carries no arguments
        -- the cookie "n" will connect it back up to the action side
        return (ATaskValue t i name isC n)

-- A port selected (via PrimFst/PrimSnd) from a value method that returns a
-- tuple.  The value method still carries its arguments.  The number of PrimSnd
-- selectors skipped to reach the method is the 0-based output port index.
aSelExpr sels (ICon i (ICStateVar { }) : es)
    | (pfx@((_, atype) : _), [(m, atypeTup)]) <- span (isTupleSelector . fst) sels = do
  i' <- transId i
  es' <- mapM aSExpr (dropPrimUnitArgs es)
  let idx = toInteger $ length (filter ((== idPrimSnd) . fst) pfx)
  return $ ATupleSel atype (AMethCall atypeTup i' m es') (idx + 1)

-- The value part of an ActionValue method, either bare or with a port selected
-- (via PrimFst/PrimSnd) from a tuple-returning method.  The arguments were
-- dropped in IExpand, so none should remain.  When there are leading
-- PrimFst/PrimSnd selectors, the number of PrimSnd selectors is the 0-based
-- output port index.
aSelExpr sels base@(ICon i (ICStateVar { }) : es)
    | (pfx, [(iav, atypeTup), (m, _)]) <- span (isTupleSelector . fst) sels
    , iav == idAVValue_ = do
  i' <- transId i
  when (not (null es)) $
      internalError ("AConv.aExpr actionvalue value with args " ++
                     ppReadable sels ++ "\n" ++ ppReadable base)
  let meth = AMethValue atypeTup i' m
  case pfx of
    -- bare ActionValue output.
    -- IExpand is failing to optimize away bit-zero results from methods
    -- and foreign functions, so catch that here for ActionValue methods.
    [] -> return $ if (atypeTup == aTZero)
                   then ASInt i (ATBit 0) (ilDec 0)
                   else meth
    -- a port selected from a tuple-returning ActionValue method
    ((_, atype) : _) -> do
      let idx = toInteger $ length (filter ((== idPrimSnd) . fst) pfx)
      return $ ATupleSel atype meth (idx + 1)

-- value method
aSelExpr [(m, atype)] (ICon i (ICStateVar { }) : es) = do
  i' <- transId i
  -- one AExpr per source argument; SplitPorts args are ATuple AExprs
  args <- mapM aSExpr (dropPrimUnitArgs es)
  return $ AMethCall atype i' m args

aSelExpr [(m, _)] [ICon i (ICClock { iClock = c })] | m == idClockGate = do
        ac <- aClock c
        return (aclock_gate ac)
-- XXX This is here because aClock calls aSExpr on the oscillator.  However,
-- XXX that should be the only place where an osc ever appears in an expr.
aSelExpr [(m, _)] [ICon i (ICClock { iClock = c })] | m == idClockOsc = do
        ac <- aClock c
        return (aclock_osc ac)

-- tuple (fst/snd) selection from the result of a noinline (foreign) function.
-- The foreign call produces the combined result value; ATupleSel picks out
-- the element.  The element index is the number of "snd" selectors in the
-- chain (a flat tuple (a,b,c) is the right-nested pairs (a,(b,c)), so the
-- k-th element is reached by k snds followed by an fst).
aSelExpr sels@(_:_) [fcall]
    | all ((\ s -> s == idPrimFst || s == idPrimSnd) . fst) sels
    , isForeignFunCall fcall = do
  fcall' <- aExpr fcall
  let atype = snd (headOrErr "AConv.aSelExpr: foreign sel" sels)
      idx = genericLength (filter ((== idPrimSnd) . fst) sels)
  return $ ATupleSel atype fcall' (idx + 1)
  where isForeignFunCall (ICon _ (ICForeign { foports = Just _ })) = True
        isForeignFunCall (IAps (ICon _ (ICForeign { foports = Just _ })) _ _) = True
        isForeignFunCall _ = False

aSelExpr sels base = internalError
              ("AConv.aSelExpr:" ++
               ppReadable sels ++ "\n" ++ ppReadable base)


aEDef :: Id -> IExpr a -> [DefProp] -> M AExpr
aEDef i e ps = do
        da <- getDA
        -- traceM $ "aEDef " ++ ppReadable (i,e,ps)
        case M.lookup i da of
         Just (a, _) -> do
           return a
         Nothing -> do
            -- traceM $ "not found"
            a <- aSExpr e
            addDA i a ps
            return a

aTypeConv :: Id -> IType -> AType
aTypeConv _ (ITAp (ITCon b _ _) t) | b == idBit, Just sz <- iTypeToSizeExpr t = ATBit sz
aTypeConv _ (ITAp (ITCon i _ _) t) | i == idInout_, Just sz <- iTypeToSizeExpr t = ATAbstract idInout_ [sz]
aTypeConv a (ITAp (ITCon r _ _) elem_ty) | r == idPrimArray =
    -- no way to get the size
    internalError("aTypeConv: array: " ++ ppReadable a)
aTypeConv a t@(ITAp (ITAp (ITCon p _ _) _) _) | p == idPrimPair =
  ATTuple (aTupleTypesConv a t)
aTypeConv _ t | t == itReal = ATReal
aTypeConv _ t | t == itString = ATString Nothing
-- Deal with AVs
aTypeConv a (ITAp (ITCon i _ _) t) | i == idActionValue_ =
    aTypeConv a t
aTypeConv a (ITCon i _ _) | i == idPrimUnit = ATBit 0
aTypeConv _ t = abs t []
  where abs (ITCon i _ _) ns = ATAbstract i (reverse ns)
        abs (ITAp t _) ns = abs t ns
        abs _ _ = -- ATAbstract idBit []        -- XXX what's this
                  internalError ("aTypeConv|" ++ show t)

-- This is a variation of "aTypeConv" that is only used by "aExpr".
-- A String expression can be used to determine the size of the ATString type.
--
aTypeConvE :: IExpr a -> IType -> AType
aTypeConvE a (ITAp (ITCon b _ _) t) | b == idBit, Just sz <- iTypeToSizeExpr t = ATBit sz
aTypeConvE a (ITAp (ITCon i _ _) t) | i == idInout_, Just sz <- iTypeToSizeExpr t = ATAbstract idInout_ [sz]
aTypeConvE a (ITAp (ITCon r _ _) elem_ty) | r == idPrimArray =
  -- XXX we could examine the expression and find the type
  -- XXX but this func isn't used to get the type of PrimBuildArray
  internalError ("aTypeConv: array: " ++ ppReadable a)
aTypeConvE _ t@(ITAp (ITAp (ITCon p _ _) _) _) | p == idPrimPair =
  ATTuple (aTupleTypesConv p t)
aTypeConvE a t | t == itReal = ATReal
aTypeConvE a t | t == itString =
  case a of
    (ICon _ (ICString _ s)) -> ATString (Just (genericLength s))
    otherwise               -> ATString Nothing
aTypeConvE a (ITCon i _ _) | i == idPrimUnit = ATBit 0
aTypeConvE a t = abs t []
  where abs (ITCon i _ _) ns = ATAbstract i (reverse ns)
        abs (ITAp t _) ns = abs t ns
        abs _ _ = -- ATAbstract idBit []        -- XXX what's this
                  internalError ("aTypeConvE|" ++ show t)

aTupleTypesConv :: Id -> IType -> [AType]
aTupleTypesConv _ t | t == itPrimUnit = []
aTupleTypesConv a (ITAp (ITAp (ITCon p _ _) t1) t2) | p == idPrimPair =
  aTypeConv a t1 : aTupleTypesConv a t2
aTupleTypesConv a t = [aTypeConv a t]

realPrim :: PrimOp -> Bool
realPrim p = p `elem`
        [
         PrimSignExt, PrimZeroExt, PrimTrunc,
         PrimExtract, PrimConcat, PrimRepeat,
         PrimIf, PrimCase,
         PrimBuildArray, PrimArrayDynSelect,
         PrimRange,
         -- not primArith because not Bit n -> Bit n -> Bit n
         PrimMul, PrimQuot, PrimRem
        ] ++ primAriths ++ primCmps ++ primBools ++ primStrings
primAriths :: [PrimOp]
primAriths = [ PrimAdd, PrimSub, PrimAnd, PrimOr, PrimXor,
               PrimSL, PrimSRL, PrimSRA,
               PrimInv, PrimNeg ]
primBools :: [PrimOp]
primBools = [ PrimBAnd, PrimBOr, PrimBNot ]
primCmps :: [PrimOp]
primCmps = [ PrimEQ, PrimEQ3,
             PrimULE, PrimULT,
             PrimSLE, PrimSLT ]
primStrings :: [PrimOp]
primStrings = [ PrimStringConcat ]

-- Many primops are associative, but if we reassociate we might rebalance a carefully
-- set up tree of computations.
--assocPrims = [ PrimAdd, PrimAnd, PrimOr, PrimXor, PrimConcat, PrimBAnd, PrimBOr ]
assocPrims :: [PrimOp]
assocPrims = [ PrimConcat ]

joinOp :: PrimOp -> IExpr a -> [IExpr a]
joinOp p (IAps (ICon _ (ICPrim { primOp = p' })) _ es) | p == p' = es
joinOp _ e = [e]

sumStrSizes :: [AExpr] -> Maybe ASize
sumStrSizes []     = Just 0
sumStrSizes (e:es) = do n  <- case (aType e) of
                                (ATString sz) -> sz
                                otherwise       -> Nothing
                        n' <- sumStrSizes es
                        return (n + n')

{-
aPrim :: AType -> PrimOp -> AExpr -> AExpr
aPrim t p es | p `elem` assocPrims = APrim _ t p (concatMap join es)
  where join (APrim _ t' p' es) | t == t' && p == p' = es
        join e = [e]
aPrim t p es = APrim _ t p es
-}

-- Rather than have a separate arm of aExpr for every PrimOp,
-- we have one general arm that uses this function to determine the type
--
primType :: PrimOp -> [IType] -> [AExpr] -> AType
primType PrimIf _ [_, e2, e3] =
    let t2 = aType e2
        t3 = aType e3
    in  if (isStringType t2)
        then unifyStringTypes [t2, t3]
        else t2
primType PrimCase _ (_:d:ps) =
    let ces = makePairs ps
        arm_ts = map (aType . snd) ces
        dflt_t = aType d
    in  if (isStringType dflt_t)
        then unifyStringTypes (dflt_t:arm_ts)
        else dflt_t
primType PrimConcat _ es = ATBit (sum (map (unbit . aType) es))
    where unbit (ATBit width) = width
          unbit _ = internalError "concatenation of abstract types in AConv.primType"
primType PrimMul ts _ = ATBit (getNum (last ts))
    where getNum t | Just sz <- iTypeToSizeExpr t = sz
          getNum _ = internalError "multiplication of abstract types in AConv.primType"
primType PrimQuot ts _ = ATBit (getNum (head ts))
    where getNum t | Just sz <- iTypeToSizeExpr t = sz
          getNum _ = internalError "quotient of abstract types in AConv.primType"
primType PrimRem ts _ = ATBit (getNum (last ts))
    where getNum t | Just sz <- iTypeToSizeExpr t = sz
          getNum _ = internalError "remainder of abstract types in AConv.primType"
primType p _ _ | p `elem` (primBools ++ primCmps) = ATBit 1
primType p _ (e:_) | p `elem` primAriths || p == PrimRange = aType e
primType (PrimStringConcat) _ es@(_:_) = ATString (sumStrSizes es)
primType PrimBuildArray _ es =
    let sz = genericLength es
        ts = map aType es
        t0 = headOrErr "AConv.primType: size zero array" ts
        elem_ty = if (isStringType t0)
                  then unifyStringTypes ts
                  else t0
    in  ATArray sz elem_ty
primType PrimArrayDynSelect _ (arr:_) =
    case (aType arr) of
      ATArray _ t -> t
      _ -> internalError ("primType: array select: " ++ ppReadable arr)
primType p ts xs = internalError ("primType " ++ ppReadable (p, ts, xs))

aAction :: ARuleId -> IExpr a -> M [AAction]
aAction s a = aAction' s iTrue a

aAction' :: ARuleId -> IExpr a -> IExpr a -> M [AAction]
aAction' s cond a = do
   result <- mapM (aAction1 s cond) (flatAction a)
   return (concat result)

aAction1 :: ARuleId -> IExpr a -> IExpr a -> M [AAction]
-- A hack to handle polymorphic methods (e.g. printBit)
aAction1 r cond (IAps (IAps f _ es1) _ es2) = aAction1 r cond (IAps f [] (es1++es2))

-- action part of ActionValue task without arguments
aAction1 _ cond a@(IAps (ICon avAction_ (ICSel { })) _
                        ((ICon i (ICForeign {iConType = ity,
                                             fName = name,
                                             isC = isC,
                                             foports = Nothing,
                                             fcallNo = mn})) : es))
   | avAction_ == idAVAction_ = do
   let n = case (mn) of
              Nothing -> internalError
                           ("aAction1: avAction_ on ICForeign without fcallNo")
              Just val -> val
       value_type = aTypeConv i (snd (itGetArrows ity))
   when (not (null es)) $
       internalError ("aAction1: too many arguments to avAction_: " ++
                      ppReadable es)
   cond' <- aSExpr cond
   return [(ATaskAction i name isC n [cond'] Nothing value_type False)]

-- action part of ActionValue task with arguments
aAction1 _ cond a@(IAps (ICon avAction_ (ICSel { })) _
                        ((IAps (ICon i (ICForeign {iConType = ity0,
                                                   fName = name,
                                                   isC = isC,
                                                   foports = Nothing,
                                                   fcallNo = mn})) fts fes) : es))
   | avAction_ == idAVAction_ = do
   let n = case (mn) of
              Nothing -> internalError
                           ("aAction1: avAction_ on ICForeign without fcallNo")
              Just val -> val
       -- allow for polymorphic foreign functions
       ity = itInst ity0 fts
       value_type = aTypeConv i (snd (itGetArrows ity))
   when (not (null es)) $
       internalError ("aAction1: too many arguments to avAction_: " ++
                      ppReadable es)
   cond' <- aSExpr cond
   fes'   <- mapM aSExpr fes
   return [(ATaskAction i name isC n (cond' : fes') Nothing value_type False)]

aAction1 r cond a@(IAps (ICon avAction_ (ICSel { })) _ es) | avAction_ == idAVAction_ =
   case es of
       -- if the selection is on a method call, then recurse on the method call
       [e@(IAps (ICon m (ICSel { })) _ (ICon i (ICStateVar { }) : method_es))]
           -> aAction1 r cond e
       -- anything else is invalid
       [e] -> internalError
               ("aAction1: avAction_ called on non-primitive actionvalue\n" ++
                "e = " ++ show e)
       _ -> internalError "aAction1: avAction_ with wrong number of arguments"

aAction1 _ cond (IAps (ICon m (ICSel { })) _ (ICon i (ICStateVar { }) : es)) = do
        cond' <- aSExpr cond
        -- One AExpr per source argument.  aSExpr produces an ATuple AExpr
        -- for a SplitPorts argument whose IExpr is a PrimPair; consumers
        -- that walk individual hardware ports match on ATuple to split
        -- those tuples back into per-port AExprs.
        es' <- mapM aSExpr (dropPrimUnitArgs es)
        i' <- transId i
        return [ACall i' m (cond' : es')]

aAction1 _ cond (IAps (ICon i (ICForeign { fName = name, isC = isC, foports = Nothing })) ts es) = do
        cond' <- aSExpr cond
        es' <- mapM aSExpr es
        -- XXX should this ever happen?
        -- assume we do not need applied types,
        -- the foreign function is truly polymorphic
        --let ns = [ n | ITNum n <- ts ]
        return [AFCall i name isC (cond' : es') False]

-- noinline functions returning Action are not synthesizable, so this
-- branch is not needed
--aAction1 _ cond (IAps (ICon i (ICForeign { fName = name, isC = False, foports = Just ops })) ts es) = ...

-- special case for 0 argument foreign calls
aAction1 _ cond (ICon i (ICForeign { fName = name, isC = isC, foports = Nothing })) = do
        cond' <- aSExpr cond
        return [AFCall i name isC [cond'] False]

aAction1 s cond (IAps (ICon _ (ICPrim { primOp = PrimIf })) _ [c, t, e]) = do
        flags <- getFlags
        t' <- aAction' s (iTransBoolExpr flags (c `ieAnd` cond)) t
        e' <- aAction' s (iTransBoolExpr flags ((ieNot c) `ieAnd` cond)) e
        return (t' ++ e')

{-
aAction1 s cond (ICon _ (ICPrim { primOp = PrimNoActions })) =
        return ([])
-}

-- XXX find a way to preserve the array in AAction
aAction1 s cond
    (IAps ic@(ICon i_sel (ICPrim { primOp = PrimArrayDynSelect }))
          ts@[_, idx_sz_ty@(ITNum idx_sz)]
          [e_arr, e_idx]) =
  case e_arr of
    (ICon i (ICValue { iValDef = e_arr' })) ->
        aAction1 s cond (IAps ic ts [e_arr', e_idx])
    (IAps (ICon _ (ICPrim { primOp = PrimBuildArray })) _ elem_es) -> do
        flags <- getFlags
        let ty_idx = aitBit idx_sz_ty
        -- number of arms is the min of the elems and the max index
        let max_idx = (2^idx_sz) - 1
            ncells = zip [0..max_idx] elem_es
        let mapFn (n, e_cell) = do
              let n_lit = iMkLitAt (getPosition i_sel) ty_idx n
                  c = iePrimEQ idx_sz_ty e_idx n_lit
              aAction' s (iTransBoolExpr flags (c `ieAnd` cond)) e_cell
        -- We assume that the default for out of range indexes is noAction
        concatMapM mapFn ncells
    _ -> internalError ("aAction1: unexpected array: " ++ ppReadable e_arr)

--aAction1 r cond e = internalError ("aAction1: " ++ ppReadable (r, cond, e))
-- for deeper tracing
aAction1 r cond e = internalError ("aAction1 end: " ++ ppReadable (r, cond, e) ++ "\n" ++ showTypeless e)

find :: AExpr -> AType -> Position -> M (AId, AType, AExpr)
find e t pos = do
        m <- getMap
        case M.lookup e m of
         Just ite -> return ite
         Nothing -> do
                i <- newAIdFromAExpr pos e
                addMap e i t
                return (i, t, e)

-----

extractRules :: IRules a -> [IRule a]
extractRules (IRules sps rs) = rs

-----

-- #############################################################################
-- # The renaming has been moved to IEXpand so this can become an
-- # identity map now.
-- #############################################################################


makeIdMap :: [Id] -> IdMap
makeIdMap ids = M.fromList (zip ids ids)

-- makeIdMap :: [Id] -> IdMap
-- makeIdMap = M.fromList . concatMap numGroup . sortGroup le
--   where le i1 i2 = nonum (getIdString i1) <= nonum (getIdString i2)
--         nonum = reverse . tail . dropWhile isDigit . reverse
--         numGroup [i] = [(i, noNumId i)]
--         numGroup is = zipWith (\ i n -> (i, mkIdPost (noNumId i) (concatFString [fsUnderscore, mkNumFString n]))) is [0..]
--         noNumId i = mkId (getIdPosition i) (mkFString (nonum (getIdString i)))

trId :: IdMap -> Id -> Id
trId m i =
    case M.lookup i m of
    Just i' -> setIdPosition (getIdPosition i) i'
    Nothing -> internalError ("trId " ++ ppReadable i)

-----

-- XXX should insert runtime-error code when we truncate the indices on PrimExtract
eTrunc :: ErrorHandle -> Integer -> IExpr a -> IExpr a
eTrunc errh n e =
    case aTypeConvE e (iGetType e) of
      ATBit (SizeConst k) | k > n ->
          let e' = IAps (icSelect noPosition) [ITNum n, ITNum 0, ITNum k] [e]
          in  fst (iTransExpr errh e')
      ATBit _ -> e
      _ -> internalError "AConv.eTrunc: unexpected type"

-- Lower a symbolic size expression (`ICSize`) into an ASyntax bit-vector
-- expression of exact self-determined width `dstSz`.
--   * Size parameters always enter as `ASParam aTSize v` (`ATBit 64`, matching
--     `parameter [63:0] v` in Verilog) and are explicitly resized to `dstSz`.
--   * Ring operations (+, -, *, negate) lower directly at `dstSz`.
--   * Non-modular operations (TDiv, TLog, TMax, TMin) evaluate at opW = max 64
--     targetBits (matching `SizeDomain.aSizeIntermReqs`) and resize to `dstSz`.
--   * `SizeExp2` shifts a `dstSz`-wide `1` by a 32-bit shift count.
aSizeToAExpr :: SizeDomain -> Id -> Position -> ASize -> ASize -> M AExpr
aSizeToAExpr sd cid pos dst0 sz0 = go dst0 (normSizeExpr sz0)
  where
    mkSimple expr = case expr of
        ASInt {}   -> return expr
        ASDef {}   -> return expr
        ASPort {}  -> return expr
        ASParam {} -> return expr
        _ -> do
            noCSE <- ask
            (aid, ty, _) <- if noCSE
                              then findLocalParam expr (aType expr) pos
                              else find expr (aType expr) pos
            return (ASDef ty aid)

    isNonNeg x = case evalItv sd x of { Itv (Just lo) _ -> lo >= 0; _ -> False }
    isPos    x = case evalItv sd x of { Itv (Just lo) _ -> lo >= 1; _ -> False }
    opWidthOf dstSz = case dstSz of { SizeConst k | k > 64 -> k; _ -> 64 }

    -- Resize a concrete `srcW`-bit expression to exact width `dstSz`.
    resizeExpr _ _ (SizeConst 0) _ =
        return (ASInt cid (ATBit (SizeConst 0)) (ilDec 0))
    resizeExpr isSigned srcW (SizeConst k) e
        | k == srcW = return e
        | k < srcW  = do
            e' <- mkSimple e
            return (APrim cid (ATBit (SizeConst k)) PrimExtract [e', aNat (k - 1), aNat 0])
        | otherwise = do
            e' <- mkSimple e
            return (APrim cid (ATBit (SizeConst k)) (if isSigned then PrimSignExt else PrimZeroExt) [e'])
    resizeExpr isSigned srcW dstSz e =
        let extOp = if isSigned then PrimSignExt else PrimZeroExt
            dstHi = case evalItv sd dstSz of { Itv _ (Just hi) -> Just hi; _ -> Nothing }
        in case dstHi of
             Just hi | hi <= srcW -> do
                 e' <- mkSimple e
                 return (APrim cid (ATBit dstSz) PrimExtract [e', sizeToAExpr (dstSz - 1), aNat 0])
             _ | sizeLowerBound sd dstSz > srcW -> do
                 e' <- mkSimple e
                 return (APrim cid (ATBit dstSz) extOp [e'])
               | otherwise -> do
                 e' <- mkSimple e
                 wide <- mkSimple (APrim cid (ATBit (dstSz + SizeConst srcW)) extOp [e'])
                 return (APrim cid (ATBit dstSz) PrimExtract [wide, sizeToAExpr (dstSz - 1), aNat 0])

    -- Emit an integer constant at exact width `dstSz`, avoiding negative
    -- replication counts when `dstSz` is symbolic.
    constAtWidth (SizeConst 0) _ = return (ASInt cid (ATBit (SizeConst 0)) (ilDec 0))
    constAtWidth (SizeConst w) n =
        let u = n `mod` (1 `shiftL` fromInteger w)
        in  return (ASInt cid (ATBit (SizeConst w)) (ilSizedDec w u))
    constAtWidth dstSz n
        | n == 0 || n == 1 || n == -1 = return (ASInt cid (ATBit dstSz) (ilDec n))
        | n > 1 =
            let k = log2 (n + 1)
            in  if sizeLowerBound sd dstSz >= k
                then return (ASInt cid (ATBit dstSz) (ilDec n))
                else resizeExpr False k dstSz (ASInt cid (ATBit (SizeConst k)) (ilSizedDec k n))
        | otherwise =
            let k  = max 1 (log2 (-n))
                cw = 1 + log2 (-n)
            in  if sizeLowerBound sd dstSz >= k
                then return (ASInt cid (ATBit dstSz) (ilDec n))
                else let u = n `mod` (1 `shiftL` fromInteger cw)
                     in  resizeExpr True cw dstSz (ASInt cid (ATBit (SizeConst cw)) (ilSizedDec cw u))

    binAt dstSz op a b = do
        ea <- go dstSz a >>= mkSimple
        eb <- go dstSz b >>= mkSimple
        return (APrim cid (ATBit dstSz) op [ea, eb])

    go (SizeConst 0) _ = return (ASInt cid (ATBit (SizeConst 0)) (ilDec 0))
    go dstSz sz = case sz of
      SizeConst n           -> constAtWidth dstSz n
      SizeVar v             -> resizeExpr False 64 dstSz (ASParam aTSize v)
      SizeAdd a b           -> binAt dstSz PrimAdd a b
      SizeSub (SizeConst 0) b -> do
          eb <- go dstSz b >>= mkSimple
          return (APrim cid (ATBit dstSz) PrimNeg [eb])
      SizeSub a b           -> binAt dstSz PrimSub a b
      SizeMul a b           -> binAt dstSz PrimMul a b
      SizeDiv a b           -> do
          let opW = opWidthOf dstSz
              num = sizeDivNumerator a b
          en <- go (SizeConst opW) num >>= mkSimple
          ed <- go (SizeConst opW) b   >>= mkSimple
          resizeExpr False opW dstSz (APrim cid (ATBit (SizeConst opW)) PrimQuot [en, ed])
      SizeLog2 a            -> do
          let opW  = opWidthOf dstSz
              opTy = ATBit (SizeConst opW)
          rd <- gets acReqDomain
          -- Arguments of $clog2 must be elaboration-time constants (localparams,
          -- never wires) in synthesizable Verilog.
          ea0 <- withReaderT (const True) (go (SizeConst opW) a >>= mkSimple)
          ea  <- if isPos a || reqLowerBound rd a >= 1
                 then return ea0
                 else withReaderT (const True) $ do
                   let zeroW = ASInt cid opTy (ilSizedDec opW 0)
                       oneW  = ASInt cid opTy (ilSizedDec opW 1)
                   isZ <- mkSimple (APrim cid aTBool PrimEQ [ea0, zeroW])
                   mkSimple (APrim cid opTy PrimIf [isZ, oneW, ea0])
          resizeExpr False 32 dstSz (mkClog2AExpr (ATBit (SizeConst 32)) cid ea)
      SizeExp2 a            -> do
          ea  <- go (SizeConst 32) a >>= mkSimple
          one <- constAtWidth dstSz 1 >>= mkSimple
          return (APrim cid (ATBit dstSz) PrimSL [one, ea])
      SizeMax a b           -> goMinMax dstSz True  a b
      SizeMin a b           -> goMinMax dstSz False a b
      SizeIDiv k a b        -> goIDiv   dstSz k     a b

    goIDiv dstSz kind a b = do
        rd <- gets acReqDomain
        let needSigned = not (isNonNeg a && isPos b)
            opW   = opWidthOf dstSz
            opTy  = ATBit (SizeConst opW)
            zeroW = ASInt cid opTy (ilSizedDec opW 0)
            oneW  = ASInt cid opTy (ilSizedDec opW 1)
            guardZeroDiv d
              | not (reqMayBeZero rd b) = return d
              | otherwise = do
                  isZ <- mkSimple (APrim cid aTBool PrimEQ [d, zeroW])
                  mkSimple (APrim cid opTy PrimIf [isZ, oneW, d])
        res <- if not needSigned
          then do
            ea <- go (SizeConst opW) a >>= mkSimple
            eb <- go (SizeConst opW) b >>= mkSimple >>= guardZeroDiv
            let primOp = case kind of
                           IDiv  -> PrimQuot
                           IQuot -> PrimQuot
                           IMod  -> PrimRem
                           IRem  -> PrimRem
            return (APrim cid opTy primOp [ea, eb])
          else do
            -- Fold constant sign & magnitude at compile time so negative
            -- constants like -7 emit 64'd7 rather than -64'hFFFFFFFFFFFFFFF9
            -- (which Icarus evaluates at 65 bits in parameter overrides).
            let signAndAbs (SizeConst n) =
                    let isNeg = n < 0
                        sExpr = ASInt cid aTBool (ilBin (if isNeg then 1 else 0))
                        mag   = ASInt cid opTy (ilSizedDec opW (abs n))
                    in  return (Just isNeg, sExpr, mag)
                signAndAbs x = do
                    ex   <- go (SizeConst opW) x >>= mkSimple
                    s    <- mkSimple (APrim cid aTBool PrimExtract [ex, aNat (opW - 1), aNat (opW - 1)])
                    negX <- mkSimple (APrim cid opTy PrimNeg [ex])
                    mag  <- mkSimple (APrim cid opTy PrimIf [s, negX, ex])
                    return (Nothing, s, mag)
                mkSel (Just True)  _     tE _  = return tE
                mkSel (Just False) _     _  fE = return fE
                mkSel Nothing      cExpr tE fE = return (APrim cid opTy PrimIf [cExpr, tE, fE])
            (mSa, sa, absA) <- signAndAbs a
            (mSb, sb, absB0) <- signAndAbs b
            absB <- guardZeroDiv absB0
            (mNegQ, negQ) <- case (mSa, mSb) of
              (Just ba, Just bb) ->
                  let nq = ba /= bb
                  in  return (Just nq, ASInt cid aTBool (ilBin (if nq then 1 else 0)))
              (Just True, Nothing) -> do
                  nq <- mkSimple (APrim cid aTBool PrimBNot [sb])
                  return (Nothing, nq)
              (Just False, Nothing) ->
                  return (Nothing, sb)
              (Nothing, Just True) -> do
                  nq <- mkSimple (APrim cid aTBool PrimBNot [sa])
                  return (Nothing, nq)
              (Nothing, Just False) ->
                  return (Nothing, sa)
              (Nothing, Nothing) -> do
                  eqSgn <- mkSimple (APrim cid aTBool PrimEQ [sa, sb])
                  nq    <- mkSimple (APrim cid aTBool PrimBNot [eqSgn])
                  return (Nothing, nq)
            case kind of
              IQuot -> do
                q    <- mkSimple (APrim cid opTy PrimQuot [absA, absB])
                negV <- mkSimple (APrim cid opTy PrimNeg [q])
                mkSel mNegQ negQ negV q
              IRem -> do
                r    <- mkSimple (APrim cid opTy PrimRem [absA, absB])
                negV <- mkSimple (APrim cid opTy PrimNeg [r])
                mkSel mSa sa negV r
              IDiv -> do
                q     <- mkSimple (APrim cid opTy PrimQuot [absA, absB])
                r     <- mkSimple (APrim cid opTy PrimRem  [absA, absB])
                rZero <- mkSimple (APrim cid aTBool PrimEQ [r, zeroW])
                rNz   <- mkSimple (APrim cid aTBool PrimBNot [rZero])
                adj   <- case mNegQ of
                           Just True  -> return rNz
                           Just False -> return (ASInt cid aTBool (ilBin 0))
                           Nothing    -> mkSimple (APrim cid aTBool PrimBAnd [negQ, rNz])
                q1    <- mkSimple (APrim cid opTy PrimAdd [q, oneW])
                qAdj  <- case mNegQ of
                           Just False -> return q
                           _          -> mkSimple (APrim cid opTy PrimIf [adj, q1, q])
                negV  <- mkSimple (APrim cid opTy PrimNeg [qAdj])
                mkSel mNegQ negQ negV q
              IMod -> do
                r     <- mkSimple (APrim cid opTy PrimRem [absA, absB])
                rZero <- mkSimple (APrim cid aTBool PrimEQ [r, zeroW])
                rSubB <- mkSimple (APrim cid opTy PrimSub [r, absB])
                bSubR <- mkSimple (APrim cid opTy PrimSub [absB, r])
                oppV  <- mkSel mSb sb rSubB bSubR >>= mkSimple
                negR  <- mkSimple (APrim cid opTy PrimNeg [r])
                sameV <- mkSel mSa sa negR r >>= mkSimple
                nzV   <- mkSel mNegQ negQ oppV sameV >>= mkSimple
                return (APrim cid opTy PrimIf [rZero, zeroW, nzV])
        resizeExpr needSigned opW dstSz res

    goMinMax dstSz isMax a b = do
        let needSigned = not (isNonNeg a && isNonNeg b)
            opW   = opWidthOf dstSz
            opTy  = ATBit (SizeConst opW)
            cmpOp = if needSigned then PrimSLT else PrimULT
        ea  <- go (SizeConst opW) a >>= mkSimple
        eb  <- go (SizeConst opW) b >>= mkSimple
        cmp <- mkSimple (APrim cid aTBool cmpOp [ea, eb])
        let res = if isMax
                  then APrim cid opTy PrimIf [cmp, eb, ea]
                  else APrim cid opTy PrimIf [cmp, ea, eb]
        resizeExpr needSigned opW dstSz res

-- Collect numeric type-operator domain requirements (TSub a >= b, TDiv b >= 1,
-- TLog a >= 1, 0 <= TExp a <= 62) from IModule ITypes BEFORE aTypeConv lowers
-- them to ASize (which may algebraically cancel expressions like (w - 5) + 5).
collectIModuleTypeOpReqs :: [IAbstractInput] -> [(Id, IStateVar a)] -> [IDef a]
                         -> IRules a -> [IEFace a] -> [SizeReq]
collectIModuleTypeOpReqs inps itvs defs (IRules _ rules) ifcs =
    concatMap inpOpReqs inps ++
    concatMap instOpReqs itvs ++
    concatMap defOpReqs defs ++
    concatMap ruleOpReqs rules ++
    concatMap ifcOpReqs ifcs
  where
    inpOpReqs (IAI_Port (i, t)) = iTypeOpReqs (getPosition i) t
    inpOpReqs (IAI_Inout i n)   = iTypeOpReqs (getPosition i) n
    inpOpReqs _                 = []

    instOpReqs (sid, isv) =
        let pos = getPosition sid
        in  iTypeOpReqs pos (isv_type isv) ++
            concatMap (exprOpReqs pos) (isv_iargs isv) ++
            concatMap (concatMap (iTypeOpReqs pos)) (isv_meth_types isv)

    defOpReqs (IDef i t e _) =
        let pos = getPosition i
        in  iTypeOpReqs pos t ++ exprOpReqs pos e

    ruleOpReqs r =
        let pos = getPosition (irule_name r)
        in  exprOpReqs pos (irule_pred r) ++ exprOpReqs pos (irule_body r)

    ifcOpReqs (IEFace i args mVal mBody _ _) =
        let pos = getPosition i
            argReqs = [ req | grp <- args, (ai, at) <- grp
                            , req <- iTypeOpReqs (getPosition ai) at ]
            valReqs = case mVal of
                        Just (e, t) -> iTypeOpReqs pos t ++ exprOpReqs pos e
                        Nothing     -> []
            bodyReqs = case mBody of
                         Just (IRules _ rs) -> concatMap ruleOpReqs rs
                         Nothing            -> []
        in  argReqs ++ valReqs ++ bodyReqs

    exprOpReqs fallbackPos e =
        let pos = let p = getIExprPosition e in if p /= noPosition then p else fallbackPos
        in  case e of
              ILam _ t body -> iTypeOpReqs pos t ++ exprOpReqs pos body
              ILAM _ _ body -> exprOpReqs pos body
              IAps f ts es  -> exprOpReqs pos f
                            ++ concatMap (iTypeOpReqs pos) ts
                            ++ concatMap (exprOpReqs pos) es
              ICon _ ic     -> iTypeOpReqs pos (iConType ic)
              _             -> []

-- Collect numeric requirements from every symbolic width that sizes a Verilog
-- port, wire, array, inout, submodule size argument, or subexpression in the
-- converted APackage, plus operator domain requirements (TLog >= 1, TDiv
-- divisor >= 1, TExp >= 0) from all ASize trees.
collectAPackageSizeReqs :: SizeDomain -> [AAbstractInput] -> [AIFace] -> [AVInst] -> [ADef] -> [ARule] -> [AGenBlock] -> Either EMsg [SizeReq]
collectAPackageSizeReqs sd inps ifcs insts defs rules gbs = do
    gbReqs <- concat <$> mapM genBlockReqs gbs
    return (concatMap inpReqs inps ++
            concatMap ifcReqs ifcs ++
            concatMap instReqs insts ++
            concatMap defReqs defs ++
            concatMap ruleReqs rules ++
            gbReqs)
  where
    sizeExprReqs pos sz = aSizeOpReqs pos sz ++ aSizeVerilogWidthReqs pos sz

    typeBitReqs pos what ty =
        bitReqs ty ++ concatMap (sizeExprReqs pos) (aTypeSizes ty)
      where
        bitReqs (ATBit sz)
            | not (isConcreteSize sz) = [SizeReq sz (SizeConst 1) pos (SRNonZeroWidth what)]
            | otherwise               = []
        bitReqs (ATArray sz ety) =
            [ SizeReq sz (SizeConst 1) pos (SRNonZeroWidth "array length")
            | not (isConcreteSize sz) ] ++ bitReqs ety
        bitReqs (ATTuple ts) = concatMap bitReqs ts
        bitReqs _            = []

    -- Walk subexpressions so symbolic intermediate widths (e.g. a Bit#(TSub#(w, 5))
    -- comparison whose top-level ADef has type Bit 1) still record their operator
    -- domains, literal fit requirements, and non-zero width requirements. Direct
    -- 0-literal / don't-care operands inside PrimConcat are allowed to have width 0
    -- (e.g. Maybe#(Bit#(w)) at w = 0) because the enclosing concat is non-empty.
    exprReqs :: Position -> Bool -> AExpr -> [SizeReq]
    exprReqs fallbackPos inConcat e =
        let pos = let p = getPosition e in if p /= noPosition then p else fallbackPos
            opReqs = concatMap (sizeExprReqs pos) (aTypeSizes (aType e))
        in opReqs ++ case e of
          ASInt _ (ATBit sz) (IntLit _ _ val)
            | not (isConcreteSize sz) ->
                if val > 0
                then [SizeReq sz (SizeConst (log2 (val + 1))) pos (SRLiteralFit LKBit val)]
                else if val < 0 && not (val == -1 && inConcat)
                then [SizeReq sz (SizeConst (max 1 (log2 (-val)))) pos (SRLiteralFit LKBit val)]
                else if val == 0 && not inConcat
                then [SizeReq sz (SizeConst 1) pos (SRNonZeroWidth "expression width")]
                else []
            | otherwise -> []
          ASAny (ATBit sz) mv ->
              [ SizeReq sz (SizeConst 1) pos (SRNonZeroWidth "expression width")
              | not (isConcreteSize sz) && not inConcat ] ++
              maybe [] (exprReqs pos False) mv
          APrim _ t PrimConcat es ->
              typeBitReqs pos "expression width" t ++
              concatMap (exprReqs pos True) es
          APrim _ t PrimRepeat [_cnt, val] ->
              typeBitReqs pos "expression width" t ++
              exprReqs pos False val
          ASPort {}  -> []
          ASParam {} -> []
          ASDef {}   -> []
          ASReal {}  -> []
          ASStr {}   -> []
          ASClock {} -> []
          ASReset {} -> []
          ASInout {} -> []
          AMGate {}  -> []
          AMethValue {} -> []
          ATaskValue {} -> []
          _ ->
              typeBitReqs pos "expression width" (aType e) ++
              concatMap (exprReqs pos False) (aExprSubExprs e)

    ruleReqs r = findAExprs (exprReqs (getPosition (arule_id r)) False) r

    inpReqs (AAI_Port (i, t)) = typeBitReqs (getPosition i) "port width" t
    inpReqs (AAI_Inout i sz)
        | not (isConcreteSize sz) =
            SizeReq sz (SizeConst 1) (getPosition i) (SRNonZeroWidth "inout width") :
            sizeExprReqs (getPosition i) sz
        | otherwise = []
    inpReqs _ = []

    ifcReqs ifc@(AIInout { aif_name = i, aif_inout = AInout { ainout_wire = w } }) =
        case aType w of
          ATAbstract _ [sz] | not (isConcreteSize sz) ->
              SizeReq sz (SizeConst 1) (getPosition i) (SRNonZeroWidth "inout width") :
              sizeExprReqs (getPosition i) sz
          _ -> []
    ifcReqs (AIClock {}) = []
    ifcReqs (AIReset {}) = []
    ifcReqs ifc =
        [ r | (arg_i, arg_t) <- aIfaceArgs ifc
            , r <- typeBitReqs (getPosition arg_i) "method argument width" arg_t ] ++
        (case ifc of
           AIDef { aif_value = d }         -> defReqs d
           AIActionValue { aif_value = d } -> defReqs d
           _                               -> []) ++
        findAExprs (exprReqs noPosition False) (aif_pred ifc) ++
        (case ifc of
           AIDef { aif_assumps = asmps } -> findAExprs (exprReqs noPosition False) asmps
           _                             -> concatMap ruleReqs (aIfaceRules ifc))

    instReqs avi =
        let pos = getPosition (avi_vname avi)
        in  concatMap (sizeExprReqs pos . snd) (avi_size_args avi) ++
            concatMap (exprReqs pos False) (avi_iargs avi) ++
            concatMap (typeBitReqs pos "submodule port width") (findATypes (:[]) avi)

    defReqs (ADef i t e _) =
        typeBitReqs (getPosition i) "signal width" t ++
        exprReqs (getPosition i) False e

    genBlockReqs gb =
        let gv = genBlockGenVar gb
            pos = case genBlockOutIds gb of
                    (oid:_) -> getPosition oid
                    []      -> noPosition
            szReqs s what =
                [ SizeReq s (SizeConst 1) pos (SRNonZeroWidth what) | not (isConcreteSize s) ] ++
                aSizeOpReqs pos s
            lenReqs s opName =
                [ SizeReq s (SizeConst 1) pos (SRTypeOp opName) | not (isConcreteSize s) ] ++
                aSizeOpReqs pos s
            (gbLen, rawReqs) = case gb of
              AGenPack { agp_len = l, agp_elem_w = w, agp_body = b, agp_local_defs = lds } ->
                  (l, lenReqs l "pack" ++ szReqs w "element width" ++
                      exprReqs pos False b ++ concatMap defReqs lds)
              AGenReduce { agr_len = l, agr_elem_w = w, agr_init = ini, agr_body = b, agr_local_defs = lds } ->
                  (l, (case ini of
                         Just ie -> aSizeOpReqs pos l ++ exprReqs pos False ie
                         Nothing -> lenReqs l "fold") ++
                      szReqs w "element width" ++ exprReqs pos False b ++ concatMap defReqs lds)
              AGenStateArray { ags_len = l, ags_elem_w = w, ags_init = ini, ags_local_defs = lds } ->
                  (l, lenReqs l "replicateM" ++ szReqs w "register width" ++
                      maybe [] (exprReqs pos False) ini ++ concatMap defReqs lds)
            gvBounds = M.singleton gv (SizeConst 0, normSizeExpr (gbLen - SizeConst 1))
        in  concat <$> mapM (projectGenSizeReq sd gvBounds []) rawReqs
