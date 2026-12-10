{-# LANGUAGE CPP #-}
{-# LANGUAGE PatternGuards #-}
-- Algebraic reasoning and O(1) fusion helpers over symbolic generating-function
-- arrays (ICSymArray).
module GenFunc (
    -- Bounded index reasoning and affine simplification
    decideIndexCmp,
    simplifySymIntCmp,
    expandMulForVar,
    refineBoundedPair,
    branchSizeFacts,
    sizeExprToIType,
    -- Generating-function expression inspection
    IndexCond(..),
    classifyIndexCond,
    AffineSlice(..),
    matchAffineSlice,
    matchDynIdxEq,
    deepEqHExpr,
    exprFreeOfSizeVar,
    predFreeOfSizeVar,
    -- O(1) bit-vector fusion builders
    mkSizeBitAt,
    mkSizeBit32,
    mkZextToWidth,
    mkMaskedBitUpdateStatic,
    mkMaskedBitUpdateDyn,
    mkShiftInAt0Bits,
    mkShiftInAtNBits,
    -- Generate-for block lowering helpers (PR 6)
    inlineGenVarRefs,
    genBodyHasOnlyValidEffects,
    readsOnlyOwnLane,
    abstractGenVar,
    mkGenStateArrayVModInfo,
    mkOneHotMaskExpr,
    extractOneHotIdx
) where

#if defined(__GLASGOW_HASKELL__) && (__GLASGOW_HASKELL__ >= 804)
import Prelude hiding ((<>))
#endif

import qualified Data.Array as Array
import Data.Bits (shiftL)
import qualified Data.List as L
import Data.Maybe (isJust)
import qualified Data.Map.Strict as M
import qualified Data.Set as S

import ASize
import CType (TISort(..))
import FStringCompat (mkFString)
import Id (Id, mkId, getIdBaseString, getIdPosition)
import IExpandUtils (G, HExpr, HPred, HeapPointer, HeapCell(..),
                     getHeap, heapCellToHExpr)
import IntLit (IntLit(..))
import ISyntax
import ISyntaxUtil
import IType (iTypeToSizeExpr)
import LinForm (termsLF, constPartLF)
import Position (Position)
import PreIds (idBit, idTAdd, idTSub, idTMul, idTDiv, idTLog, idTExp, idTMax, idTMin)
import Prim (PrimOp(..))
import SchedInfo (SchedInfo(..), MethodConflictInfo(..))
import SizeDomain (SizeDomain, CmpOp(..), decideCmp, decideCmpBounded,
                   expandMul, factorCommonFactor)
import IntegerUtil (mask)
import VModInfo (VModInfo(..), VName(..), VArgInfo(..), VFieldInfo(..))

-- ==============================
-- Bounded index reasoning and affine simplification

decideIndexCmp :: SizeDomain
               -> M.Map Id (ASize, ASize)
               -> CmpOp
               -> ASize
               -> ASize
               -> Maybe Bool
decideIndexCmp = decideCmpBounded

primToCmpOp :: PrimOp -> Maybe CmpOp
primToCmpOp PrimIntegerEQ = Just CmpEQ
primToCmpOp PrimIntegerLE = Just CmpLE
primToCmpOp PrimIntegerLT = Just CmpLT
primToCmpOp _             = Nothing

-- Split `q` into `(posSum, negSum)` such that `q == posSum - negSum` and all
-- coefficients in both sums are positive.
splitSignTerms :: ASize -> (ASize, ASize)
splitSignTerms q =
    let lf = toSizeLin q
        c  = constPartLF lf
        (posTs, negTs) = L.partition ((> 0) . snd) (termsLF lf)
        mkTerm a 1 = a
        mkTerm a k = normSizeExpr (SizeMul (SizeConst k) a)
        posAll = [ mkTerm a k | (a, k) <- posTs ] ++ [ SizeConst c | c > 0 ]
        negAll = [ mkTerm a (-k) | (a, k) <- negTs ] ++ [ SizeConst (-c) | c < 0 ]
        sumSizes []     = SizeConst 0
        sumSizes (x:xs) = L.foldl' (\a b -> normSizeExpr (SizeAdd a b)) x xs
    in  (sumSizes posAll, sumSizes negAll)

-- Decide a symbolic Integer comparison over bounded index variables, or simplify
-- undecided affine-injective comparisons (e.g. `a*i + b == a*j + b` -> `i == j`
-- for `a /= 0`, `a*i + b < a*j + b` -> `i < j` for `a > 0`).
simplifySymIntCmp :: SizeDomain
                  -> M.Map Id (ASize, ASize)
                  -> PrimOp
                  -> ASize
                  -> ASize
                  -> Either Bool (PrimOp, ASize, ASize)
simplifySymIntCmp sd bmap op s1 s2 =
    case primToCmpOp op of
      Nothing -> Right (op, s1, s2)
      Just cmpOp ->
          case decideCmpBounded sd bmap cmpOp s1 s2 of
            Just b  -> Left b
            Nothing ->
                let diff = expandMul (normSizeExpr (SizeSub s1 s2))
                in  case factorCommonFactor diff of
                      Just (f, q)
                        | decideCmpBounded sd bmap CmpLT (SizeConst 0) f == Just True ->
                            let (lhs', rhs') = splitSignTerms q
                            in  Right (op, lhs', rhs')
                        | decideCmpBounded sd bmap CmpLT f (SizeConst 0) == Just True ->
                            let (lhs', rhs') = splitSignTerms q
                            in  Right (op, rhs', lhs')
                        | op == PrimIntegerEQ
                        , decideCmpBounded sd bmap CmpEQ f (SizeConst 0) == Just False ->
                            let (lhs', rhs') = splitSignTerms q
                            in  Right (PrimIntegerEQ, lhs', rhs')
                      _ -> Right (op, s1, s2)

-- Distribute products over sums/differences along terms mentioning `v`
-- so `(v + off) * w - v * w` simplifies cleanly to `off * w`.
expandMulForVar :: Id -> ASize -> ASize
expandMulForVar v = normSizeExpr . go
  where
    go s | S.notMember v (freeSizeVars s) = s
    go (SizeAdd a b) = SizeAdd (go a) (go b)
    go (SizeSub a b) = SizeSub (go a) (go b)
    go (SizeMul a b) =
        case (go a, go b) of
          (SizeAdd x y, r) -> SizeAdd (go (SizeMul x r)) (go (SizeMul y r))
          (SizeSub x y, r) -> SizeSub (go (SizeMul x r)) (go (SizeMul y r))
          (l, SizeAdd x y) -> SizeAdd (go (SizeMul l x)) (go (SizeMul l y))
          (l, SizeSub x y) -> SizeSub (go (SizeMul l x)) (go (SizeMul l y))
          (l, r)           -> SizeMul l r
    go s = s

-- Refine bounded index variable intervals across the `then` and `else`
-- branches of a symbolic Integer comparison (`v < c`, `v <= c`, `v == c`, or
-- scaled `k*v <op> c` when exact division applies).
refineBoundedPair :: Bool
                  -> PrimOp
                  -> M.Map Id (Maybe (HExpr, IType), ASize, ASize)
                  -> ASize
                  -> ASize
                  -> (Maybe (M.Map Id (Maybe (HExpr, IType), ASize, ASize)),
                      Maybe (M.Map Id (Maybe (HExpr, IType), ASize, ASize)))
refineBoundedPair neg op dynMap s1 s2 =
    let diff = expandMul (normSizeExpr (SizeSub s1 s2))
        lf = toSizeLin diff
        dynTerms = [ (v, c) | (SizeVar v, c) <- termsLF lf, M.member v dynMap ]
    in  case dynTerms of
          [(v, coeff)]
            | coeff == 1 || coeff == (-1)
            , Just (mHw, lo, hi) <- M.lookup v dynMap ->
              let rhs = if coeff == 1
                        then normSizeExpr (SizeSub (SizeVar v) diff)
                        else normSizeExpr (SizeAdd (SizeVar v) diff)
              in  if S.member v (freeSizeVars rhs)
                  then (Nothing, Nothing)
                  else
                    let (tBnd, fBnd) = case (coeff == 1, op) of
                          (True, PrimIntegerLT) ->
                              ( Just (mHw, lo, sizeMin hi (normSizeExpr (rhs - SizeConst 1)))
                              , Just (mHw, sizeMax lo rhs, hi) )
                          (True, PrimIntegerLE) ->
                              ( Just (mHw, lo, sizeMin hi rhs)
                              , Just (mHw, sizeMax lo (normSizeExpr (rhs + SizeConst 1)), hi) )
                          (False, PrimIntegerLT) ->
                              ( Just (mHw, sizeMax lo (normSizeExpr (rhs + SizeConst 1)), hi)
                              , Just (mHw, lo, sizeMin hi rhs) )
                          (False, PrimIntegerLE) ->
                              ( Just (mHw, sizeMax lo rhs, hi)
                              , Just (mHw, lo, sizeMin hi (normSizeExpr (rhs - SizeConst 1))) )
                          (_, PrimIntegerEQ) ->
                              ( Just (mHw, rhs, rhs)
                              , if lo == rhs
                                then Just (mHw, normSizeExpr (rhs + SizeConst 1), hi)
                                else if hi == rhs
                                then Just (mHw, lo, normSizeExpr (rhs - SizeConst 1))
                                else Nothing )
                          _ -> (Nothing, Nothing)
                        (thnBnd, elsBnd) = if neg then (fBnd, tBnd) else (tBnd, fBnd)
                    in  (fmap (\b -> M.insert v b dynMap) thnBnd,
                         fmap (\b -> M.insert v b dynMap) elsBnd)
          _ -> (Nothing, Nothing)

-- Extract path-local SizeFacts for the `then` and `else` branches of a
-- symbolic Integer comparison involving at least one bounded index variable
-- (e.g. `2*i + 1 < n` yields `n - 1 >= 2*i + 1` in `then` and `2*i + 1 >= n`
-- in `else`), allowing inner slice bounds checks to discharge cleanly.
branchSizeFacts :: Bool
                -> PrimOp
                -> M.Map Id a
                -> ASize
                -> ASize
                -> ([SizeFact], [SizeFact])
branchSizeFacts neg op dynMap s1 s2 =
    let vars = S.union (freeSizeVars s1) (freeSizeVars s2)
    in  if S.disjoint vars (M.keysSet dynMap)
          then ([], [])
          else
            let (tFs, eFs) = case op of
                  PrimIntegerLT ->
                      ([SFGe (normSizeExpr (s2 - SizeConst 1)) s1],
                       [SFGe s1 s2])
                  PrimIntegerLE ->
                      ([SFGe s2 s1],
                       [SFGe (normSizeExpr (s1 - SizeConst 1)) s2])
                  PrimIntegerEQ ->
                      ([SFEq s1 s2], [])
                  _ -> ([], [])
            in  if neg then (eFs, tFs) else (tFs, eFs)

-- Convert a non-negative type-level ASize expression back into a numeric IType.
sizeExprToIType :: ASize -> Maybe IType
sizeExprToIType = go . normSizeExpr
  where
    kBin = IKFun IKNum (IKFun IKNum IKNum)
    kUn  = IKFun IKNum IKNum
    mkBin op a b = do
        ta <- go a
        tb <- go b
        Just (ITAp (ITAp (ITCon op kBin TIabstract) ta) tb)
    mkUn op a = do
        ta <- go a
        Just (ITAp (ITCon op kUn TIabstract) ta)

    go (SizeConst n)
      | n >= 0    = Just (ITNum n)
      | otherwise = Nothing
    go (SizeVar v)   = Just (ITVar v)
    go (SizeAdd a b) = mkBin idTAdd a b
    go (SizeSub a b) = mkBin idTSub a b
    go (SizeMul a b) = mkBin idTMul a b
    go (SizeDiv a b) = mkBin idTDiv a b
    go (SizeMax a b) = mkBin idTMax a b
    go (SizeMin a b) = mkBin idTMin a b
    go (SizeLog2 a)  = mkUn idTLog a
    go (SizeExp2 a)  = mkUn idTExp a
    go (SizeIDiv _ _ _) = Nothing

-- ==============================
-- Generating-function expression inspection

peekHExprG :: S.Set HeapPointer -> HExpr -> G (HExpr, S.Set HeapPointer)
peekHExprG vis e@(IRefT _ ptr _ r)
    | S.member ptr vis = return (e, vis)
    | otherwise = do
        cell <- getHeap r
        let vis' = S.insert ptr vis
        case cell of
          HLoop _ -> return (e, vis')
          _       -> peekHExprG vis' (heapCellToHExpr cell)
peekHExprG vis (ICon _ (ICValue { iValDef = e })) = peekHExprG vis e
peekHExprG vis e = return (e, vis)

exprAsSize :: HExpr -> Maybe ASize
exprAsSize (ICon _ (ICInt { iVal = IntLit { ilValue = n } })) = Just (SizeConst n)
exprAsSize (ICon _ (ICSize { iSizeVal = sz }))               = Just sz
exprAsSize _                                                 = Nothing

-- Check that an HExpr (following heap references safely) does not mention a
-- given bounded index variable inside any ICSize node, array cell, generator,
-- predicate, or free variable.
exprFreeOfSizeVar :: Id -> HExpr -> G Bool
exprFreeOfSizeVar target = fmap fst . go S.empty
  where
    go vis (IRefT _ ptr _ r)
      | S.member ptr vis = return (True, vis)
      | otherwise = do
          cell <- getHeap r
          let vis' = S.insert ptr vis
          case cell of
            HLoop _ -> return (True, vis')
            _       -> go vis' (heapCellToHExpr cell)
    go vis (ICon _ (ICSize { iSizeVal = sz })) =
        return (S.notMember target (freeSizeVars sz), vis)
    go vis (ICon _ (ICValue { iValDef = e })) = go vis e
    go vis (ICon _ (ICLazyPack { lzOrig = o, lzApplied = a })) = goList vis [o, a]
    go vis (ICon _ (ICLazyUnpack { lzOrig = o, lzApplied = a })) = goList vis [o, a]
    go vis (ICon _ (ICLazyArray { iArray = arr, uninit = mU })) =
        let cellExprs = [ IRefT itPrimUnit p S.empty r | ArrayCell p r <- Array.elems arr ]
            uExprs = case mU of { Just (pE, nE) -> [pE, nE]; Nothing -> [] }
        in  goList vis (cellExprs ++ uExprs)
    go vis (ICon _ (ICSymArray { iSymArrLen = len, iSymArrGen = g, iSymArrUninit = mU }))
      | S.member target (freeSizeVars len) = return (False, vis)
      | otherwise =
          let uExprs = case mU of { Just (pE, nE) -> [pE, nE]; Nothing -> [] }
          in  goList vis (g : uExprs)
    go vis (ICon _ (ICPred _ p)) = goPred vis p
    go vis (ICon _ (ICDef {})) = return (True, vis)
    go vis (ICon _ (ICPrim {})) = return (True, vis)
    go vis (ICon _ (ICCon {})) = return (True, vis)
    go vis (ICon _ (ICIs {})) = return (True, vis)
    go vis (ICon _ (ICOut {})) = return (True, vis)
    go vis (ICon _ (ICTuple {})) = return (True, vis)
    go vis (ICon _ (ICSel {})) = return (True, vis)
    go vis (ICon _ (ICInt {})) = return (True, vis)
    go vis (ICon _ (ICReal {})) = return (True, vis)
    go vis (ICon _ (ICString {})) = return (True, vis)
    go vis (ICon _ (ICChar {})) = return (True, vis)
    go vis (ICon _ (ICUndet {})) = return (True, vis)
    go vis (ICon _ (ICStateVar {})) = return (True, vis)
    go vis (ICon _ (ICMethArg {})) = return (True, vis)
    go vis (ICon _ (ICModPort {})) = return (True, vis)
    go vis (ICon _ (ICModParam {})) = return (True, vis)
    go vis (ICon _ (ICClock {})) = return (True, vis)
    go vis (ICon _ (ICReset {})) = return (True, vis)
    go vis (ICon _ (ICInout {})) = return (True, vis)
    go vis (ICon _ (ICForeign {})) = return (True, vis)
    go vis (ICon _ (ICName {})) = return (True, vis)
    go vis (ICon _ (ICPosition {})) = return (True, vis)
    go vis (ICon _ (ICType {})) = return (True, vis)
    go vis (ICon _ _) = return (False, vis)
    go vis (IAps f _ es) = goList vis (f : es)
    go vis (ILam _ _ e) = go vis e
    go vis (ILAM _ _ e) = go vis e
    go vis (IVar v) = return (v /= target, vis)

    goPred vis (PConj ps) = goPTerms vis (S.toList ps)
    goPTerms vis [] = return (True, vis)
    goPTerms vis (t:ts) = do
        (ok, vis') <- case t of
                        PAtom e -> go vis e
                        PIf c p1 p2 -> do
                            (okC, vis1) <- go vis c
                            if not okC then return (False, vis1) else do
                              (ok1, vis2) <- goPred vis1 p1
                              if not ok1 then return (False, vis2) else goPred vis2 p2
                        PSel idx _ ps -> do
                            (okI, vis1) <- go vis idx
                            if not okI then return (False, vis1) else goPredList vis1 ps
        if ok then goPTerms vis' ts else return (False, vis')

    goPredList vis [] = return (True, vis)
    goPredList vis (p:ps) = do
        (ok, vis') <- goPred vis p
        if ok then goPredList vis' ps else return (False, vis')

    goList vis [] = return (True, vis)
    goList vis (x:xs) = do
        (ok, vis') <- go vis x
        if ok then goList vis' xs else return (False, vis')

predFreeOfSizeVar :: Id -> HPred -> G Bool
predFreeOfSizeVar target (PConj ts) = goList (S.toList ts)
  where
    goList [] = return True
    goList (t:rest) = do
        ok <- goTerm t
        if ok then goList rest else return False
    goTerm (PAtom e) = exprFreeOfSizeVar target e
    goTerm (PIf c t e) = do
        okC <- exprFreeOfSizeVar target c
        if not okC then return False
        else do
          okT <- predFreeOfSizeVar target t
          if not okT then return False
          else predFreeOfSizeVar target e
    goTerm (PSel idx _ es) = do
        okI <- exprFreeOfSizeVar target idx
        if not okI then return False
        else goPreds es
    goPreds [] = return True
    goPreds (p:ps) = do
        ok <- predFreeOfSizeVar target p
        if ok then goPreds ps else return False

-- Cycle-safe structural equality through heap references, ICValue wrappers,
-- and position-insensitive ICSize / ICInt constants.
deepEqHExpr :: HExpr -> HExpr -> G Bool
deepEqHExpr e1 e2 = fst <$> go S.empty e1 e2
  where
    go vis a b
      | a == b = return (True, vis)
    go vis (IRefT _ p1 _ r1) (IRefT _ p2 _ r2)
      | p1 == p2 = return (True, vis)
      | S.member (p1, p2) vis = return (True, vis)
      | otherwise = do
          c1 <- getHeap r1
          c2 <- getHeap r2
          let vis' = S.insert (p1, p2) vis
          case (c1, c2) of
            (HLoop _, HLoop _) -> return (p1 == p2, vis')
            (HLoop _, _)       -> return (False, vis')
            (_, HLoop _)       -> return (False, vis')
            _                  -> go vis' (heapCellToHExpr c1) (heapCellToHExpr c2)
    go vis (IRefT _ p1 _ r1) b = do
        c1 <- getHeap r1
        case c1 of
          HLoop _ -> return (False, vis)
          _       -> go vis (heapCellToHExpr c1) b
    go vis a (IRefT _ p2 _ r2) = do
        c2 <- getHeap r2
        case c2 of
          HLoop _ -> return (False, vis)
          _       -> go vis a (heapCellToHExpr c2)
    go vis (ICon _ (ICValue { iValDef = a })) b = go vis a b
    go vis a (ICon _ (ICValue { iValDef = b })) = go vis a b
    go vis (ICon _ (ICSize t1 s1)) (ICon _ (ICSize t2 s2)) =
        return (t1 == t2 && normSizeExpr s1 == normSizeExpr s2, vis)
    go vis (ICon _ (ICInt t1 l1)) (ICon _ (ICInt t2 l2)) =
        return (t1 == t2 && ilValue l1 == ilValue l2, vis)
    go vis (ICon _ (ICPrim t1 p1)) (ICon _ (ICPrim t2 p2)) =
        return (t1 == t2 && p1 == p2, vis)
    go vis (IAps f1 ts1 es1) (IAps f2 ts2 es2)
      | ts1 == ts2 && length es1 == length es2 = do
          (okF, vis1) <- go vis f1 f2
          if okF then goList vis1 es1 es2 else return (False, vis1)
    go vis _ _ = return (False, vis)

    goList vis [] [] = return (True, vis)
    goList vis (x:xs) (y:ys) = do
        (ok, vis') <- go vis x y
        if ok then goList vis' xs ys else return (False, vis')
    goList vis _ _ = return (False, vis)

-- Recognize `PrimEQ (ICSize (Bit ext_t) (SizeVar dynId)) (PrimZeroExt idx)`
-- when `dynId` is bound to `(idx, sz_t)` in `g_dyn_ints`, eliminating
-- redundant muxes on `select (update v j x) j` for dynamic Bit#(k) indices.
matchDynIdxEq :: M.Map Id (Maybe (HExpr, IType), ASize, ASize)
              -> HExpr
              -> HExpr
              -> G Bool
matchDynIdxEq dynMap e1 e2
    | M.null dynMap = return False
    | otherwise = do
        (p1, _) <- peekHExprG S.empty e1
        (p2, _) <- peekHExprG S.empty e2
        ok1 <- checkPair p1 p2
        if ok1 then return True else checkPair p2 p1
  where
    checkPair (ICon _ (ICSize (ITAp (ITCon b _ _) ext_t) (SizeVar dynId))) other
      | b == idBit
      , Just (Just (idxRef, sz_t), _, _) <- M.lookup dynId dynMap =
          case other of
            IAps (ICon _ (ICPrim _ PrimZeroExt)) [_, sz_t2, ext_t2] [idxRef2]
              | sz_t == sz_t2 && ext_t == ext_t2 -> deepEqHExpr idxRef idxRef2
            _ | sz_t == ext_t -> deepEqHExpr idxRef other
              | otherwise     -> return False
    checkPair _ _ = return False

-- Classification of a `PrimIf` guard with respect to a probe index `testI`.
data IndexCond
    = ICIndep
    | ICPointStatic !ASize
    | ICPointDyn !IType !HExpr !ASize
    | ICSplitLT !ASize
    | ICOther

classifyIndexCond :: Id -> HExpr -> G (IndexCond, Bool)
classifyIndexCond testI cnd0 = go False S.empty cnd0
  where
    go neg vis expr = do
        (e, vis') <- peekHExprG vis expr
        case e of
          IAps (ICon _ (ICPrim _ PrimBNot)) _ [inner] ->
              go (not neg) vis' inner
          _ -> do
            indep <- exprFreeOfSizeVar testI e
            if indep
              then return (ICIndep, False)
              else case e of
                     IAps (ICon _ (ICPrim _ op)) _ [e1, e2]
                       | op `elem` [PrimIntegerEQ, PrimIntegerLT, PrimIntegerLE] -> do
                           (p1, vis1) <- peekHExprG vis' e1
                           (p2, _)    <- peekHExprG vis1 e2
                           case (exprAsSize p1, exprAsSize p2) of
                             (Just s1, Just s2) ->
                                 return (classifyIntPair neg op s1 s2)
                             _ -> return (ICOther, neg)
                     IAps (ICon _ (ICPrim _ PrimEQ)) [ext_t] [e1, e2] -> do
                         (p1, vis1) <- peekHExprG vis' e1
                         (p2, _)    <- peekHExprG vis1 e2
                         m1 <- matchDynEqSide ext_t p1 p2
                         case m1 of
                           Just ic -> return (ic, neg)
                           Nothing -> do
                             m2 <- matchDynEqSide ext_t p2 p1
                             case m2 of
                               Just ic -> return (ic, neg)
                               Nothing -> return (ICOther, neg)
                     _ -> return (ICOther, neg)

    classifyIntPair neg op s1 s2 =
        let diff = expandMulForVar testI (normSizeExpr (SizeSub s1 s2))
            lf   = toSizeLin diff
            vTerms = [ k | (SizeVar v, k) <- termsLF lf, v == testI ]
        in  case vTerms of
              [coeff] | coeff == 1 || coeff == (-1) ->
                  let rhs = if coeff == 1
                            then normSizeExpr (SizeSub (SizeVar testI) diff)
                            else normSizeExpr (SizeAdd (SizeVar testI) diff)
                  in  if S.member testI (freeSizeVars rhs)
                      then (ICOther, neg)
                      else case (coeff == 1, op) of
                             (_, PrimIntegerEQ) -> (ICPointStatic rhs, neg)
                             (True, PrimIntegerLT) -> (ICSplitLT rhs, neg)
                             (True, PrimIntegerLE) -> (ICSplitLT (normSizeExpr (rhs + SizeConst 1)), neg)
                             (False, PrimIntegerLT) -> (ICSplitLT (normSizeExpr (rhs + SizeConst 1)), not neg)
                             (False, PrimIntegerLE) -> (ICSplitLT rhs, not neg)
                             _ -> (ICOther, neg)
              _ -> (ICOther, neg)

    matchDynEqSide ext_t (ICon _ (ICSize _ sz)) other = do
        otherFree <- exprFreeOfSizeVar testI other
        if not otherFree
          then return Nothing
          else
            let sz' = expandMulForVar testI (normSizeExpr sz)
                off = normSizeExpr (SizeSub sz' (SizeVar testI))
            in  if S.notMember testI (freeSizeVars off)
                then return (Just (ICPointDyn ext_t other off))
                else return Nothing
    matchDynEqSide _ _ _ = return Nothing

-- Matched contiguous affine bit-slice `bs[(i*w + w - 1 + baseOff) : (i*w + baseOff)]`.
data AffineSlice = AffineSlice {
    as_extract :: !HExpr,
    as_srcType :: !IType,
    as_srcSize :: !ASize,
    as_baseOff :: !ASize,
    as_srcExpr :: !HExpr
}

matchAffineSlice :: Id -> ASize -> HExpr -> G (Maybe AffineSlice)
matchAffineSlice testI saSz elemW =
    case elemW of
      IAps fExt@(ICon _ (ICPrim _ PrimExtract)) [src_t, _, _] [bs, hi_e, lo_e] -> do
          (hi_p, _) <- peekHExprG S.empty hi_e
          (lo_p, _) <- peekHExprG S.empty lo_e
          bsFree <- exprFreeOfSizeVar testI bs
          case (exprAsSize hi_p, exprAsSize lo_p, iTypeToSizeExpr src_t) of
            (Just hiSz, Just loSz, Just srcSz)
              | bsFree -> do
                  let hiExp = expandMulForVar testI hiSz
                      loExp = expandMulForVar testI loSz
                      baseOff = normSizeExpr (loExp - expandMulForVar testI (SizeVar testI * saSz))
                  if normSizeExpr (hiExp - loExp + SizeConst 1) == normSizeExpr saSz &&
                     S.notMember testI (freeSizeVars baseOff)
                    then return (Just (AffineSlice fExt src_t srcSz baseOff bs))
                    else return Nothing
            _ -> return Nothing
      _ -> return Nothing

-- ==============================
-- O(1) bit-vector fusion builders

mkSizeIdAt :: Position -> Id
mkSizeIdAt pos = mkId pos (mkFString "_size")

mkSizeBitAt :: Position -> IType -> ASize -> HExpr
mkSizeBitAt pos ty sz =
    case (concreteSize sz, ty) of
      (Just n, ITNum k) -> iMkLitAt pos (itBitN k) (mask k n)
      _                 -> ICon (mkSizeIdAt pos) (ICSize (aitBit ty) sz)

mkSizeBit32 :: Position -> ASize -> HExpr
mkSizeBit32 pos = mkSizeBitAt pos (ITNum 32)

-- Resize a Bit#(src_t) value to Bit#(dst_t) via zero-extension or low-bit
-- truncation without ever emitting a zero-width padding concat `{0{1'b0}}`.
mkZextToWidth :: Position -> IType -> IType -> HExpr -> HExpr
mkZextToWidth pos src_t dst_t val
    | src_t == dst_t = val
    | ITNum s <- src_t, ITNum d <- dst_t =
        if d == s then val
        else if d > s then IAps icPrimZeroExt [ITNum (d - s), src_t, dst_t] [val]
        else IAps (icSelect pos) [dst_t, ITNum 0, src_t] [val]
    | Just sSz <- iTypeToSizeExpr src_t, Just dSz <- iTypeToSizeExpr dst_t
    , normSizeExpr sSz == normSizeExpr dSz = val
    | otherwise =
        let wideT = iTAddT dst_t src_t
            zext  = IAps icPrimZeroExt [dst_t, src_t, wideT] [val]
        in  IAps (icSelect pos) [dst_t, ITNum 0, wideT] [zext]

-- Build `(baseBs & ~(mask << shift32)) | (zext(val) << shift32)` at width `out_t`.
mkMaskedWriteCore :: Position -> IType -> IType -> HExpr -> HExpr -> HExpr -> HExpr
mkMaskedWriteCore pos sa_t out_t baseBs val shift32 =
    let onesW       = IAps icPrimInv [sa_t] [iMkLitAt pos (aitBit sa_t) 0]
        maskOut     = mkZextToWidth pos sa_t out_t onesW
        shiftedMask = IAps icPrimSL [out_t, ITNum 32] [maskOut, shift32]
        invMask     = IAps icPrimInv [out_t] [shiftedMask]
        cleared     = IAps icPrimAnd [out_t] [baseBs, invMask]
        valOut      = mkZextToWidth pos sa_t out_t val
        shiftedVal  = IAps icPrimSL [out_t, ITNum 32] [valOut, shift32]
    in  IAps icPrimOr [out_t] [cleared, shiftedVal]

mkIntOrSizeAt :: Position -> ASize -> HExpr
mkIntOrSizeAt pos sz =
    case concreteSize sz of
      Just n  -> iMkLitAt pos itInteger n
      Nothing -> ICon (mkSizeIdAt pos) (ICSize itInteger sz)

-- O(1) masked write at a static/symbolic Integer index `relIdx` relative to
-- `[0 .. segLen - 1]`, eliding or folding the range guard via SizeDomain.
mkMaskedBitUpdateStatic :: SizeDomain
                        -> Position
                        -> IType
                        -> ASize
                        -> IType
                        -> ASize
                        -> HExpr
                        -> ASize
                        -> HExpr
                        -> HExpr
mkMaskedBitUpdateStatic sd pos sa_t saSz out_t segLen baseBs relIdx val =
    let ge0 = decideCmp sd CmpLE (SizeConst 0) relIdx
        ltN = decideCmp sd CmpLT relIdx segLen
        shift32 = mkSizeBit32 pos (normSizeExpr (relIdx * saSz))
        updated = mkMaskedWriteCore pos sa_t out_t baseBs val shift32
    in  case (ge0, ltN) of
          (Just False, _) -> baseBs
          (_, Just False) -> baseBs
          (Just True, Just True) -> updated
          _ ->
            let lePrim = ICon (mkId pos (mkFString "primIntegerLE"))
                              (ICPrim (itInteger `itFun` itInteger `itFun` itBit1) PrimIntegerLE)
                ltPrim = ICon (mkId pos (mkFString "primIntegerLT"))
                              (ICPrim (itInteger `itFun` itInteger `itFun` itBit1) PrimIntegerLT)
                relE   = mkIntOrSizeAt pos relIdx
                cGe0   = case ge0 of
                           Just True -> iTrue
                           _         -> IAps lePrim [] [iMkLitAt pos itInteger 0, relE]
                cLtN   = case ltN of
                           Just True -> iTrue
                           _         -> IAps ltPrim [] [relE, mkIntOrSizeAt pos segLen]
                inRange = ieAnd cGe0 cLtN
            in  ieIf (aitBit out_t) inRange updated baseBs

-- O(1) masked write at a dynamic Bit#(ext_t) index `idx_ext` (matching
-- `(testI + off) == idx_ext` on `[loIdx .. hiIdx]` of length `segLen`).
mkMaskedBitUpdateDyn :: SizeDomain
                     -> Position
                     -> IType
                     -> ASize
                     -> IType
                     -> ASize
                     -> ASize
                     -> HExpr
                     -> IType
                     -> HExpr
                     -> ASize
                     -> HExpr
                     -> Maybe HExpr
mkMaskedBitUpdateDyn sd pos sa_t saSz out_t loIdx segLen baseBs ext_t idx_ext off val = do
    extSz <- iTypeToSizeExpr ext_t
    let adj = normSizeExpr (off + loIdx)
        adjNonNeg = adj == SizeConst 0 || decideCmp sd CmpLE (SizeConst 0) adj == Just True
        maxVal = normSizeExpr (adj + segLen - SizeConst 1)
        extGe64 = decideCmp sd CmpLE (SizeConst 64) extSz == Just True
        noWrap =
            extGe64 ||
            (case concreteSize extSz of
               Just k | k >= 0 && k <= 63 ->
                   decideCmp sd CmpLT maxVal (SizeConst ((1 :: Integer) `shiftL` fromInteger k)) == Just True
               _ -> False) ||
            decideCmp sd CmpLE (sizeLog2 (normSizeExpr (maxVal + SizeConst 1))) extSz == Just True
    if not (adjNonNeg && noWrap)
      then Nothing
      else
        let -- Widen narrow index comparisons by 1 bit so the exclusive bound
            -- `segLen` (e.g. 4 in 2 bits) never truncates modulo 2^extW.
            (cmp_t, idx_cmp) =
                if extGe64
                  then (ext_t, idx_ext)
                  else let ct = case ext_t of
                                  ITNum k -> ITNum (k + 1)
                                  _       -> iTAddT ext_t (ITNum 1)
                       in  (ct, IAps icPrimZeroExt [ITNum 1, ext_t, ct] [idx_ext])
            (rel_cmp, in_range) =
              if adj == SizeConst 0
                then ( idx_cmp
                     , IAps icPrimULT [cmp_t] [idx_cmp, mkSizeBitAt pos cmp_t segLen] )
                else let adj_cmp = mkSizeBitAt pos cmp_t adj
                         rel     = IAps icPrimSub [cmp_t] [idx_cmp, adj_cmp]
                         cLo     = IAps icPrimULE [cmp_t] [adj_cmp, idx_cmp]
                         cHi     = IAps icPrimULT [cmp_t] [rel, mkSizeBitAt pos cmp_t segLen]
                     in  (rel, ieAnd cLo cHi)
            rel32 = case iTypeToSizeExpr cmp_t of
                      Just cmpSz | decideCmp sd CmpLE (SizeConst 32) cmpSz == Just True ->
                          IAps (icSelect pos) [ITNum 32, ITNum 0, cmp_t] [rel_cmp]
                      _ -> mkZextToWidth pos cmp_t (ITNum 32) rel_cmp
            sa32 = mkSizeBit32 pos saSz
            shift32 =
              if saSz == SizeConst 1
                then rel32
                else let prod64 = IAps icPrimMul [ITNum 32, ITNum 32, ITNum 64] [rel32, sa32]
                     in  IAps (icSelect pos) [ITNum 32, ITNum 0, ITNum 64] [prod64]
            updated = mkMaskedWriteCore pos sa_t out_t baseBs val shift32
        in  Just (ieIf (aitBit out_t) in_range updated baseBs)

-- O(1) bit-vector shift-in at index 0 (`(bs << w) | zext(val0)`), valid for
-- all `n >= 1` including `n == 1` without a zero-width slice.
mkShiftInAt0Bits :: Position -> IType -> ASize -> IType -> HExpr -> HExpr -> HExpr
mkShiftInAt0Bits pos sa_t saSz out_t bs val0 =
    let w32     = mkSizeBit32 pos saSz
        shifted = IAps icPrimSL [out_t, ITNum 32] [bs, w32]
        valOut  = mkZextToWidth pos sa_t out_t val0
    in  IAps icPrimOr [out_t] [shifted, valOut]

-- O(1) bit-vector shift-in at index N-1 (`(bs >> w) | (zext(valHi) << (n-1)*w)`),
-- valid for all `n >= 1` including `n == 1` without a zero-width slice.
mkShiftInAtNBits :: Position -> IType -> ASize -> IType -> ASize -> HExpr -> HExpr -> HExpr
mkShiftInAtNBits pos sa_t saSz out_t segLen bs valHi =
    let w32      = mkSizeBit32 pos saSz
        topOff32 = mkSizeBit32 pos (normSizeExpr ((segLen - SizeConst 1) * saSz))
        shifted  = IAps icPrimSRL [out_t] [bs, w32]
        valOut   = mkZextToWidth pos sa_t out_t valHi
        valTop   = IAps icPrimSL [out_t, ITNum 32] [valOut, topOff32]
    in  IAps icPrimOr [out_t] [shifted, valTop]

-- ==============================
-- Generate-for block lowering helpers (PR 6)

-- Expand any heap references inside `expr` whose definitions transitively
-- mention `gvId`, ensuring no top-level IDef/ADef ever captures a loop genvar.
-- Shared genvar-dependent DAG nodes (referenced >= 2 times) are memoized and
-- hoisted into a linear `ILam` let-chain so diamond DAGs stay O(V + E).
inlineGenVarRefs :: Id -> HExpr -> G HExpr
inlineGenVarRefs gvId rootExpr = do
    (_, (freeCache, refCounts)) <- analyze S.empty (M.empty, M.empty) rootExpr
    let rwRef :: S.Set HeapPointer
              -> (Int, M.Map HeapPointer HExpr, [(Id, IType, HExpr)])
              -> HExpr
              -> G (HExpr, (Int, M.Map HeapPointer HExpr, [(Id, IType, HExpr)]))
        rwRef vis st e@(IRefT ty ptr _ ref)
          | M.findWithDefault True ptr freeCache = return (e, st)
          | S.member ptr vis = return (e, st)
          | otherwise =
              let (_, bMap, _) = st
              in  case M.lookup ptr bMap of
                    Just atom -> return (atom, st)
                    Nothing -> do
                        cell <- getHeap ref
                        let rhs0 = heapCellToHExpr cell
                            cnt = M.findWithDefault 1 ptr refCounts
                            isTrivial = case rhs0 of
                              ICon _ (ICSize {})     -> True
                              ICon _ (ICInt {})      -> True
                              ICon _ (ICModParam {}) -> True
                              IVar _                 -> True
                              _                      -> False
                            shouldBind = cnt >= 2 && not isTrivial && ty /= itInteger
                        (rhs', st1) <- rwRef (S.insert ptr vis) st rhs0
                        if shouldBind
                          then let (n1, bMap1, revB1) = st1
                                   lid = mkId (getIdPosition gvId) (mkFString ("_gl_" ++ show n1))
                                   atom = ICon lid (ICModParam ty)
                                   st2 = (n1 + 1, M.insert ptr atom bMap1, (lid, ty, rhs') : revB1)
                               in  return (atom, st2)
                          else return (rhs', st1)
        rwRef vis st (IAps f ts es) = do
            (f', st1) <- rwRef vis st f
            (es', st2) <- rwList vis st1 es
            return (IAps f' ts es', st2)
        rwRef vis st (ILam i t body) = do
            (body', st1) <- rwRef vis st body
            return (ILam i t body', st1)
        rwRef vis st (ILAM i k body) = do
            (body', st1) <- rwRef vis st body
            return (ILAM i k body', st1)
        rwRef vis st (ICon i ic@(ICUndet { imVal = Just v })) = do
            (v', st1) <- rwRef vis st v
            return (ICon i (ic { imVal = Just v' }), st1)
        rwRef vis st e@(ICon _ (ICValue { iValDef = d })) = do
            free <- exprFreeOfSizeVar gvId d
            if free then return (e, st) else rwRef vis st d
        rwRef vis st e@(ICon _ (ICLazyPack { lzOrig = o, lzApplied = a })) = do
            free <- exprFreeOfSizeVar gvId o
            if free then return (e, st) else rwRef vis st a
        rwRef vis st e@(ICon _ (ICLazyUnpack { lzOrig = o, lzApplied = a })) = do
            free <- exprFreeOfSizeVar gvId o
            if free then return (e, st) else rwRef vis st a
        rwRef _ st e = return (e, st)

        rwList _ st [] = return ([], st)
        rwList vis st (x:xs) = do
            (x', st1) <- rwRef vis st x
            (xs', st2) <- rwList vis st1 xs
            return (x' : xs', st2)

        wrapLets [] b = b
        wrapLets ((lid, ty, rhs) : rest) b =
            IAps (ILam lid ty (wrapLets rest b)) [] [rhs]

    (body', (_, _, revBinds)) <- rwRef S.empty (0, M.empty, []) rootExpr
    return (wrapLets (reverse revBinds) body')
  where
    analyze :: S.Set HeapPointer
            -> (M.Map HeapPointer Bool, M.Map HeapPointer Int)
            -> HExpr
            -> G (Bool, (M.Map HeapPointer Bool, M.Map HeapPointer Int))
    analyze inStk (fc, rc) (IRefT _ ptr _ ref) =
        let rc1 = M.insertWith (+) ptr (1 :: Int) rc
        in  case M.lookup ptr fc of
              Just isFree -> return (isFree, (fc, rc1))
              Nothing
                | S.member ptr inStk -> return (True, (fc, rc1))
                | otherwise -> do
                    cell <- getHeap ref
                    (isFree, (fc', rc')) <- analyze (S.insert ptr inStk) (fc, rc1) (heapCellToHExpr cell)
                    return (isFree, (M.insert ptr isFree fc', rc'))
    analyze inStk st (IAps f _ es) = analyzeList inStk st (f : es)
    analyze inStk st (ILam _ _ b) = analyze inStk st b
    analyze inStk st (ILAM _ _ b) = analyze inStk st b
    analyze _ st (ICon _ (ICSize { iSizeVal = sz })) =
        return (S.notMember gvId (freeSizeVars sz), st)
    analyze inStk st (ICon _ (ICValue { iValDef = d })) = analyze inStk st d
    analyze inStk st (ICon _ (ICLazyPack { lzOrig = o, lzApplied = a })) =
        analyzeList inStk st [o, a]
    analyze inStk st (ICon _ (ICLazyUnpack { lzOrig = o, lzApplied = a })) =
        analyzeList inStk st [o, a]
    analyze inStk st (ICon _ (ICUndet { imVal = Just v })) = analyze inStk st v
    analyze inStk st (ICon _ (ICLazyArray { iArray = arr, uninit = mU })) =
        let cellEs = [ IRefT itPrimUnit p S.empty r | ArrayCell p r <- Array.elems arr ]
            uEs = case mU of { Just (pE, nE) -> [pE, nE]; Nothing -> [] }
        in  analyzeList inStk st (cellEs ++ uEs)
    analyze inStk st (ICon _ (ICSymArray { iSymArrLen = len, iSymArrGen = g, iSymArrUninit = mU }))
      | S.member gvId (freeSizeVars len) = return (False, st)
      | otherwise =
          let uEs = case mU of { Just (pE, nE) -> [pE, nE]; Nothing -> [] }
          in  analyzeList inStk st (g : uEs)
    analyze _ st (IVar v) = return (v /= gvId, st)
    analyze _ st _ = return (True, st)

    analyzeList _ st [] = return (True, st)
    analyzeList inStk st (x:xs) = do
        (f1, st1) <- analyze inStk st x
        (f2, st2) <- analyzeList inStk st1 xs
        return (f1 && f2, st2)

-- Verify that a generate-for expression body contains no submodule method calls
-- (`ICSel`) or foreign/BDPI calls (`ICForeign`) whose arguments depend on `gvId`
-- (reading an AGenStateArray lane slices the genvar-independent `read` bus, so
-- its `ICSel` argument is free of `gvId` and passes cleanly).
genBodyHasOnlyValidEffects :: Id -> HExpr -> G Bool
genBodyHasOnlyValidEffects gvId = fmap fst . go S.empty
  where
    go vis e@(IRefT _ ptr _ ref)
      | S.member ptr vis = return (True, vis)
      | otherwise = do
          free <- exprFreeOfSizeVar gvId e
          if free
            then return (True, S.insert ptr vis)
            else do
              cell <- getHeap ref
              case cell of
                HLoop _ -> return (True, S.insert ptr vis)
                _       -> go (S.insert ptr vis) (heapCellToHExpr cell)
    go vis (IAps (ICon _ (ICSel {})) _ args) = do
        argsFree <- and <$> mapM (exprFreeOfSizeVar gvId) args
        if not argsFree
          then return (False, vis)
          else goList vis args
    go vis (IAps (ICon _ (ICForeign { isC = isC, foports = mOps })) _ args)
      | isC || isJust mOps = return (False, vis)
      | otherwise = do
          argsFree <- and <$> mapM (exprFreeOfSizeVar gvId) args
          if not argsFree
            then return (False, vis)
            else goList vis args
    go vis (ICon _ (ICForeign { isC = isC, foports = mOps }))
      | isC || isJust mOps = return (False, vis)
      | otherwise = return (True, vis)
    go vis (IAps f _ es) = goList vis (f : es)
    go vis (ILam _ _ body) = go vis body
    go vis (ILAM _ _ body) = go vis body
    go vis (ICon _ (ICValue { iValDef = d })) = go vis d
    go vis (ICon _ (ICLazyPack { lzOrig = o, lzApplied = a })) = goList vis [o, a]
    go vis (ICon _ (ICLazyUnpack { lzOrig = o, lzApplied = a })) = goList vis [o, a]
    go vis (ICon _ (ICUndet { imVal = Just v })) = go vis v
    go vis _ = return (True, vis)

    goList vis [] = return (True, vis)
    goList vis (x:xs) = do
        (ok, vis1) <- go vis x
        if ok then goList vis1 xs else return (False, vis1)

-- Verify ORAAT soundness for `joinRules`: every read inside `expr` of any
-- state-array `svId` in `writtenSvs` must target lane `gvId` (or a single-lane
-- array of length 1). Rejects cross-lane reads (e.g. `r[i] <= r[n - 1 - i]`),
-- dynamic reads, and whole-vector reads of written state arrays.
readsOnlyOwnLane :: SizeDomain -> Id -> M.Map Id (ASize, ASize) -> S.Set Id -> HExpr -> G Bool
readsOnlyOwnLane sd gvId bounds writtenSvs
  | S.null writtenSvs = const (return True)
  | otherwise = fmap fst . go S.empty
  where
    go vis (IRefT _ ptr _ ref)
      | S.member ptr vis = return (True, vis)
      | otherwise = do
          cell <- getHeap ref
          case cell of
            HLoop _ -> return (True, S.insert ptr vis)
            _       -> go (S.insert ptr vis) (heapCellToHExpr cell)
    go vis (IAps (ICon _ (ICPrim _ PrimExtract)) _ [busE, hiE, loE]) = do
        (busP, _) <- peekHExprG S.empty busE
        case busP of
          IAps (ICon mId (ICSel {})) _ [svArg]
            | getIdBaseString mId == "read" -> do
                (svP, _) <- peekHExprG S.empty svArg
                case svP of
                  ICon svId (ICStateVar _ sv) | S.member svId writtenSvs -> do
                      (hiP, _) <- peekHExprG S.empty hiE
                      (loP, _) <- peekHExprG S.empty loE
                      case (lookup (VName "width") (isv_size_args sv),
                            exprAsSize hiP, exprAsSize loP) of
                        (Just elemSz, Just hiSz, Just loSz) ->
                            let expLo = normSizeExpr (SizeVar gvId * elemSz)
                                expHi = normSizeExpr (expLo + elemSz - SizeConst 1)
                                okLo = decideIndexCmp sd bounds CmpEQ loSz expLo == Just True
                                okHi = decideIndexCmp sd bounds CmpEQ hiSz expHi == Just True
                            in  return (okLo && okHi, vis)
                        _ -> return (False, vis)
                  _ -> goList vis [busE, hiE, loE]
          _ -> goList vis [busE, hiE, loE]
    go vis (ICon svId (ICStateVar _ sv))
      | S.member svId writtenSvs =
          case lookup (VName "len") (isv_size_args sv) of
            Just svLen | decideCmp sd CmpEQ svLen (SizeConst 1) == Just True -> return (True, vis)
            _ -> return (False, vis)
    go vis (IAps f _ es) = goList vis (f : es)
    go vis (ILam _ _ body) = go vis body
    go vis (ILAM _ _ body) = go vis body
    go vis (ICon _ (ICValue { iValDef = d })) = go vis d
    go vis (ICon _ (ICLazyPack { lzOrig = o, lzApplied = a })) = goList vis [o, a]
    go vis (ICon _ (ICLazyUnpack { lzOrig = o, lzApplied = a })) = goList vis [o, a]
    go vis (ICon _ (ICUndet { imVal = Just v })) = go vis v
    go vis _ = return (True, vis)

    goList vis [] = return (True, vis)
    goList vis (x:xs) = do
        (ok, vis1) <- go vis x
        if ok then goList vis1 xs else return (False, vis1)

-- Convert an ASize mentioning `gvId` into an `itInteger` IExpr using `IVar lamIv`.
sizeToIntExpr :: Position -> Id -> Id -> ASize -> HExpr
sizeToIntExpr pos gvId lamIv = go . normSizeExpr
  where
    mkBinOp nm op a b =
        IAps (ICon (mkId pos (mkFString nm))
                   (ICPrim (itInteger `itFun` itInteger `itFun` itInteger) op))
             [] [a, b]
    go s
      | not (S.member gvId (freeSizeVars s)) =
          case concreteSize s of
            Just n  -> iMkLitAt pos itInteger n
            Nothing -> ICon (mkSizeIdAt pos) (ICSize itInteger s)
      | otherwise = case s of
          SizeVar v | v == gvId -> IVar lamIv
          SizeAdd a b -> mkBinOp "primIntegerAdd" PrimIntegerAdd (go a) (go b)
          SizeSub a b -> mkBinOp "primIntegerSub" PrimIntegerSub (go a) (go b)
          SizeMul a b -> mkBinOp "primIntegerMul" PrimIntegerMul (go a) (go b)
          SizeIDiv IDiv a b  -> mkBinOp "primIntegerDiv"  PrimIntegerDiv  (go a) (go b)
          SizeIDiv IMod a b  -> mkBinOp "primIntegerMod"  PrimIntegerMod  (go a) (go b)
          SizeIDiv IQuot a b -> mkBinOp "primIntegerQuot" PrimIntegerQuot (go a) (go b)
          SizeIDiv IRem a b  -> mkBinOp "primIntegerRem"  PrimIntegerRem  (go a) (go b)
          SizeDiv a b ->
              mkBinOp "primIntegerQuot" PrimIntegerQuot
                      (go (normSizeExpr (a + b - SizeConst 1))) (go b)
          _ -> ICon (mkSizeIdAt pos) (ICSize itInteger s)

-- Replace any remaining `ICSize` occurrences mentioning `gvId` with expressions
-- over `IVar lamIv` so a module-captured lane interface can be wrapped in an
-- ICSymArray generating lambda `ILam lamIv itInteger laneIfc`.
abstractGenVar :: Id -> Id -> HExpr -> G HExpr
abstractGenVar gvId lamIv = go S.empty
  where
    go vis e@(IRefT _ ptr _ ref)
      | S.member ptr vis = return e
      | otherwise = do
          free <- exprFreeOfSizeVar gvId e
          if free
            then return e
            else do
              cell <- getHeap ref
              go (S.insert ptr vis) (heapCellToHExpr cell)
    go _ e@(ICon ci (ICSize t sz))
      | S.member gvId (freeSizeVars sz) =
          let pos = getIdPosition ci
              intE = sizeToIntExpr pos gvId lamIv sz
          in  case t of
                _ | t == itInteger -> return intE
                ITAp (ITCon b _ _) wT | b == idBit ->
                    return (IAps icPrimIntegerToBit [wT] [intE])
                _ -> return e
    go vis (IAps f ts es) = do
        f' <- go vis f
        es' <- mapM (go vis) es
        return (IAps f' ts es')
    go vis (ILam i t body)
      | i == lamIv = return (ILam i t body)
      | otherwise  = ILam i t <$> go vis body
    go vis (ILAM i k body) = ILAM i k <$> go vis body
    go vis (ICon i ic@(ICUndet { imVal = Just v })) = do
        v' <- go vis v
        return (ICon i (ic { imVal = Just v' }))
    go vis e@(ICon _ (ICValue { iValDef = d })) = do
        free <- exprFreeOfSizeVar gvId d
        if free then return e else go vis d
    go vis e@(ICon _ (ICLazyPack { lzOrig = o, lzApplied = a })) = do
        free <- exprFreeOfSizeVar gvId o
        if free then return e else go vis a
    go vis e@(ICon _ (ICLazyUnpack { lzOrig = o, lzApplied = a })) = do
        free <- exprFreeOfSizeVar gvId o
        if free then return e else go vis a
    go _ e = return e

-- Transform a RegN/RegUN/RegA VModInfo into the aggregate Reg-array resource
-- VModInfo used by ASchedule/AState:
--   * read  CF read
--   * read  SB write
--   * write C  write   (conservative serialization of distinct writers)
--   * write takes two inputs: D_IN (packed n*w) and LANE_EN (n-bit lane mask)
mkGenStateArrayVModInfo :: String -> VModInfo -> VModInfo
mkGenStateArrayVModInfo aggName vmi =
    let mci  = methodConflictInfo (vSched vmi)
        mci' = mci { sC = sC mci ++ sSBR mci, sSBR = [] }
        sched' = (vSched vmi) { methodConflictInfo = mci' }
        updField fld@(Method { vf_name = nm, vf_inputs = ins })
          | getIdBaseString nm == "write" =
              fld { vf_inputs = ins ++ [[(VName "LANE_EN", [])]] }
        updField fld = fld
        args' = Param (VName "len") : Param (VName "genvar") : vArgs vmi
    in  vmi { vName   = VName aggName
            , vArgs   = args'
            , vFields = map updField (vFields vmi)
            , vSched  = sched' }

-- Build a 1-hot Bit#(len) lane enable mask `(zext(1'b1) :: Bit#(len)) << idx`.
mkOneHotMaskExpr :: Position -> IType -> HExpr -> HExpr
mkOneHotMaskExpr pos lenT idxIntE =
    let oneLen = mkZextToWidth pos (ITNum 1) lenT (iMkLitAt pos itBit1 1)
        idx32  = IAps icPrimIntegerToBit [ITNum 32] [idxIntE]
    in  IAps icPrimSL [lenT, ITNum 32] [oneLen, idx32]

-- Recognize a 1-hot lane mask produced by `mkOneHotMaskExpr` and recover
-- the lane index `ASize` (static integer, symbolic size, or loop genvar).
extractOneHotIdx :: HExpr -> G (Maybe ASize)
extractOneHotIdx = go S.empty
  where
    peek vis e@(IRefT _ ptr _ ref)
      | S.member ptr vis = return (e, vis)
      | otherwise = do
          cell <- getHeap ref
          peek (S.insert ptr vis) (heapCellToHExpr cell)
    peek vis (ICon _ (ICValue { iValDef = d })) = peek vis d
    peek vis e = return (e, vis)

    isZeroExpr vis e = do
        (e', _) <- peek vis e
        case e' of
          ICon _ (ICInt { iVal = IntLit { ilValue = 0 } }) -> return True
          _ -> return False

    isOneExpr vis e = do
        (e', vis') <- peek vis e
        case e' of
          ICon _ (ICInt { iVal = IntLit { ilValue = 1 } }) -> return True
          IAps (ICon _ (ICPrim _ PrimSelect)) [_, ITNum 0, _] [inner] -> isOneExpr vis' inner
          IAps (ICon _ (ICPrim _ PrimZeroExt)) _ [inner] -> isOneExpr vis' inner
          IAps (ICon _ (ICPrim _ PrimConcat)) _ [hi, lo] -> do
              z <- isZeroExpr vis' hi
              if z then isOneExpr vis' lo else return False
          IAps (ICon _ (ICPrim _ PrimExtract)) _ [inner, _, lo] -> do
              (lo', _) <- peek vis' lo
              case lo' of
                ICon _ (ICInt { iVal = IntLit { ilValue = 0 } }) -> isOneExpr vis' inner
                _ -> return False
          _ -> return False

    asIdxSz vis e = do
        (e', _) <- peek vis e
        case e' of
          ICon _ (ICInt { iVal = IntLit { ilValue = k } }) -> return (Just (SizeConst k))
          ICon _ (ICSize { iSizeVal = sz })                -> return (Just sz)
          _                                                -> return Nothing

    go vis e = do
        (e', vis') <- peek vis e
        case e' of
          IAps (ICon _ (ICPrim _ PrimSL)) _ [baseE, shE] -> do
              okBase <- isOneExpr vis' baseE
              if okBase then asIdxSz vis' shE else return Nothing
          -- Constant-folded shift by 0 (e.g. `1 << 0` -> `1`)
          _ -> do
              okOne <- isOneExpr vis' e'
              return (if okOne then Just (SizeConst 0) else Nothing)
