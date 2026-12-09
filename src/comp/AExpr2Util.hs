-- Common code used by various converters

module AExpr2Util(
  getMethodOutputPorts,
  getSingleMethodOutputPort,
  getMethodOutputPortAt,
  SymSatState(..),
  initSymSatState,
  symSatValid,
  symSatWidthAndCap,
  satLookupOrCreate,
  satConvIntLit,
  satBitSize,
  satConcreteWidth,
  satArrayMaxIdx,
  satPrimUsesConcreteOrStructural,
  matchSatClampIndex,
  matchSatClampedEq,
  matchSatZeroExtCmp
) where

import Control.Monad (when)
import Data.Bits (shiftL)
import qualified Data.Map as M
import Data.List(find, genericIndex)

import ErrorUtil(internalError)
import PPrint
import Id(qualEq)
import IntLit(IntLit(..), ilDec)
import ASyntax
import Prim (PrimOp(..))
import SizeDomain (ReqDomain, reqLowerBound, reqCanonicalSize)
import Util (itos, makePairs)
import VModInfo(VModInfo(..), VFieldInfo(..), vName_to_id)


-- -------------------------

-- Different methods on submodules might be defined to use the same ports,
-- so two AMethCall expressions might differ but be logically equivalent.
-- If we declare separate variables for the two calls, then the solver will
-- not recognize that they are equal.  Rather than assert all of the
-- equivalences in the solver's context, we can reduce each AMethCall to a
-- canonical form before declaring a variable.  The canonical form is defined
-- to be the same for two AMethCalls that are logically equivalent.

-- This canonicalization needs to happen for any expression with arguments
-- that is being replaced with a variable, because method calls might appear
-- in the arguments.

-- XXX For SMT solvers, instead of replacing foreign expressions with a variable,
-- XXX we can replace them with an unevaluated function applied to its arguments!
-- XXX That way, the SMT solver will handle any equivalence of the arguments.

getMethodOutputPorts :: (M.Map AId VModInfo) -> AId -> AId -> [AId]
getMethodOutputPorts stateMap modId methId =
  let mod_err = internalError("canonMethCalls: module not found: " ++
                              ppReadable modId)
      fields = vFields $ M.findWithDefault mod_err modId stateMap
      meth_err = internalError("canonMethCalls: method not found: " ++
                               ppReadable (modId, methId))
      findFn (Method { vf_name = i }) = qualEq i methId
      findFn _ = False
      ports = case (find findFn fields) of
                Just (Method { vf_outputs = os }) -> os
                _ -> meth_err
      out_err = internalError("canonMethCalls: method has no output: " ++
                              ppReadable (modId, methId))
  in  if null ports then out_err else map (vName_to_id . fst) ports

-- A bare method reference (with no tuple selection) refers to a method with a
-- single output port.  Return that (canonical) port, failing if the method has
-- multiple output ports (those must be reached through a tuple selector).
getSingleMethodOutputPort :: (M.Map AId VModInfo) -> AId -> AId -> AId
getSingleMethodOutputPort stateMap modId methId =
  case getMethodOutputPorts stateMap modId methId of
    [portId] -> portId
    ports -> internalError ("getSingleMethodOutputPort: unexpected output ports: " ++
                            ppReadable (modId, methId, ports))

-- The output port at the given tuple-selector index, for a method whose result
-- is split across multiple output ports.  ATupleSel indices are 1-based (AConv
-- builds them as idx + 1), while getMethodOutputPorts is a 0-based list, so
-- shift by one to index it.
getMethodOutputPortAt :: (M.Map AId VModInfo) -> AId -> AId -> Integer -> AId
getMethodOutputPortAt stateMap modId methId selIdx =
  getMethodOutputPorts stateMap modId methId `genericIndex` (selIdx - 1)

-- -------------------------
-- Sound bounded-width SAT abstraction helpers (shared by AExpr2Yices and AExpr2STP)

data SymSatState expr ty = SymSatState {
    sss_domain   :: ReqDomain,
    sss_widths   :: M.Map ASize (Integer, Integer),
    sss_port_id  :: Integer,
    sss_param_id :: Integer,
    sss_ports    :: M.Map (AId, ASize) (expr, ty),
    sss_params   :: M.Map (AId, ASize) (expr, ty)
}

initSymSatState :: ReqDomain -> SymSatState expr ty
initSymSatState sd = SymSatState {
    sss_domain   = sd,
    sss_widths   = M.empty,
    sss_port_id  = 0,
    sss_param_id = 0,
    sss_ports    = M.empty,
    sss_params   = M.empty
}

-- Spare bits added above cap for order-preserving width compression.
-- Above [0 .. 2^cap - 1], the solver domain [0 .. 2^(cap + spare) - 1]
-- provides 2^cap * (2^spare - 1) >= 2^spare - 1 distinct slots for
-- arbitrary symbolic-width leaf values.
satSymSpareBits :: Integer
satSymSpareBits = 32

-- Maximum upper bound (exclusive) supported by symbolic saturated-index
-- recognition (leaves > 2^31 spare slots above [0 .. maxSatClampBound - 1]).
maxSatClampBound :: Integer
maxSatClampBound = 1 `shiftL` 20

-- Maximum number of distinct solver leaf variables (ports, params, unknowns,
-- anys) for which order-preserving width compression into cap + satSymSpareBits
-- bits is guaranteed injective for every legal concrete width w >= minW, even
-- when saturated-index clamping fixes [0 .. maxSatClampBound - 1].
satSymMaxTerms :: Integer
satSymMaxTerms = (1 `shiftL` fromInteger satSymSpareBits) - maxSatClampBound - 1

symSatValid :: Integer -> Integer -> SymSatState expr ty -> Bool
symSatValid anyCnt unkCnt s =
    M.null (sss_widths s) ||
    (sss_port_id s + sss_param_id s + unkCnt + anyCnt) <= satSymMaxTerms

-- Compute (Maybe cap, solverWidth) for an ASize under ReqDomain:
--   concrete SizeConst n -> (Nothing, n)
--   symbolic sz -> minW = reqLowerBound sd sz, cap = min minW 64,
--                  solverW = cap + satSymSpareBits
symSatWidthAndCap :: ASize -> SymSatState expr ty -> ((Maybe Integer, Integer), SymSatState expr ty)
symSatWidthAndCap (SizeConst n) s = ((Nothing, n), s)
symSatWidthAndCap sz0 s =
    let k = reqCanonicalSize (sss_domain s) sz0
    in  case k of
          SizeConst n -> ((Nothing, n), s)
          _ ->
            case M.lookup k (sss_widths s) of
              Just (cap, sw) -> ((Just cap, sw), s)
              Nothing ->
                  let minW = reqLowerBound (sss_domain s) k
                      cap  = min minW 64
                      sw   = cap + satSymSpareBits
                  in  ((Just cap, sw), s { sss_widths = M.insert k (cap, sw) (sss_widths s) })

-- Lookup or create a solver variable for a port (isParam = False) or parameter
-- (isParam = True), keyed by (aid, normalized bit width) with disjoint generated
-- names so user identifiers never collide with solver-internal symbols.
satLookupOrCreate :: (Monad m)
                  => Bool
                  -> (AId, ASize)
                  -> m (SymSatState expr ty)
                  -> (SymSatState expr ty -> m ())
                  -> (String -> Integer -> m (expr, ty))
                  -> m (expr, ty)
satLookupOrCreate isParam (aid, width_sz) getSym putSym mkVar = do
    s0 <- getSym
    let ((_, width), s1) = symSatWidthAndCap width_sz s0
        key = (aid, reqCanonicalSize (sss_domain s0) width_sz)
        curMap = if isParam then sss_params s1 else sss_ports s1
    putSym s1
    case M.lookup key curMap of
      Just res -> return res
      Nothing -> do
        let (n, str, s2) =
                if isParam
                then let k = sss_param_id s1
                     in  (k, "__param_" ++ itos k, s1 { sss_param_id = k + 1 })
                else let k = sss_port_id s1
                     in  (k, "__port_" ++ itos k, s1 { sss_port_id = k + 1 })
        putSym (n `seq` s2)
        res <- mkVar str width
        s3 <- getSym
        let s4 = if isParam
                 then s3 { sss_params = M.insert key res (sss_params s3) }
                 else s3 { sss_ports  = M.insert key res (sss_ports s3) }
        putSym s4
        return res

-- Convert a bit-vector literal to a solver expression: concrete literals and
-- non-negative symbolic literals below 2^cap lower as constants; larger or
-- negative symbolic literals abstract to a memoized unknown variable with a
-- sound unsigned lower bound when applicable.
satConvIntLit :: (Monad m)
              => ASize
              -> Integer
              -> m (SymSatState expr ty)
              -> (SymSatState expr ty -> m ())
              -> (Integer -> Integer -> m (expr, ty))
              -> (AExpr -> Integer -> m (Bool, (expr, ty)))
              -> (Integer -> Integer -> expr -> m ())
              -> m (expr, ty)
satConvIntLit width_sz val getSym putSym mkConst mkUnknown assertLB = do
    s0 <- getSym
    let ((mcap, width), s1) = symSatWidthAndCap width_sz s0
    putSym s1
    case mcap of
      Nothing -> mkConst width val
      Just cap
        | satLitFitsCap cap val -> mkConst width val
        | otherwise -> do
            let key = ASInt defaultAId (ATBit (normSizeExpr width_sz)) (ilDec val)
            (isNew, res@(ye, _)) <- mkUnknown key width
            when isNew $
                case satNegLitLowerBound cap val of
                  Just lb | lb > 0 -> assertLB width lb ye
                  _                -> return ()
            return res

satLitFitsCap :: Integer -> Integer -> Bool
satLitFitsCap cap val = val >= 0 && val < (1 `shiftL` fromInteger cap)

satNegLitLowerBound :: Integer -> Integer -> Maybe Integer
satNegLitLowerBound cap val
    | val < 0 && cap >= 1 =
        let k = -val
            twoCap = (1 :: Integer) `shiftL` fromInteger cap
        in  if k <= twoCap
            then Just (twoCap - k)
            else Nothing
    | otherwise = Nothing

satPrimUsesConcreteOrStructural :: PrimOp -> AType -> [AExpr] -> Bool
satPrimUsesConcreteOrStructural p resTy@(ATBit width_sz) args =
    (isConcreteSize width_sz && all (isConcreteAType . ae_type) args) ||
    satPrimIsStructural p resTy args
satPrimUsesConcreteOrStructural p resTy args =
    satPrimIsStructural p resTy args

satPrimIsStructural :: PrimOp -> AType -> [AExpr] -> Bool
satPrimIsStructural PrimIf resTy [_, t, f] =
    sameSymClass (ae_type t) resTy && sameSymClass (ae_type f) resTy
satPrimIsStructural PrimCase resTy (idx : dflt : ces) =
    sameSymClass (ae_type dflt) resTy &&
    all (\(v, e) -> sameSymClass (ae_type v) (ae_type idx) &&
                    sameSymClass (ae_type e) resTy)
        (makePairs ces)
satPrimIsStructural PrimArrayDynSelect _ [_, idx] =
    case ae_type idx of
      ATBit sz -> isConcreteSize sz
      _        -> False
satPrimIsStructural PrimEQ  _ [a1, a2] = sameSymClass (ae_type a1) (ae_type a2)
satPrimIsStructural PrimULT _ [a1, a2] = sameSymClass (ae_type a1) (ae_type a2)
satPrimIsStructural PrimULE _ [a1, a2] = sameSymClass (ae_type a1) (ae_type a2)
satPrimIsStructural PrimBOr  _ _ = True
satPrimIsStructural PrimBAnd _ _ = True
satPrimIsStructural PrimBNot _ _ = True
satPrimIsStructural _ _ _ = False

sameSymClass :: AType -> AType -> Bool
sameSymClass (ATBit s1) (ATBit s2) = normSizeExpr s1 == normSizeExpr s2
sameSymClass t1 t2                 = t1 == t2

isConcreteAType :: AType -> Bool
isConcreteAType (ATBit sz)           = isConcreteSize sz
isConcreteAType (ATArray sz ety)     = isConcreteSize sz && isConcreteAType ety
isConcreteAType (ATTuple ts)         = all isConcreteAType ts
isConcreteAType (ATString (Just sz)) = isConcreteSize sz
isConcreteAType _                    = True

satBitSize :: String -> AType -> ASize
satBitSize _ (ATBit w) = w
satBitSize tag t       = internalError (tag ++ ": " ++ ppReadable t)

satConcreteWidth :: String -> AType -> Integer
satConcreteWidth tag (ATBit w) =
    case concreteSize w of
      Just n  -> n
      Nothing -> internalError (tag ++ ": unexpected symbolic width: " ++ ppReadable w)
satConcreteWidth tag t = internalError (tag ++ ": " ++ ppReadable t)

satArrayMaxIdx :: String -> AType -> Integer
satArrayMaxIdx _ (ATBit (SizeConst sz)) = (1 `shiftL` fromInteger (min sz 64)) - 1
satArrayMaxIdx tag ty = internalError (tag ++ ": non-concrete idx_ty: " ++ ppReadable ty)

-- Peel ASDef indirections up to a small bounded depth.
peelSatDef :: M.Map AId ADef -> Int -> AExpr -> AExpr
peelSatDef _ 0 e = e
peelSatDef dmap d (ASDef _ i) =
    case M.lookup i dmap of
      Just (ADef { adef_expr = e' }) -> peelSatDef dmap (d - 1) e'
      Nothing                        -> ASDef aTBool i
peelSatDef _ _ e = e

isSymBitExpr :: AExpr -> Bool
isSymBitExpr e =
    case ae_type e of
      ATBit sz -> not (isConcreteSize sz)
      _        -> False

-- Peel zero-extension wrappers (PrimZeroExt or PrimConcat with leading 0 literals)
-- down to an underlying symbolic-width Bit expression.
peelZeroExtSym :: M.Map AId ADef -> Int -> AExpr -> Maybe AExpr
peelZeroExtSym _ 0 _ = Nothing
peelZeroExtSym dmap d e0 =
    case peelSatDef dmap 8 e0 of
      APrim _ _ PrimZeroExt [x] ->
          peelZeroExtOrSelf dmap (d - 1) x
      APrim _ _ PrimConcat es ->
          case dropWhile isZeroLit es of
            [x] | length es > 1 -> peelZeroExtOrSelf dmap (d - 1) x
            _                   -> Nothing
      _ -> Nothing
  where
    isZeroLit (ASInt _ _ (IntLit { ilValue = 0 })) = True
    isZeroLit _                                    = False

peelZeroExtOrSelf :: M.Map AId ADef -> Int -> AExpr -> Maybe AExpr
peelZeroExtOrSelf dmap d e0 =
    case peelZeroExtSym dmap d e0 of
      Just x -> Just x
      Nothing ->
          let e1 = peelSatDef dmap 8 e0
          in  if isSymBitExpr e1 then Just e1 else Nothing

-- Match `ext <= hi`, `ext < hi + 1`, or `ext == 0` where `ext` is a
-- zero-extended (or direct) symbolic-width Bit expression and `hi < maxSatClampBound`.
matchSymUpperBound :: M.Map AId ADef -> AExpr -> Maybe (AExpr, Integer)
matchSymUpperBound dmap e0 =
    case peelSatDef dmap 8 e0 of
      APrim _ _ PrimULE [src, ASInt _ _ (IntLit { ilValue = hi })]
        | hi >= 0 && hi < maxSatClampBound ->
            fmap (\x -> (x, hi)) (peelZeroExtOrSelf dmap 4 src)
      APrim _ _ PrimULT [src, ASInt _ _ (IntLit { ilValue = hi1 })]
        | hi1 >= 1 && hi1 <= maxSatClampBound ->
            fmap (\x -> (x, hi1 - 1)) (peelZeroExtOrSelf dmap 4 src)
      APrim _ _ PrimEQ [src, ASInt _ _ (IntLit { ilValue = 0 })] ->
          fmap (\x -> (x, 0)) (peelZeroExtOrSelf dmap 4 src)
      APrim _ _ PrimEQ [ASInt _ _ (IntLit { ilValue = 0 }), src] ->
          fmap (\x -> (x, 0)) (peelZeroExtOrSelf dmap 4 src)
      _ -> Nothing

-- Match a low-bit extract `ext[w-1:0]` (or zero-padded low extract / trunc)
-- from a zero-extended or direct symbolic-width Bit expression.
matchSymLowExtract :: M.Map AId ADef -> AExpr -> Maybe (AExpr, Integer)
matchSymLowExtract dmap e0 =
    case peelSatDef dmap 8 e0 of
      APrim _ _ PrimExtract [src, ASInt _ _ (IntLit { ilValue = hiB }), ASInt _ _ (IntLit { ilValue = 0 })]
        | hiB >= 0 && hiB < 20 ->
            fmap (\x -> (x, hiB + 1)) (peelZeroExtOrSelf dmap 4 src)
      APrim _ (ATBit (SizeConst w)) PrimTrunc [src]
        | w >= 1 && w <= 20 ->
            fmap (\x -> (x, w)) (peelZeroExtOrSelf dmap 4 src)
      APrim _ _ PrimConcat es ->
          case dropWhile isZeroLit es of
            [rest] | length es > 1 -> matchSymLowExtract dmap rest
            _                      -> Nothing
      _ -> Nothing
  where
    isZeroLit (ASInt _ _ (IntLit { ilValue = 0 })) = True
    isZeroLit _                                    = False

-- Recognize a saturated dynamic-index expression:
--   if (ext <= hi) then ext[k_sat-1:0] else sentinel
-- returning (orig_sym_idx, hi, sentinel, k_sat) so the SAT solver can lower it
-- directly in terms of orig_sym_idx's solver variable.
matchSatClampIndex :: M.Map AId ADef -> AType -> [AExpr] -> Maybe (AExpr, Integer, Integer, Integer)
matchSatClampIndex dmap (ATBit (SizeConst k_sat)) [c, t, f]
    | k_sat >= 1 && k_sat <= 20 = do
        sent <- case peelSatDef dmap 8 f of
                  ASInt _ _ (IntLit { ilValue = s }) -> Just s
                  _                                  -> Nothing
        (x1, hi) <- matchSymUpperBound dmap c
        (x2, wLow) <- matchSymLowExtract dmap t
        if x1 == x2 && hi < (1 `shiftL` fromInteger k_sat) && hi < (1 `shiftL` fromInteger wLow)
          then Just (x1, hi, sent, k_sat)
          else Nothing
matchSatClampIndex _ _ _ = Nothing

-- Recognize a PrimBAnd containing both `ext <= hi` and `ext[w-1:0] == lit`
-- (as produced when AOpt pushes `== lit` into a saturated-index PrimIf).
-- Returns (orig_sym_idx, lit, lit <= hi, remaining_conjuncts).
matchSatClampedEq :: M.Map AId ADef -> [AExpr] -> Maybe (AExpr, Integer, Bool, [AExpr])
matchSatClampedEq dmap args = go [] args
  where
    matchLowEq e =
        case peelSatDef dmap 8 e of
          APrim _ _ PrimEQ [lhs, ASInt _ _ (IntLit { ilValue = v })] ->
              fmap (\(x, w) -> (x, w, v)) (matchSymLowExtract dmap lhs)
          APrim _ _ PrimEQ [ASInt _ _ (IntLit { ilValue = v }), rhs] ->
              fmap (\(x, w) -> (x, w, v)) (matchSymLowExtract dmap rhs)
          _ -> Nothing
    go _ [] = Nothing
    go prev (a:rest) =
        case matchSymUpperBound dmap a of
          Just (x1, hi) ->
            case findMatch x1 hi (reverse prev) rest of
              Just (v, remArgs) -> Just (x1, v, v >= 0 && v <= hi, remArgs)
              Nothing           -> go (a:prev) rest
          Nothing -> go (a:prev) rest
    findMatch x1 hi before after =
        case splitFirst (isMatch x1 hi) before of
          Just (v, before') -> Just (v, before' ++ after)
          Nothing ->
            case splitFirst (isMatch x1 hi) after of
              Just (v, after') -> Just (v, before ++ after')
              Nothing          -> Nothing
    isMatch x1 hi e =
        case matchLowEq e of
          Just (x2, wLow, v) | x1 == x2 && hi < (1 `shiftL` fromInteger wLow) -> Just v
          _ -> Nothing
    splitFirst _ [] = Nothing
    splitFirst p (e:es) =
        case p e of
          Just v  -> Just (v, es)
          Nothing -> fmap (\(v, es') -> (v, e:es')) (splitFirst p es)

-- Recognize a comparison (`==`, `<=`, `<`) between a zero-extended symbolic
-- bit-vector and a small concrete literal (< maxSatClampBound), returning
-- (orig_sym_idx, lit, swapped) so the solver compares orig_sym_idx directly.
matchSatZeroExtCmp :: M.Map AId ADef -> PrimOp -> [AExpr] -> Maybe (AExpr, Integer, Bool)
matchSatZeroExtCmp dmap op [a1, a2]
    | op `elem` [PrimEQ, PrimULE, PrimULT] =
        case (peelZeroExtSym dmap 4 a1, peelSatDef dmap 8 a2) of
          (Just x, ASInt _ _ (IntLit { ilValue = v }))
            | v >= 0 && v < maxSatClampBound -> Just (x, v, False)
          _ ->
            case (peelSatDef dmap 8 a1, peelZeroExtSym dmap 4 a2) of
              (ASInt _ _ (IntLit { ilValue = v }), Just x)
                | v >= 0 && v < maxSatClampBound -> Just (x, v, True)
              _ -> Nothing
matchSatZeroExtCmp _ _ _ = Nothing

-- -------------------------

