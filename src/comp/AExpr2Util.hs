-- Common code used by various converters

module AExpr2Util(
  getMethodOutputPorts,
  getSingleMethodOutputPort,
  getMethodOutputPortAt,
  satSymSpareBits,
  satSymMaxTerms,
  satSymWidthAndCap,
  satLitFitsCap,
  satNegLitLowerBound,
  satPrimIsStructural,
  sameSymClass,
  isConcreteAType
) where

import Data.Bits (shiftL)
import qualified Data.Map as M
import Data.List(find, genericIndex)

import ErrorUtil(internalError)
import PPrint
import Id(qualEq)
import ASyntax
import Prim (PrimOp(..))
import SizeDomain (SizeDomain, sizeLowerBound)
import Util (makePairs)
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

-- Spare bits added above cap for order-preserving width compression.
-- Above [0 .. 2^cap - 1], the solver domain [0 .. 2^(cap + spare) - 1]
-- provides 2^cap * (2^spare - 1) >= 2^spare - 1 distinct slots for
-- arbitrary symbolic-width leaf values.
satSymSpareBits :: Integer
satSymSpareBits = 32

-- Maximum number of distinct solver leaf variables (ports, params, unknowns,
-- anys) for which order-preserving width compression into cap + satSymSpareBits
-- bits is guaranteed injective for every legal concrete width w >= minW.
-- If a query involving symbolic widths ever exceeds this bound, the solver
-- must treat the query as conservatively unknown rather than trusting UNSAT.
satSymMaxTerms :: Integer
satSymMaxTerms = (1 `shiftL` fromInteger satSymSpareBits) - 1

-- Compute (cap, solverWidth) for a symbolic ASize under SizeDomain:
--   minW = sizeLowerBound sd s
--   cap  = min minW 64
--   solverW = cap + satSymSpareBits
-- Soundness: provided the query introduces at most satSymMaxTerms distinct
-- leaf values, any concrete satisfying assignment at any legal width w >= minW
-- compresses injectively and monotonically into [0, 2^(cap + spare) - 1],
-- fixing all literals 0 <= k < 2^cap and preserving ==, <, <=, mux, and
-- concrete-index array select. Hence UNSAT at solverW implies UNSAT at every
-- legal width.
satSymWidthAndCap :: SizeDomain
                  -> M.Map ASize (Integer, Integer)
                  -> ASize
                  -> (Integer, Integer, M.Map ASize (Integer, Integer))
satSymWidthAndCap sd wmap sz0 =
    let s = normSizeExpr sz0
    in  case M.lookup s wmap of
          Just (cap, sw) -> (cap, sw, wmap)
          Nothing ->
              let minW = sizeLowerBound sd s
                  cap  = min minW 64
                  sw   = cap + satSymSpareBits
              in  (cap, sw, M.insert s (cap, sw) wmap)

-- True iff literal `val` has an identical unsigned value across all widths >= cap.
-- Strictly non-negative and < 2^cap; negative literals (e.g. -1 = 2^w - 1) depend
-- on the actual width and must be abstracted.
satLitFitsCap :: Integer -> Integer -> Bool
satLitFitsCap cap val = val >= 0 && val < (1 `shiftL` fromInteger cap)

-- For an abstracted negative two's-complement literal `val = -k` (`k > 0`) on a
-- symbolic width `w >= cap` (`cap >= 1`), when `k <= 2^cap` its unsigned value
-- `2^w - k` is guaranteed >= `2^cap - k` at every legal width `w >= cap`
-- (either `2^cap - k` when `w == cap`, or `>= 2^cap` when `w > cap`, which
-- maps into `[2^cap, 2^solverW - 1]`). Returns that sound unsigned lower bound.
satNegLitLowerBound :: Integer -> Integer -> Maybe Integer
satNegLitLowerBound cap val
    | val < 0 && cap >= 1 =
        let k = -val
            twoCap = (1 :: Integer) `shiftL` fromInteger cap
        in  if k <= twoCap
            then Just (twoCap - k)
            else Nothing
    | otherwise = Nothing

-- True iff a primitive touching at least one symbolic width preserves its
-- semantics under order-preserving width compression (equality, unsigned order,
-- mux selection, concrete-index array select, and Boolean connectives).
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

-- -------------------------

