{-# LANGUAGE CPP #-}
{-# LANGUAGE PatternGuards #-}
-- Sound interval arithmetic, proviso domains, and numeric requirement contracts
-- for size-parameterized synthesis.
--
-- Two distinct domain types enforce the elaboration soundness invariant:
--   1. `SizeDomain` (proviso domain, built by `mkSizeDomain` /
--      `mkSizeDomainFromFacts`), whose facts come strictly from the module's
--      declared numeric provisos and auxiliary-variable bindings. Elaboration
--      decisions (`decideCmp`) accept ONLY `SizeDomain`, never accumulated
--      body requirements (`sd_reqs`), so elaboration control flow cannot
--      depend on evaluation order or assume constraints it has not proved.
--   2. `ReqDomain` (requirement-derived domain, built by `mkReqDomain` or
--      `toReqDomain`), which treats all recorded `SizeReq`s as facts for
--      post-elaboration SAT lower bounds (`reqLowerBound`) and Verilog
--      parameter defaults (`solveReqDomain`).
--
-- Soundness contract: `evalItv` over-approximates every admissible integer
-- assignment; `decideCmp` returns `Just b` only when `b` holds for every
-- assignment satisfying `sd_facts`; `solveSizeDomain` / `solveReqDomain`
-- return `SatWitness` only after concretely verifying all facts and
-- requirements, and `UnsatProven` only when unsatisfiability is proved.
module SizeDomain (
    -- Interval domain
    Itv(..),
    maxSymSizeBound,
    -- Proviso domain (abstract)
    SizeDomain,
    sdParams,
    sdParamSet,
    sdFacts,
    CmpOp(..),
    emptySizeDomain,
    mkSizeDomain,
    mkSizeDomainFromFacts,
    addSizeFacts,
    isDomainEmpty,
    evalItv,
    decideCmp,
    decideSizeEq,
    sizeLowerBound,
    -- Requirement-derived domain (abstract; cannot be passed to decideCmp)
    ReqDomain,
    mkReqDomain,
    toReqDomain,
    reqLowerBound,
    reqMayBeZero,
    reqSizeEq,
    reqCanonicalSize,
    solveReqDomain,
    -- Requirement extraction, recording, and solving
    iTypeOpReqs,
    aSizeOpReqs,
    aSizeVerilogWidthReqs,
    aSizeIntermReqs,
    recordReq,
    getSizeReqs,
    SatResult(..),
    solveSizeDomain,
    -- Instantiation-time checking & propagation
    ReqViolation(..),
    formatSizeEvalError,
    formatReqViolationDetail,
    checkSizeReqsConcreteByName,
    propagateSizeReqsByName,
    projectBoundedSize,
    ProjBounds(..),
    ProjReqResult(..),
    projectBoundedSizeEx,
    projectBoundedReq,
    projectBoundedReqEx,
    decideCmpBounded,
    expandMul,
    factorCommonFactor,
    assumeSizeFacts,
    restoreSizeFacts
) where

#if defined(__GLASGOW_HASKELL__) && (__GLASGOW_HASKELL__ >= 804)
import Prelude hiding ((<>))
#endif

import Control.Monad (foldM)
import Data.Bits (shiftL)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S

import ASize
import Eval (NFData(..), rnf2, rnf5)
import Id (Id, getIdBaseString)
import IType (IType(..), iTypeToSizeExpr)
import LinForm (termsLF, constPartLF)
import PPrint (ppString)
import Position (Position, noPosition, getPositionFile, isUsefulPosition)
import PreIds (idTSub, idTDiv, idTLog, idTExp,
               idAdd, idMul, idDiv, idLog, idMax, idMin, idNumEq)
import Util (itos, divC, log2)

-- ==============================
-- Sound interval arithmetic

-- Closed integer interval [lo, hi]; Nothing represents -inf (lo) or +inf (hi).
data Itv = Itv !(Maybe Integer) !(Maybe Integer)
    deriving (Eq, Show)

instance NFData Itv where
    rnf (Itv lo hi) = rnf2 lo hi

itvTop :: Itv
itvTop = Itv Nothing Nothing

itvNonNeg :: Itv
itvNonNeg = Itv (Just 0) Nothing

itvConst :: Integer -> Itv
itvConst c = Itv (Just c) (Just c)

itvEmpty :: Itv -> Bool
itvEmpty (Itv (Just l) (Just h)) = l > h
itvEmpty _                       = False

itvEmptyVal :: Itv
itvEmptyVal = Itv (Just 1) (Just 0)

-- Upper bound for any representable 64-bit size parameter (parameter [63:0]).
-- Any variable forced to >= maxSymSizeBound has no representable hardware value
-- and immediately marks the domain empty, preventing unbounded growth in
-- nonlinear contradiction loops such as Mul#(a, a, b), Add#(b, 1, a).
maxSymSizeBound :: Integer
maxSymSizeBound = (1 :: Integer) `shiftL` (64 :: Int)

-- Base interval for a declared 64-bit Verilog size parameter: [0, 2^64 - 1].
itvParam :: Itv
itvParam = Itv (Just 0) (Just (maxSymSizeBound - 1))

isqrtFloor :: Integer -> Integer
isqrtFloor n
    | n <= 0    = 0
    | otherwise = go (1 `shiftL` fromInteger ((log2 (n + 1) + 1) `div` 2))
  where
    go x = let y = (x + n `div` x) `div` 2
           in  if y < x then go y else x

isqrtCeil :: Integer -> Integer
isqrtCeil n
    | n <= 0    = 0
    | otherwise = let r = isqrtFloor n
                  in  if r * r == n then r else r + 1

maxLo :: Maybe Integer -> Maybe Integer -> Maybe Integer
maxLo Nothing  b        = b
maxLo a        Nothing  = a
maxLo (Just a) (Just b) = Just (max a b)

minLo :: Maybe Integer -> Maybe Integer -> Maybe Integer
minLo (Just a) (Just b) = Just (min a b)
minLo _        _        = Nothing

minHi :: Maybe Integer -> Maybe Integer -> Maybe Integer
minHi Nothing  b        = b
minHi a        Nothing  = a
minHi (Just a) (Just b) = Just (min a b)

maxHi :: Maybe Integer -> Maybe Integer -> Maybe Integer
maxHi (Just a) (Just b) = Just (max a b)
maxHi _        _        = Nothing

itvIntersect :: Itv -> Itv -> Itv
itvIntersect a b
    | itvEmpty a || itvEmpty b = itvEmptyVal
itvIntersect (Itv l1 h1) (Itv l2 h2) = Itv (maxLo l1 l2) (minHi h1 h2)

itvAdd :: Itv -> Itv -> Itv
itvAdd a b
    | itvEmpty a || itvEmpty b = itvEmptyVal
itvAdd (Itv l1 h1) (Itv l2 h2) = Itv ((+) <$> l1 <*> l2) ((+) <$> h1 <*> h2)

itvScale :: Integer -> Itv -> Itv
itvScale _ a | itvEmpty a = itvEmptyVal
itvScale 0 _ = itvConst 0
itvScale k (Itv l h)
    | k > 0     = Itv ((* k) <$> l) ((* k) <$> h)
    | otherwise = Itv ((* k) <$> h) ((* k) <$> l)

itvMul :: Itv -> Itv -> Itv
itvMul a b
    | itvEmpty a || itvEmpty b = itvEmptyVal
itvMul (Itv (Just 0) (Just 0)) _ = itvConst 0
itvMul _ (Itv (Just 0) (Just 0)) = itvConst 0
itvMul (Itv (Just l1) (Just h1)) (Itv (Just l2) (Just h2)) =
    let cs = [l1 * l2, l1 * h2, h1 * l2, h1 * h2]
    in  Itv (Just (minimum cs)) (Just (maximum cs))
itvMul (Itv (Just l1) h1) (Itv (Just l2) h2)
    | l1 >= 0 && l2 >= 0 = Itv (Just (l1 * l2)) ((*) <$> h1 <*> h2)
itvMul _ _ = itvTop

-- Sound interval for TDiv (ceiling division ceil(a / b), valid when b >= 1).
itvCDiv :: Itv -> Itv -> Itv
itvCDiv a b
    | itvEmpty a || itvEmpty b = itvEmptyVal
itvCDiv (Itv (Just aLo) aHi) (Itv (Just bLo) bHi)
    | aLo >= 0 && bLo >= 1 =
        let lo = case bHi of
                   Just bh | bh >= 1 -> Just (divC aLo bh)
                   Just _            -> Nothing
                   Nothing           -> Just (if aLo >= 1 then 1 else 0)
            hi = (`divC` bLo) <$> aHi
        in  Itv lo hi
itvCDiv (Itv (Just aLo) aHi) (Itv _ bHi)
    | aLo >= 0 && maybe True (> 0) bHi =
        Itv (Just 0) aHi
itvCDiv _ _ = itvTop

-- Sound interval for truncated division (quot(a, b), toward 0, valid when b /= 0).
itvQuot :: Itv -> Itv -> Itv
itvQuot a b
    | itvEmpty a || itvEmpty b = itvEmptyVal
itvQuot (Itv aLo aHi) (Itv (Just bLo) bHi)
    | bLo >= 1 =
        let lo = case aLo of
                   Nothing -> Nothing
                   Just al | al >= 0   -> case bHi of { Just bh -> Just (al `quot` bh); Nothing -> Just 0 }
                           | otherwise -> Just (al `quot` bLo)
            hi = case aHi of
                   Nothing -> Nothing
                   Just ah | ah >= 0   -> Just (ah `quot` bLo)
                           | otherwise -> case bHi of { Just bh -> Just (ah `quot` bh); Nothing -> Just 0 }
        in  Itv lo hi
itvQuot a b@(Itv _ (Just bHi))
    | bHi <= -1 = itvScale (-1) (itvQuot a (itvScale (-1) b))
itvQuot (Itv (Just al) (Just ah)) _ =
    let m = max (abs al) (abs ah)
    in  Itv (Just (-m)) (Just m)
itvQuot _ _ = itvTop

-- Sound interval for floored division (div(a, b), toward -infinity, valid when b /= 0).
itvDiv :: Itv -> Itv -> Itv
itvDiv a b
    | itvEmpty a || itvEmpty b = itvEmptyVal
itvDiv (Itv aLo aHi) (Itv (Just bLo) bHi)
    | bLo >= 1 =
        let lo = case aLo of
                   Nothing -> Nothing
                   Just al | al >= 0   -> case bHi of { Just bh -> Just (al `div` bh); Nothing -> Just 0 }
                           | otherwise -> Just (al `div` bLo)
            hi = case aHi of
                   Nothing -> Nothing
                   Just ah | ah >= 0   -> Just (ah `div` bLo)
                           | otherwise -> case bHi of { Just bh -> Just (ah `div` bh); Nothing -> Just (-1) }
        in  Itv lo hi
itvDiv a b@(Itv _ (Just bHi))
    | bHi <= -1 = itvDiv (itvScale (-1) a) (itvScale (-1) b)
itvDiv (Itv (Just al) (Just ah)) _ =
    let m = max (abs al) (abs ah)
    in  Itv (Just (-m)) (Just m)
itvDiv _ _ = itvTop

-- Sound interval for truncated remainder (rem(a, b), sign of a, |rem| < |b|).
itvRem :: Itv -> Itv -> Itv
itvRem a b
    | itvEmpty a || itvEmpty b = itvEmptyVal
itvRem (Itv aLo aHi) (Itv bLo bHi) =
    let bMaxAbs = case (bLo, bHi) of
                    (Just bl, Just bh) -> Just (max (abs bl) (abs bh) - 1)
                    _                  -> Nothing
    in  case bMaxAbs of
          Just m | m < 0 -> itvTop
          _ ->
            let lo = if maybe False (>= 0) aLo
                     then Just 0
                     else maxLo aLo (negate <$> bMaxAbs)
                hi = if maybe False (<= 0) aHi
                     then Just 0
                     else minHi aHi bMaxAbs
            in  Itv lo hi

-- Sound interval for floored modulus (mod(a, b), sign of b, |mod| < |b|).
-- Always includes 0 whenever a non-zero divisor exists (exact multiples give 0).
itvMod :: Itv -> Itv -> Itv
itvMod a b
    | itvEmpty a || itvEmpty b = itvEmptyVal
itvMod (Itv aLo aHi) (Itv bLo bHi)
    | bLo == Just 0 && bHi == Just 0 = itvTop
    | maybe False (>= 0) bLo =
        let hiB = (\bh -> max 0 (bh - 1)) <$> bHi
            hiA = if maybe False (>= 0) aLo then aHi else Nothing
        in  Itv (Just 0) (minHi hiB hiA)
    | maybe False (<= 0) bHi =
        let loB = (\bl -> min 0 (bl + 1)) <$> bLo
            loA = if maybe False (<= 0) aHi then aLo else Nothing
        in  Itv (maxLo loB loA) (Just 0)
    | otherwise =
        Itv ((\bl -> min 0 (bl + 1)) <$> bLo) ((\bh -> max 0 (bh - 1)) <$> bHi)

-- Sound interval for ceiling log2(a) (valid only on a >= 1).
itvLog2 :: Itv -> Itv
itvLog2 a | itvEmpty a = itvEmptyVal
itvLog2 (Itv _ (Just h)) | h <= 0 = itvTop
itvLog2 (Itv l h) =
    let lo = case l of
               Just lv | lv >= 1 -> Just (log2 lv)
               _                 -> Just 0
        hi = case h of
               Just hv | hv >= 1 -> Just (log2 hv)
               _                 -> Nothing
    in  Itv lo hi

-- Cap exponent evaluated in interval bounds to avoid OOM on large upper bounds.
maxItvExp :: Integer
maxItvExp = 64

-- Sound interval for 2^a (valid only on a >= 0).
itvExp2 :: Itv -> Itv
itvExp2 a | itvEmpty a = itvEmptyVal
itvExp2 (Itv _ (Just h)) | h < 0 = itvTop
itvExp2 (Itv l h) =
    let lo = case l of
               Just lv | lv >= 0 -> Just (2 ^ min lv maxItvExp)
               _                 -> Just 1
        hi = case h of
               Just hv | hv >= 0 && hv <= maxItvExp -> Just (2 ^ hv)
               _                                    -> Nothing
    in  Itv lo hi

itvMax :: Itv -> Itv -> Itv
itvMax a b
    | itvEmpty a || itvEmpty b = itvEmptyVal
itvMax (Itv l1 h1) (Itv l2 h2) = Itv (maxLo l1 l2) (maxHi h1 h2)

itvMin :: Itv -> Itv -> Itv
itvMin a b
    | itvEmpty a || itvEmpty b = itvEmptyVal
itvMin (Itv l1 h1) (Itv l2 h2) = Itv (minLo l1 l2) (minHi h1 h2)

-- ==============================
-- SizeDomain (proviso domain) and ReqDomain (requirement-derived domain)

data SizeDomain = SizeDomain {
    sd_params   :: ![Id],
    sd_paramSet :: !(S.Set Id),
    sd_bounds   :: !(M.Map Id Itv),
    sd_facts    :: ![SizeFact],
    sd_reqs     :: ![SizeReq]
} deriving (Eq, Show)

instance NFData SizeDomain where
    rnf (SizeDomain ps pset bnds fs rs) = rnf5 ps pset bnds fs rs

sdParams :: SizeDomain -> [Id]
sdParams = sd_params

sdParamSet :: SizeDomain -> S.Set Id
sdParamSet = sd_paramSet

sdFacts :: SizeDomain -> [SizeFact]
sdFacts = sd_facts

-- Temporarily add path-local SizeFacts (e.g. branch guards mentioning bounded
-- index variables) without modifying sd_reqs.
assumeSizeFacts :: [SizeFact] -> SizeDomain -> SizeDomain
assumeSizeFacts [] sd = sd
assumeSizeFacts fs sd =
    propagateFacts (sd { sd_facts = fs ++ sd_facts sd })

-- Restore sd_facts and sd_bounds from a pre-branch SizeDomain snapshot while
-- preserving any sd_reqs recorded inside the branch.
restoreSizeFacts :: SizeDomain -> SizeDomain -> SizeDomain
restoreSizeFacts oldSd newSd = oldSd { sd_reqs = sd_reqs newSd }

-- Requirement-derived domain used after elaboration for SAT lower bounds and
-- Verilog parameter defaults. Distinct from SizeDomain so it cannot be passed
-- to `decideCmp`.
newtype ReqDomain = ReqDomain SizeDomain
    deriving (Eq, Show)

instance NFData ReqDomain where
    rnf (ReqDomain sd) = rnf sd

data CmpOp = CmpEQ | CmpLE | CmpLT
    deriving (Eq, Show)

emptySizeDomain :: SizeDomain
emptySizeDomain = SizeDomain [] S.empty M.empty [] []

-- Construct a SizeDomain from a module's KNum size parameters, solved auxiliary
-- variable bindings (each aux var has kind KNum, hence rhs >= 0), and all
-- numeric provisos (after substituting solved aux vars).
mkSizeDomain :: Position -> [Id] -> [IType] -> [(Id, [IType])] -> SizeDomain
mkSizeDomain modPos params auxRhsTypes provisos =
    let pset = S.fromList params
        initBounds = M.fromList [ (p, itvParam) | p <- params ]
        auxFacts = [ SFGe s (SizeConst 0)
                   | ty <- auxRhsTypes
                   , Just s <- [iTypeToSizeExpr ty] ]
        provisoFacts = concatMap provisoToFacts provisos
        facts = auxFacts ++ provisoFacts
        sd0 = propagateFacts SizeDomain {
                  sd_params   = params,
                  sd_paramSet = pset,
                  sd_bounds   = initBounds,
                  sd_facts    = facts,
                  sd_reqs     = []
              }
        seedReq r sd =
            case recordReq r sd of
              Right sd' -> sd'
              Left _    -> sd
        factToReqs (SFGe l r) = [SizeReq l r modPos (SRTypeOp "proviso")]
        factToReqs (SFEq l r) =
            [ SizeReq l r modPos (SRTypeOp "proviso")
            , SizeReq r l modPos (SRTypeOp "proviso") ]
        opReqs = concatMap (iTypeOpReqs modPos) auxRhsTypes
        seedReqs = concatMap factToReqs facts ++ opReqs
    in  L.foldl' (flip seedReq) sd0 seedReqs

-- Reconstruct a SizeDomain from its immutable proviso facts and accumulated
-- requirements (used when AConv receives an IModule from IExpand).
mkSizeDomainFromFacts :: [Id] -> [SizeFact] -> [SizeReq] -> SizeDomain
mkSizeDomainFromFacts params facts reqs =
    propagateFacts SizeDomain {
        sd_params   = params,
        sd_paramSet = S.fromList params,
        sd_bounds   = M.fromList [ (p, itvParam) | p <- params ],
        sd_facts    = facts,
        sd_reqs     = reverse reqs
    }

provisoToFacts :: (Id, [IType]) -> [SizeFact]
provisoToFacts (cls_id, [a, b, c])
    | Just sa <- iTypeToSizeExpr a
    , Just sb <- iTypeToSizeExpr b
    , Just sc <- iTypeToSizeExpr c =
        let nonNegs = [SFGe sa (SizeConst 0), SFGe sb (SizeConst 0), SFGe sc (SizeConst 0)]
        in  if cls_id == idAdd
            then SFEq (sa + sb) sc : nonNegs
            else if cls_id == idMul
            then SFEq (sa * sb) sc : nonNegs
            else if cls_id == idDiv
            then SFEq (sizeDiv sa sb) sc : SFGe sb (SizeConst 1) : nonNegs
            else if cls_id == idMax
            then SFEq (sizeMax sa sb) sc : SFGe sc sa : SFGe sc sb : nonNegs
            else if cls_id == idMin
            then SFEq (sizeMin sa sb) sc : SFGe sa sc : SFGe sb sc : nonNegs
            else []
provisoToFacts (cls_id, [a, b])
    | Just sa <- iTypeToSizeExpr a
    , Just sb <- iTypeToSizeExpr b =
        if cls_id == idLog
        then [SFEq (sizeLog2 sa) sb, SFGe sa (SizeConst 1), SFGe sb (SizeConst 0)]
        else if cls_id == idNumEq
        then [SFEq sa sb, SFGe sa (SizeConst 0), SFGe sb (SizeConst 0)]
        else []
provisoToFacts _ = []

mkSizeDomainFromReqsWith :: Bool -> [Id] -> [SizeReq] -> SizeDomain
mkSizeDomainFromReqsWith inferOpDomains params reqs =
    let geFacts = [ SFGe (sr_lhs r) (sr_rhs r) | r <- reqs ]
        -- Recover SFEq facts when both l >= r and r >= l appear in reqs
        -- (e.g. proviso equalities such as Add#(n, n, m) or Mul#(a, b, 16)).
        diffs = S.fromList [ normSizeExpr (sr_lhs r - sr_rhs r) | r <- reqs ]
        eqFacts = [ SFEq (sr_lhs r) (sr_rhs r)
                  | r <- reqs
                  , let d = normSizeExpr (sr_lhs r - sr_rhs r)
                  , S.member (negate d) diffs ]
    in  propagateFactsWith inferOpDomains SizeDomain {
            sd_params   = params,
            sd_paramSet = S.fromList params,
            sd_bounds   = M.fromList [ (p, itvParam) | p <- params ],
            sd_facts    = eqFacts ++ geFacts,
            sd_reqs     = reqs
        }

mkSizeDomainFromReqsInternal :: [Id] -> [SizeReq] -> SizeDomain
mkSizeDomainFromReqsInternal = mkSizeDomainFromReqsWith True

mkReqDomain :: [Id] -> [SizeReq] -> ReqDomain
mkReqDomain params reqs = ReqDomain (mkSizeDomainFromReqsInternal params reqs)

toReqDomain :: SizeDomain -> ReqDomain
toReqDomain sd = mkReqDomain (sd_params sd) (getSizeReqs sd)

-- Evaluate an ASize to a sound interval under the domain's current bounds.
evalItv :: SizeDomain -> ASize -> Itv
evalItv sd s =
    let lf = toSizeLin s
    in  L.foldl' step (itvConst (constPartLF lf)) (termsLF lf)
  where
    step acc (atom, k) = itvAdd acc (itvScale k (evalAtomItv sd atom))

-- Add temporary/scoped facts (e.g. from an enclosing branch condition) to a
-- SizeDomain and propagate them into its bounds without mutating sd_reqs.
addSizeFacts :: [SizeFact] -> SizeDomain -> SizeDomain
addSizeFacts [] sd = sd
addSizeFacts fs sd = propagateFacts (sd { sd_facts = fs ++ sd_facts sd })

isDomainEmpty :: SizeDomain -> Bool
isDomainEmpty sd = any itvEmpty (M.elems (sd_bounds sd))

evalAtomItv :: SizeDomain -> ASize -> Itv
evalAtomItv _  (SizeConst n) = itvConst n
evalAtomItv sd (SizeVar v)
    | S.member v (sd_paramSet sd) = M.findWithDefault itvParam v (sd_bounds sd)
    | otherwise                   = itvTop
evalAtomItv sd (SizeMul a b) = itvMul  (evalItv sd a) (evalItv sd b)
evalAtomItv sd (SizeDiv a b) = itvCDiv (evalItv sd a) (evalItv sd b)
evalAtomItv sd (SizeLog2 a)  = itvLog2 (evalItv sd a)
evalAtomItv sd (SizeExp2 a)  = itvExp2 (evalItv sd a)
evalAtomItv sd (SizeMax a b) =
    let base = itvMax (evalItv sd a) (evalItv sd b)
    in  case correlatedSumItv sd a b of
          Just (Itv (Just sLo) _) ->
              itvIntersect base (Itv (Just ((sLo + 1) `div` 2)) Nothing)
          _ -> base
evalAtomItv sd (SizeMin a b) =
    let base = itvMin (evalItv sd a) (evalItv sd b)
    in  case correlatedSumItv sd a b of
          Just (Itv _ (Just sHi)) ->
              itvIntersect base (Itv Nothing (Just (sHi `div` 2)))
          _ -> base
evalAtomItv sd (SizeIDiv k a b) =
    let ia = evalItv sd a
        ib = evalItv sd b
    in  case k of
          IDiv  -> itvDiv  ia ib
          IMod  -> itvMod  ia ib
          IQuot -> itvQuot ia ib
          IRem  -> itvRem  ia ib
evalAtomItv sd s             = evalItv sd s

-- Evaluate the interval of `a + b` ONLY when their shallow linear forms share
-- an atom with opposite signs (such as `abs(x) = max(x, -x)` or `max(x, c - x)`),
-- avoiding 2^d recursive re-evaluation on nested independent min/max trees.
correlatedSumItv :: SizeDomain -> ASize -> ASize -> Maybe Itv
correlatedSumItv sd a b =
    let la = toSizeLinShallow a
        lb = toSizeLinShallow b
        ma = M.fromList (termsLF la)
        mb = M.fromList (termsLF lb)
        hasOpposite =
            any (\(atom, k) -> case M.lookup atom mb of
                                 Just k' -> (k > 0 && k' < 0) || (k < 0 && k' > 0)
                                 Nothing -> False)
                (M.toList ma)
    in  if not hasOpposite
        then Nothing
        else let combined = M.filter (/= 0) (M.unionWith (+) ma mb)
                 cSum = constPartLF la + constPartLF lb
                 step acc (atom, k) = itvAdd acc (itvScale k (evalAtomItv sd atom))
             in  Just (L.foldl' step (itvConst cSum) (M.toList combined))

-- Propagate sd_facts into sd_bounds to a fixed point (bounded iterations),
-- stopping immediately once any variable interval becomes empty.
propagateFacts :: SizeDomain -> SizeDomain
propagateFacts = propagateFactsWith True

propagateFactsWith :: Bool -> SizeDomain -> SizeDomain
propagateFactsWith inferOpDomains sd0 = go (16 :: Int) sd0
  where
    hasEmpty = any itvEmpty . M.elems
    stepFact sdCur bmap f
      | hasEmpty bmap = bmap
      | otherwise     = propagateOneFact inferOpDomains sdCur bmap f
    go 0 sd = sd
    go n sd
      | hasEmpty (sd_bounds sd) = sd
      | otherwise =
          let b0 = sd_bounds sd
              b1 = L.foldl' (stepFact sd) b0 (sd_facts sd)
          in  if b1 == b0 || hasEmpty b1
              then sd { sd_bounds = b1 }
              else go (n - 1) (sd { sd_bounds = b1 })

tightenVar :: SizeDomain -> Id -> Itv -> M.Map Id Itv -> M.Map Id Itv
tightenVar sd v newItv bmap
    | not (S.member v (sd_paramSet sd)) = bmap
    | otherwise =
        let oldItv = M.findWithDefault itvParam v bmap
            inter@(Itv lo hi) = itvIntersect oldItv newItv
            bounded = case lo of
                        Just l | l >= maxSymSizeBound -> itvEmptyVal
                        _ -> case hi of
                               Just h | h < -maxSymSizeBound -> itvEmptyVal
                               _ -> inter
        in  M.insert v bounded bmap

propagateOneFact :: Bool -> SizeDomain -> M.Map Id Itv -> SizeFact -> M.Map Id Itv
propagateOneFact inferOpDomains sd bmap (SFGe lhs rhs) =
    let b1 = propagateLinearGe sd (lhs - rhs) bmap
    in  propagateNonlinearGe inferOpDomains sd (normSizeExpr lhs) (normSizeExpr rhs) b1
propagateOneFact inferOpDomains sd bmap (SFEq lhs rhs) =
    let l' = normSizeExpr lhs
        r' = normSizeExpr rhs
        b1 = propagateLinearGe sd (l' - r') bmap
        b2 = propagateLinearGe sd (r' - l') b1
        b3 = propagateNonlinearGe inferOpDomains sd l' r' b2
    in  propagateNonlinearGe inferOpDomains sd r' l' b3

-- Given linear constraint `diff >= 0`, tighten each linear variable `v` in diff:
--   k*v + rest >= 0  with  rest <= rHi
--     k > 0:  v >= ceil(-rHi / k)
--     k < 0:  v <= floor(rHi / (-k))
propagateLinearGe :: SizeDomain -> ASize -> M.Map Id Itv -> M.Map Id Itv
propagateLinearGe sd diff bmap0 =
    L.foldl' step bmap0 (termsLF (toSizeLin diff))
  where
    step bmap (SizeVar v, k) | S.member v (sd_paramSet sd) =
        let rest = diff - SizeConst k * SizeVar v
            restItv@(Itv _ rHi) = evalItv (sd { sd_bounds = bmap }) rest
        in  if itvEmpty restItv
            then bmap
            else case rHi of
                   Nothing -> bmap
                   Just h
                     | k > 0     -> tightenVar sd v (Itv (Just (divC (-h) k)) Nothing) bmap
                     | k < 0     -> tightenVar sd v (Itv Nothing (Just (h `div` (-k)))) bmap
                     | otherwise -> bmap
    step bmap _ = bmap

-- Invert common monotonic non-linear inequalities lhs >= rhs.
-- When inferOpDomains is False (used during subsumption pruning), do not
-- infer implicit operator-domain bounds (TLog a >= 1, TDiv b >= 1, TExp a >= 0)
-- from the mere presence of an operator in another requirement, so explicit
-- domain requirements are never pruned away and lost across module boundaries.
propagateNonlinearGe :: Bool -> SizeDomain -> ASize -> ASize -> M.Map Id Itv -> M.Map Id Itv
propagateNonlinearGe inferOpDomains sd lhs rhs bmap =
    let sd' = sd { sd_bounds = bmap }
        rhsItv@(Itv rLo _) = evalItv sd' rhs
        ge b expr = propagateLinearGe (sd { sd_bounds = b }) expr b
        bmapL
          | itvEmpty rhsItv = bmap
          | otherwise =
              case lhs of
                SizeLog2 a ->
                    let b1 = if inferOpDomains then ge bmap (a - 1) else bmap
                    in  case rLo of
                          Just c | c >= 1 ->
                              ge b1 (a - SizeConst (2 ^ min (c - 1) maxItvExp + 1))
                          _ -> b1
                SizeExp2 a ->
                    let b1 = if inferOpDomains then ge bmap a else bmap
                    in  case rLo of
                          Just c | c >= 1 -> ge b1 (a - SizeConst (log2 c))
                          _               -> b1
                SizeDiv a b ->
                    let b1 = if inferOpDomains then ge bmap (b - 1) else bmap
                        Itv bLo _ = evalItv (sd { sd_bounds = b1 }) b
                    in  case (rLo, bLo) of
                          (Just c, Just bl) | c >= 1 && bl >= 1 ->
                              ge b1 (a - SizeConst (bl * (c - 1) + 1))
                          _ -> b1
                SizeMul a b ->
                    let Itv aLo aHi = evalItv sd' a
                        Itv bLo bHi = evalItv sd' b
                    in  case rLo of
                          Just c | c >= 1 && maybe False (>= 0) aLo && maybe False (>= 0) bLo ->
                              let b1 = ge (ge bmap (a - 1)) (b - 1)
                                  b2 = if a == b
                                       then ge b1 (a - SizeConst (isqrtCeil c))
                                       else b1
                                  b3 = case bHi of
                                         Just bh | bh >= 1 -> ge b2 (a - SizeConst (divC c bh))
                                         _                 -> b2
                              in  case aHi of
                                    Just ah | ah >= 1 -> ge b3 (b - SizeConst (divC c ah))
                                    _                 -> b3
                          _ -> bmap
                SizeMin a b ->
                    let b1 = propagateOneFact inferOpDomains sd' bmap (SFGe a rhs)
                    in  propagateOneFact inferOpDomains (sd { sd_bounds = b1 }) b1 (SFGe b rhs)
                SizeMax a b ->
                    let Itv _ aHi = evalItv sd' a
                        Itv _ bHi = evalItv sd' b
                    in  case rLo of
                          Just c ->
                              let b1 = case bHi of
                                         Just bh | bh < c -> ge bmap (a - SizeConst c)
                                         _                -> bmap
                              in  case aHi of
                                    Just ah | ah < c -> ge b1 (b - SizeConst c)
                                    _                -> b1
                          _ -> bmap
                _ -> bmap
        sd'' = sd { sd_bounds = bmapL }
        lhsItv@(Itv _ lHi) = evalItv sd'' lhs
    in  if itvEmpty lhsItv
        then bmapL
        else case rhs of
               SizeMax a b ->
                   let b1 = propagateOneFact inferOpDomains sd'' bmapL (SFGe lhs a)
                   in  propagateOneFact inferOpDomains (sd { sd_bounds = b1 }) b1 (SFGe lhs b)
               SizeMin a b ->
                   let Itv aLo _ = evalItv sd'' a
                       Itv bLo _ = evalItv sd'' b
                   in  case lHi of
                         Just c ->
                             let b1 = case bLo of
                                        Just bl | bl > c -> ge bmapL (SizeConst c - a)
                                        _                -> bmapL
                             in  case aLo of
                                   Just al | al > c -> ge b1 (SizeConst c - b)
                                   _                -> b1
                         _ -> bmapL
               SizeLog2 a ->
                   let b1 = if inferOpDomains then ge bmapL (a - 1) else bmapL
                   in  case lHi of
                         Just c | c >= 0 && c <= maxItvExp -> ge b1 (SizeConst (2 ^ c) - a)
                         Just c | c < 0                    -> ge b1 (SizeConst 0 - a)
                         _                                 -> b1
               SizeExp2 a ->
                   let b1 = if inferOpDomains then ge bmapL a else bmapL
                   in  case lHi of
                         Just c | c >= 1 ->
                             let k = log2 c
                                 fl = if 2 ^ k == c then k else k - 1
                             in  ge b1 (SizeConst fl - a)
                         Just c | c <= 0 -> ge b1 (SizeConst (-1) - a)
                         _               -> b1
               SizeDiv a b ->
                   let b1 = if inferOpDomains then ge bmapL (b - 1) else bmapL
                       Itv _ bHi = evalItv (sd { sd_bounds = b1 }) b
                   in  case (lHi, bHi) of
                         (Just c, Just bh) | c >= 0 && bh >= 1 -> ge b1 (SizeConst (bh * c) - a)
                         _                                     -> b1
               SizeMul a b ->
                   let Itv aLo _ = evalItv sd'' a
                       Itv bLo _ = evalItv sd'' b
                   in  case lHi of
                         Just c | c >= 0 ->
                             let b0 = if a == b && maybe False (>= 0) aLo
                                      then ge bmapL (SizeConst (isqrtFloor c) - a)
                                      else bmapL
                                 b1 = case bLo of
                                        Just bl | bl >= 1 && maybe False (>= 0) aLo ->
                                            ge b0 (SizeConst (c `div` bl) - a)
                                        _ -> b0
                             in  case aLo of
                                   Just al | al >= 1 && maybe False (>= 0) bLo ->
                                       ge b1 (SizeConst (c `div` al) - b)
                                   _ -> b1
                         _ -> bmapL
               _ -> bmapL

-- ==============================
-- Sound comparison decision (uses ONLY sd_facts / sd_bounds, NEVER sd_reqs)

-- Structural non-negative deltas implied by the definitions of operators in
-- an ASize (sound in every valid assignment satisfying sd_bounds).
structuralGeDeltas :: SizeDomain -> ASize -> [ASize]
structuralGeDeltas sd = go
  where
    go s = concatMap (atomDeltas . fst) (termsLF (toSizeLin s))
    loAtLeast k s = case evalItv sd s of
                      Itv (Just l) _ -> l >= k
                      _              -> False
    atomDeltas a@(SizeMax x y) = [a - x, a - y] ++ go x ++ go y
    atomDeltas a@(SizeMin x y) = [x - a, y - a] ++ go x ++ go y
    atomDeltas a@(SizeMul x y) =
        [a - x | loAtLeast 0 x && loAtLeast 1 y] ++
        [a - y | loAtLeast 0 y && loAtLeast 1 x] ++
        go x ++ go y
    atomDeltas a@(SizeLog2 x) = [x - a | loAtLeast 1 x] ++ go x
    atomDeltas a@(SizeDiv x y) =
        [x - a | loAtLeast 0 x && loAtLeast 1 y] ++ go x ++ go y
    atomDeltas a@(SizeIDiv k x y) =
        (if loAtLeast 0 x && loAtLeast 1 y
         then case k of
                IDiv  -> [x - a]
                IQuot -> [x - a]
                IMod  -> [x - a, (y - SizeConst 1) - a]
                IRem  -> [x - a, (y - SizeConst 1) - a]
         else [])
        ++ go x ++ go y
    atomDeltas (SizeExp2 x) = go x
    atomDeltas _            = []

-- Decide whether `a `op` b` holds for EVERY admissible assignment satisfying
-- sd_facts. Returns Nothing when undecided.
decideCmp :: SizeDomain -> CmpOp -> ASize -> ASize -> Maybe Bool
decideCmp sd = decideCmpDepth sd (2 :: Int)

decideCmpDepth :: SizeDomain -> Int -> CmpOp -> ASize -> ASize -> Maybe Bool
decideCmpDepth sd depth op a b =
    let diff = a - b
        baseItv = evalItv sd diff
        eqDeltas = [ e1 - e2 | SFEq e1 e2 <- sd_facts sd ]
        geDeltas = [ fL - fR | SFGe fL fR <- sd_facts sd ]
                ++ structuralGeDeltas sd a
                ++ structuralGeDeltas sd b
        eqItv = L.foldl'
                    (\acc delta ->
                       acc `itvIntersect` evalItv sd (diff + delta)
                           `itvIntersect` evalItv sd (diff - delta))
                    baseItv
                    eqDeltas
        stepGe (Itv accLo accHi) d =
            let Itv dLo _ = evalItv sd (diff - d)
                Itv _ dHi = evalItv sd (diff + d)
            in  Itv (maxLo accLo dLo) (minHi accHi dHi)
        relItv = L.foldl' stepGe eqItv geDeltas
        Itv lo hi = relItv
        direct
          | itvEmpty relItv = Nothing
          | otherwise =
              case op of
                CmpEQ
                  | lo == Just 0 && hi == Just 0                 -> Just True
                  | maybe False (> 0) lo || maybe False (< 0) hi -> Just False
                  | otherwise                                    -> Nothing
                CmpLE
                  | maybe False (<= 0) hi                        -> Just True
                  | maybe False (> 0) lo                         -> Just False
                  | otherwise                                    -> Nothing
                CmpLT
                  | maybe False (< 0) hi                         -> Just True
                  | maybe False (>= 0) lo                        -> Just False
                  | otherwise                                    -> Nothing
        le x y = decideCmpDepth sd (depth - 1) CmpLE x y == Just True
    in  case direct of
          Just r -> Just r
          Nothing | depth > 0 && op == CmpLE ->
              case normSizeExpr b of
                SizeMax x y | le a x || le a y -> Just True
                SizeMin x y | le a x && le a y -> Just True
                _ -> case normSizeExpr a of
                       SizeMin x y | le x b || le y b -> Just True
                       SizeMax x y | le x b && le y b -> Just True
                       SizeLog2 x | le (SizeConst 0) b ->
                           if le x (b + 1)
                           then Just True
                           else case (termsLF (toSizeLin x), constPartLF (toSizeLin x)) of
                                  ([(SizeExp2 e, 1)], c)
                                    | c <= 1 && le (SizeConst 0) e && le e (b - 1) ->
                                      Just True
                                  _ -> Nothing
                       _ -> Nothing
          Nothing -> Nothing

-- Canonicalize an ASize modulo sd's SFEq proviso/requirement equalities so
-- provably equal expressions (e.g. Bit#(TMul#(a,b)) vs Bit#(16) under
-- Mul#(a,b,16), Bit#(2*TDiv#(w,2)) vs Bit#(w), Bit#(m) vs Bit#(2*n)) map to
-- the same canonical ASize (and to SizeConst when bounded to a singleton).
canonicalSizeUnderFacts :: SizeDomain -> ASize -> ASize
canonicalSizeUnderFacts sd s0 =
    let sNorm = normSizeExpr s0
    in  case evalItv sd sNorm of
          Itv (Just lo) (Just hi) | lo == hi -> SizeConst lo
          _ ->
            let eqFacts = [ (normSizeExpr l, normSizeExpr r) | SFEq l r <- sd_facts sd ]
                isVarAtom (SizeVar _) = True
                isVarAtom _           = False
                -- Triangularized linear substitution map for purely linear equalities
                -- (eliminating the largest-order variable with coefficient +/-1).
                addLinRule lmap (l, r) =
                    let d = normSizeExpr (substSizeExpr lmap (l - r))
                        ts = termsLF (toSizeLin d)
                    in  if all (isVarAtom . fst) ts
                        then let unitVars = [ (v, k) | (SizeVar v, k) <- ts, abs k == 1 ]
                             in  case L.sortBy (\a b -> compare (fst b) (fst a)) unitVars of
                                   ((v, k) : _) ->
                                       let rest = d - SizeConst k * SizeVar v
                                           rhs  = normSizeExpr (if k > 0 then negate rest else rest)
                                           vSub = M.singleton v rhs
                                           lmap' = M.map (normSizeExpr . substSizeExpr vSub) lmap
                                       in  M.insert v rhs lmap'
                                   [] -> lmap
                        else lmap
                linMap = L.foldl' addLinRule M.empty eqFacts
                -- Oriented rewrite rules for nonlinear equalities (e.g. a*b -> 16,
                -- max(a,b) -> 8, 2*TDiv#(w,2) -> w), rewriting higher-cost to lower-cost.
                nlRules =
                    [ if (sizeCost l', l') >= (sizeCost r', r')
                      then (l', r')
                      else (r', l')
                    | (l, r) <- eqFacts
                    , let l' = normSizeExpr (substSizeExpr linMap l)
                          r' = normSizeExpr (substSizeExpr linMap r)
                    , l' /= r'
                    , not (all (isVarAtom . fst) (termsLF (toSizeLin (l' - r'))))
                    ]
                rwOnce s =
                    let s1 = case s of
                               SizeAdd x y -> SizeAdd (rwOnce x) (rwOnce y)
                               SizeSub x y -> SizeSub (rwOnce x) (rwOnce y)
                               SizeMul x y -> SizeMul (rwOnce x) (rwOnce y)
                               SizeDiv x y -> SizeDiv (rwOnce x) (rwOnce y)
                               SizeLog2 x  -> SizeLog2 (rwOnce x)
                               SizeExp2 x  -> SizeExp2 (rwOnce x)
                               SizeMax x y -> SizeMax (rwOnce x) (rwOnce y)
                               SizeMin x y -> SizeMin (rwOnce x) (rwOnce y)
                               _           -> s
                        s2 = normSizeExpr (substSizeExpr linMap s1)
                    in  case L.find (\(lhs, _) -> lhs == s2) nlRules of
                          Just (_, rhs) -> rhs
                          Nothing       -> s2
                rwFix 0 s = s
                rwFix n s =
                    let s' = rwOnce s
                    in  if s' == s then s else rwFix (n - 1) s'
                sFin = rwFix (8 :: Int) sNorm
            in  case evalItv sd sFin of
                  Itv (Just lo) (Just hi) | lo == hi -> SizeConst lo
                  _                                  -> sFin

-- Decide whether two ASize expressions are provably equal under sd's facts.
decideSizeEq :: SizeDomain -> ASize -> ASize -> Bool
decideSizeEq sd a0 b0
    | normSizeExpr a0 == normSizeExpr b0 = True
    | decideCmp sd CmpEQ a0 b0 == Just True = True
    | otherwise =
        let a1 = canonicalSizeUnderFacts sd a0
            b1 = canonicalSizeUnderFacts sd b0
        in  a1 == b1 || decideCmp sd CmpEQ a1 b1 == Just True

reqSizeEq :: ReqDomain -> ASize -> ASize -> Bool
reqSizeEq (ReqDomain sd) = decideSizeEq sd

reqCanonicalSize :: ReqDomain -> ASize -> ASize
reqCanonicalSize (ReqDomain sd) = canonicalSizeUnderFacts sd

-- ==============================
-- Recording, extracting, and normalizing requirements

-- Normalize a SizeReq (lhs >= rhs) into canonical form with positive terms on
-- both sides and constant offsets collected on the RHS (e.g., w - 3 >= 0
-- becomes w >= 3; 255 - w >= 0 becomes 255 >= w).
normSizeReq :: SizeReq -> SizeReq
normSizeReq req =
    let lf = toSizeLin (sr_lhs req - sr_rhs req)
        c  = constPartLF lf
        (posTerms, negTerms) = L.partition ((> 0) . snd) (termsLF lf)
        mkTerm (atom, k) = if k == 1 then atom else normSizeExpr (SizeMul (SizeConst k) atom)
        ps = map mkTerm posTerms
        ns = map (\(a, k) -> mkTerm (a, -k)) negTerms
        sumSizes []     = SizeConst 0
        sumSizes (x:xs) = L.foldl' (\a b -> normSizeExpr (SizeAdd a b)) x xs
        posSum = sumSizes ps
        negSum = sumSizes ns
        (lhs', rhs')
          | c <= 0 =
              let r | null ns   = SizeConst (-c)
                    | c == 0    = negSum
                    | otherwise = normSizeExpr (SizeAdd negSum (SizeConst (-c)))
              in  (posSum, r)
          | null ps   = (SizeConst c, negSum)
          | otherwise = (normSizeExpr (SizeAdd posSum (SizeConst c)), negSum)
    in  req { sr_lhs = lhs', sr_rhs = rhs' }

-- Extract type-level operator domain requirements from a numeric IType
-- (preserving TSub a >= b before ASize normalization can cancel (a - b) + b).
iTypeOpReqs :: Position -> IType -> [SizeReq]
iTypeOpReqs pos = go
  where
    go (ITAp (ITCon op _ _) a)
        | op == idTLog =
            [ SizeReq sa (SizeConst 1) pos (SRTypeOp "TLog")
            | Just sa <- [iTypeToSizeExpr a] ] ++ go a
        | op == idTExp =
            [ req
            | Just sa <- [iTypeToSizeExpr a]
            , req <- SizeReq sa (SizeConst 0) pos (SRTypeOp "TExp")
                   : [ SizeReq (SizeConst 62) sa pos (SRIntermWidth 64)
                     | not (isConcreteSize sa) ] ] ++ go a
    go (ITAp (ITAp (ITCon op _ _) a) b)
        | op == idTSub =
            [ SizeReq sa sb pos (SRTypeOp "TSub")
            | Just sa <- [iTypeToSizeExpr a]
            , Just sb <- [iTypeToSizeExpr b] ] ++ go a ++ go b
        | op == idTDiv =
            [ SizeReq sb (SizeConst 1) pos (SRTypeOp "TDiv")
            | Just sb <- [iTypeToSizeExpr b] ] ++ go a ++ go b
        | otherwise = go a ++ go b
    go (ITAp f a) = go f ++ go a
    go _ = []

-- Extract operator domain requirements from an ASize expression.
aSizeOpReqs :: Position -> ASize -> [SizeReq]
aSizeOpReqs pos = go
  where
    go (SizeConst _) = []
    go (SizeVar _)   = []
    go (SizeAdd a b) = go a ++ go b
    go (SizeSub a b) = go a ++ go b
    go (SizeMul a b) = go a ++ go b
    go (SizeDiv a b) = SizeReq b (SizeConst 1) pos (SRTypeOp "TDiv") : go a ++ go b
    go (SizeLog2 a)  = SizeReq a (SizeConst 1) pos (SRTypeOp "TLog") : go a
    go (SizeExp2 a)  =
        SizeReq a (SizeConst 0) pos (SRTypeOp "TExp")
        : [ SizeReq (SizeConst 62) a pos (SRIntermWidth 64)
          | not (isConcreteSize a) ]
        ++ go a
    go (SizeMax a b) = go a ++ go b
    go (SizeMin a b) = go a ++ go b
    go (SizeIDiv k a b) =
        SizeReq (sizeMax b (negate b)) (SizeConst 1) pos (SRTypeOp (intDivKindName k))
        : go a ++ go b

-- Collect 64-bit representability requirements for subexpressions evaluated
-- in 64-bit unsigned Verilog width/parameter arithmetic (AVerilogUtil.sizeToVExpr),
-- preventing silent 64-bit wraparound such as `1 + min(100, w * w)` at w = 2^32.
aSizeVerilogWidthReqs :: Position -> ASize -> [SizeReq]
aSizeVerilogWidthReqs pos = go
  where
    maxU64 = maxSymSizeBound - 1
    fit64 s
      | isConcreteSize s = []
      | SizeVar _ <- s   = []
      | otherwise        = [SizeReq (SizeConst maxU64) s pos (SRIntermWidth 64)]
    go (SizeConst _)   = []
    go (SizeVar _)     = []
    go s@(SizeAdd a b) = fit64 s ++ go a ++ go b
    go s@(SizeSub a b) = SizeReq a b pos (SRIntermWidth 64) : fit64 s ++ go a ++ go b
    go s@(SizeMul a b) = fit64 s ++ go a ++ go b
    go (SizeDiv a b)   =
        let num = sizeDivNumerator a b
        in  fit64 num ++ go num ++ go b
    go (SizeLog2 a)    = go a
    go (SizeExp2 a)    = go a
    go (SizeMax a b)     = go a ++ go b
    go (SizeMin a b)     = go a ++ go b
    go (SizeIDiv _ a b)  = go a ++ go b

-- Collect intermediate-width SizeReqs for lowering an ASize value expression
-- (`ICSize`) into bit width `targetSz`. Non-modular operations (SizeDiv,
-- SizeLog2, SizeMax, SizeMin, SizeIDiv) evaluate at opW = max 64 targetBits,
-- and SizeExp2 shift counts evaluate at 32 bits.
aSizeIntermReqs :: SizeDomain -> Position -> ASize -> ASize -> [SizeReq]
aSizeIntermReqs sd pos = go
  where
    isNonNeg x = case evalItv sd x of { Itv (Just lo) _ -> lo >= 0; _ -> False }
    isPos    x = case evalItv sd x of { Itv (Just lo) _ -> lo >= 1; _ -> False }
    mayBeNegOne x = case evalItv sd x of
                      Itv mLo mHi -> maybe True (<= -1) mLo && maybe True (>= -1) mHi
    opWidthOf dstSz = case dstSz of { SizeConst k | k > 64 -> k; _ -> 64 }

    boundReqRange w loLim hiLim x =
        case evalItv sd x of
          Itv (Just lo) (Just hi) | lo >= loLim && hi <= hiLim -> []
          Itv mLo mHi ->
              [ SizeReq x (SizeConst loLim) pos (SRIntermWidth w)
              | loLim < 0 || not (maybe False (>= loLim) mLo)
              , not (maybe False (>= loLim) mLo) ] ++
              [ SizeReq (SizeConst hiLim) x pos (SRIntermWidth w)
              | not (maybe False (<= hiLim) mHi) ]

    boundReq w needSigned x
        | needSigned =
            let minS = -(1 `shiftL` fromInteger (w - 1))
                maxS = (1 `shiftL` fromInteger (w - 1)) - 1
            in  boundReqRange w minS maxS x
        | otherwise =
            let maxU = (1 `shiftL` fromInteger w) - 1
            in  boundReqRange w 0 maxU x

    go _     (SizeConst _) = []
    go _     (SizeVar _)   = []
    go dstSz (SizeAdd a b) = go dstSz a ++ go dstSz b
    go dstSz (SizeSub a b) = go dstSz a ++ go dstSz b
    go dstSz (SizeMul a b) = go dstSz a ++ go dstSz b
    go dstSz (SizeDiv a b) =
        let w = opWidthOf dstSz
            num = sizeDivNumerator a b
        in  boundReq w False num ++ boundReq w False b ++
            go (SizeConst w) num ++ go (SizeConst w) b
    go dstSz (SizeLog2 a) =
        let w = opWidthOf dstSz
        in  boundReq w False a ++ go (SizeConst w) a
    go _     (SizeExp2 a) =
        boundReq 32 False a ++ go (SizeConst 32) a
    go dstSz (SizeMax a b) = goMinMax dstSz a b
    go dstSz (SizeMin a b) = goMinMax dstSz a b
    go dstSz (SizeIDiv kind a b) =
        let w = opWidthOf dstSz
            signed = not (isNonNeg a && isPos b)
            -- Guard signed INT_MIN / -1 overflow (quotient +2^(w-1) overflows signed w bits).
            -- When b is statically -1, tighten a >= -(2^(w-1) - 1) directly; when b may be -1
            -- but is not fixed to -1, emit the exact joint condition not(a == INT_MIN && b == -1)
            -- so valid specializations like INT_MIN / 2 are preserved.
            aReqs
              | signed && (kind == IDiv || kind == IQuot) && mayBeNegOne b =
                  let maxS = (1 `shiftL` fromInteger (w - 1)) - 1
                      minS = -(maxS + 1)
                  in  if decideCmp sd CmpEQ b (SizeConst (-1)) == Just True
                        then boundReqRange w (-maxS) maxS a
                        else let mayBeMinS = case evalItv sd a of
                                               Itv (Just lo) _ -> lo <= minS
                                               _               -> True
                                 jointGuard =
                                     [ SizeReq
                                         (sizeMax (normSizeExpr (a - SizeConst minS))
                                                  (sizeMax (normSizeExpr (b + SizeConst 1))
                                                           (normSizeExpr (SizeConst (-1) - b))))
                                         (SizeConst 1) pos (SRIntermWidth w)
                                     | mayBeMinS ]
                             in  boundReq w True a ++ jointGuard
              | otherwise = boundReq w signed a
        in  aReqs ++ boundReq w signed b ++
            go (SizeConst w) a ++ go (SizeConst w) b

    goMinMax dstSz a b =
        let w = opWidthOf dstSz
            signed = not (isNonNeg a && isNonNeg b)
        in  boundReq w signed a ++ boundReq w signed b ++
            go (SizeConst w) a ++ go (SizeConst w) b

-- Record a SizeReq (sr_lhs >= sr_rhs) against a SizeDomain:
--   - Normalize into canonical form (e.g. w - 3 >= 0 -> w >= 3).
--   - If provably contradicted by sd_facts: return Left req'.
--   - If tautologically true on the base KNum >= 0 domain: drop it.
--   - Otherwise: record in sd_reqs (never mutating sd_facts or sd_bounds).
recordReq :: SizeReq -> SizeDomain -> Either SizeReq SizeDomain
recordReq req0 sd =
    let req = normSizeReq req0
        lhs = sr_lhs req
        rhs = sr_rhs req
        baseSd = SizeDomain {
                     sd_params   = sd_params sd,
                     sd_paramSet = sd_paramSet sd,
                     sd_bounds   = M.fromList [ (p, itvParam) | p <- sd_params sd ],
                     sd_facts    = [],
                     sd_reqs     = []
                 }
    in  case decideCmp sd CmpLE rhs lhs of
          Just False -> Left req
          _ -> case decideCmp baseSd CmpLE rhs lhs of
                 Just True -> Right sd
                 _         -> Right (sd { sd_reqs = req : sd_reqs sd })

-- Return the deduplicated, tightened, and subsumption-pruned list of
-- requirements in deterministic order.
getSizeReqs :: SizeDomain -> [SizeReq]
getSizeReqs sd =
    let raw = reverse (sd_reqs sd)
        isUserPos p = isUsefulPosition p && getPositionFile p /= "Prelude.bs"
        preferNew r oldR = isUserPos (sr_pos r) && not (isUserPos (sr_pos oldR))
        step (loMap, hiMap, genMap) r =
            case (sr_lhs r, sr_rhs r) of
              (lhs, SizeConst c) | not (isConcreteSize lhs) ->
                  let upd (oc, oldR)
                        | c > oc || (c == oc && preferNew r oldR) = (c, r)
                        | otherwise                               = (oc, oldR)
                  in  (M.insertWith (\_ o -> upd o) lhs (c, r) loMap, hiMap, genMap)
              (SizeConst c, rhs) | not (isConcreteSize rhs) ->
                  let upd (oc, oldR)
                        | c < oc || (c == oc && preferNew r oldR) = (c, r)
                        | otherwise                               = (oc, oldR)
                  in  (loMap, M.insertWith (\_ o -> upd o) rhs (c, r) hiMap, genMap)
              (lhs, rhs) ->
                  let key = normSizeExpr (lhs - rhs)
                      upd oldR = if preferNew r oldR then r else oldR
                  in  (loMap, hiMap, M.insertWith (\_ old -> upd old) key r genMap)
        (loMap, hiMap, genMap) = L.foldl' step (M.empty, M.empty, M.empty) raw
        deduped = L.sortBy (\a b -> compare (sr_lhs a, sr_rhs a) (sr_lhs b, sr_rhs b))
                           (map snd (M.elems loMap) ++ map snd (M.elems hiMap) ++ M.elems genMap)
    in  pruneSubsumedReqs (sd_params sd) deduped

-- Sound greedy subsumption pruning: removes a requirement `r` only when the
-- remaining requirements provably imply `r`.
pruneSubsumedReqs :: [Id] -> [SizeReq] -> [SizeReq]
pruneSubsumedReqs _      reqs | length reqs <= 1 || length reqs > 128 = reqs
pruneSubsumedReqs params reqs =
    let sdAll = mkSizeDomainFromReqsInternal params reqs
    in  if any itvEmpty (M.elems (sd_bounds sdAll))
        then reqs
        else
            let indexed = zip [(0 :: Int)..] reqs
                ordered = L.sortBy cmpCand indexed
                cmpCand (i1, r1) (i2, r2) =
                    case compare (reqComplexity r2) (reqComplexity r1) of
                      EQ -> compare i1 i2
                      o  -> o
                active0 = M.fromList indexed
                activeFinal = L.foldl' tryDrop active0 ordered
                tryDrop active (idx, r) =
                    let others = M.elems (M.delete idx active)
                        sdOthers = mkSizeDomainFromReqsWith False params others
                        implied = not (any itvEmpty (M.elems (sd_bounds sdOthers)))
                               && decideCmp sdOthers CmpLE (sr_rhs r) (sr_lhs r) == Just True
                    in  if implied then M.delete idx active else active
            in  L.sortBy (\a b -> compare (sr_lhs a, sr_rhs a) (sr_lhs b, sr_rhs b))
                         (M.elems activeFinal)

reqComplexity :: SizeReq -> Int
reqComplexity r =
    case (sr_lhs r, sr_rhs r) of
      (SizeVar _, SizeConst _) -> 0
      (SizeConst _, SizeVar _) -> 0
      (SizeVar _, SizeVar _)   -> 1
      (SizeVar _, SizeAdd (SizeVar _) (SizeConst _)) -> 1
      (SizeAdd (SizeVar _) (SizeConst _), SizeVar _) -> 1
      (lhs, rhs) -> 2 + sizeCost lhs + sizeCost rhs
sizeCost :: ASize -> Int
sizeCost (SizeConst _)    = 0
sizeCost (SizeVar _)      = 1
sizeCost (SizeAdd a b)    = 1 + sizeCost a + sizeCost b
sizeCost (SizeSub a b)    = 1 + sizeCost a + sizeCost b
sizeCost (SizeMul a b)    = 5 + sizeCost a + sizeCost b
sizeCost (SizeDiv a b)    = 8 + sizeCost a + sizeCost b
sizeCost (SizeLog2 a)     = 8 + sizeCost a
sizeCost (SizeExp2 a)     = 8 + sizeCost a
sizeCost (SizeMax a b)    = 6 + sizeCost a + sizeCost b
sizeCost (SizeMin a b)    = 6 + sizeCost a + sizeCost b
sizeCost (SizeIDiv _ a b) = 8 + sizeCost a + sizeCost b

-- ==============================
-- Satisfiability checking and minimal admissible parameter defaults

data SatResult
    = SatWitness !(M.Map Id Integer)
    | UnsatProven ![SizeReq]
    | SatUnknown
    deriving (Eq, Show)

-- Detect contradictions among coupled linear difference constraints using
-- Bellman-Ford negative-cycle detection over nodes {0 = ZERO, 1..n = sd_params}.
hasLinearDiffCycle :: SizeDomain -> Bool
hasLinearDiffCycle sd =
    let params = sd_params sd
        n = length params
        idxMap = M.fromList (zip params [(1 :: Int)..])
        boundEdges =
            concat
              [ [ (iv, 0, -lo) | Just lo <- [mLo] ] ++
                [ (0, iv, hi)  | Just hi <- [mHi] ]
              | p <- params
              , Just iv <- [M.lookup p idxMap]
              , let Itv mLo mHi = M.findWithDefault itvNonNeg p (sd_bounds sd)
              ]
        geEdges diff =
            let ts = termsLF (toSizeLin diff)
                varTerms = [ (v, k) | (SizeVar v, k) <- ts, S.member v (sd_paramSet sd) ]
            in  case varTerms of
                  [(v, k)] | k /= 0 ->
                      let rest = diff - SizeConst k * SizeVar v
                      in  case (M.lookup v idxMap, evalItv sd rest) of
                            (Just iv, Itv _ (Just h))
                              | k > 0     -> [(iv, 0, -(divC (-h) k))]
                              | otherwise -> [(0, iv, h `div` (-k))]
                            _ -> []
                  [(v1, k1), (v2, k2)] | k1 == -k2 && k1 /= 0 ->
                      let rest = diff - (SizeConst k1 * SizeVar v1 + SizeConst k2 * SizeVar v2)
                      in  case (M.lookup v1 idxMap, M.lookup v2 idxMap, evalItv sd rest) of
                            (Just iv1, Just iv2, Itv _ (Just h))
                              | k1 > 0    -> [(iv1, iv2, h `div` k1)]
                              | otherwise -> [(iv2, iv1, h `div` (-k1))]
                            _ -> []
                  _ -> []
        factEdges (SFGe l r) = geEdges (l - r)
        factEdges (SFEq l r) = geEdges (l - r) ++ geEdges (r - l)
        edges = boundEdges ++ concatMap factEdges (sd_facts sd)
        initDist = M.fromList [ (i, (0 :: Integer)) | i <- [0..n] ]
        relaxOnce d = L.foldl' relaxEdge d edges
        relaxEdge d (u, v, w) =
            let du = M.findWithDefault 0 u d
                dv = M.findWithDefault 0 v d
                cand = du + w
            in  if cand < dv then M.insert v cand d else d
        stepN 0 d = d
        stepN k d =
            let d' = relaxOnce d
            in  if d' == d then d else stepN (k - 1) d'
        finalDist = stepN n initDist
        canStillRelax (u, v, w) =
            M.findWithDefault 0 u finalDist + w < M.findWithDefault 0 v finalDist
    in  not (null edges) && any canStillRelax edges

checkCombinedDomain :: SizeDomain -> Either [SizeReq] SizeDomain
checkCombinedDomain sd =
    let reqs = getSizeReqs sd
        reqFacts = [ SFGe (sr_lhs r) (sr_rhs r) | r <- reqs ]
        sdAll = propagateFacts (sd { sd_facts = sd_facts sd ++ reqFacts })
        badVar = any itvEmpty (M.elems (sd_bounds sdAll))
        badCycle = not badVar && hasLinearDiffCycle sdAll
        badReq = [ r | r <- reqs
                 , decideCmp sdAll CmpLE (sr_rhs r) (sr_lhs r) == Just False ]
    in  if badVar || badCycle || not (null badReq)
        then Left (if null badReq then reqs else badReq)
        else Right sdAll

-- Solve a SizeDomain for a verified minimal admissible assignment of its size
-- parameters (used for satisfiability checking and Verilog parameter defaults).
solveSizeDomain :: SizeDomain -> SatResult
solveSizeDomain sd =
    case checkCombinedDomain sd of
      Left bads -> UnsatProven bads
      Right sdAll ->
          let params = sd_params sdAll
              pset   = sd_paramSet sdAll
              bounds = sd_bounds sdAll
              facts  = sd_facts sdAll
              reqs   = getSizeReqs sd
              loOf p = case M.lookup p bounds of
                         Just (Itv (Just l) _) -> max 0 l
                         _                     -> 0
              hiOf p = case M.lookup p bounds of
                         Just (Itv _ h) -> h
                         _              -> Nothing
              initVal p =
                  let lo = loOf p
                  in  if lo == 0 && maybe True (>= 1) (hiOf p) then 1 else lo
              env0    = M.fromList [ (p, initVal p) | p <- params ]
              envZero = M.fromList [ (p, loOf p)    | p <- params ]
              checkFact env (SFGe l r) =
                  case (evalSizeConcrete env l, evalSizeConcrete env r) of
                    (Right vl, Right vr) -> vl >= vr
                    _                    -> False
              checkFact env (SFEq l r) =
                  case (evalSizeConcrete env l, evalSizeConcrete env r) of
                    (Right vl, Right vr) -> vl == vr
                    _                    -> False
              inBounds p v =
                  v >= 0 && v < maxSymSizeBound &&
                  case M.lookup p bounds of
                    Just (Itv ml mh) -> maybe True (v >=) ml && maybe True (v <=) mh
                    Nothing          -> True
              checkAll env =
                  all (\p -> inBounds p (M.findWithDefault (-1) p env)) params &&
                  all (checkFact env) facts &&
                  null (checkSizeReqsConcrete env reqs)
              -- Single-pass linear/equality propagation for coupled provisos
              -- (e.g. Add#(a, b, 1000), Add#(n, n, m), Log#(n, k)).
              eqRefine envInit = go (max 1 (length params) * 2) envInit
                where
                  eqFacts = [ (l, r) | SFEq l r <- facts ]
                  go 0 e = e
                  go n e =
                      let e' = L.foldl' stepEq e eqFacts
                      in  if e' == e then e else go (n - 1) e'
                  stepEq e (l, r) =
                      case (evalSizeConcrete e l, evalSizeConcrete e r) of
                        (Right vl, Right vr) | vl == vr -> e
                        _ ->
                          let diff = l - r
                              cands = [ (v, k) | (SizeVar v, k) <- termsLF (toSizeLin diff)
                                               , S.member v pset, k /= 0 ]
                              tryFix [] = e
                              tryFix ((v, k):rest) =
                                  let other = diff - SizeConst k * SizeVar v
                                  in  case evalSizeConcrete e other of
                                        Right ov
                                          | (-ov) `mod` k == 0 ->
                                              let v' = (-ov) `div` k
                                              in  if inBounds v v'
                                                  then M.insert v v' e
                                                  else tryFix rest
                                        _ -> tryFix rest
                          in  tryFix cands
              candidates = [ env0, envZero, eqRefine env0, eqRefine envZero ]
          in  case L.find checkAll candidates of
                Just sol -> SatWitness sol
                Nothing  -> boundedSearch params bounds reqs checkAll

solveReqDomain :: ReqDomain -> SatResult
solveReqDomain (ReqDomain sd) = solveSizeDomain sd

-- Deterministic bounded search over parameter intervals in declared sd_params order.
-- If every parameter has a finite interval and the Cartesian product fits within
-- the exhaustive budget, exhausting it proves unsatisfiability (UnsatProven).
boundedSearch :: [Id]
              -> M.Map Id Itv
              -> [SizeReq]
              -> (M.Map Id Integer -> Bool)
              -> SatResult
boundedSearch params bounds reqs checkAll =
    let maxExhaustiveBox :: Integer
        maxExhaustiveBox = 4096
        maxProbeSteps :: Int
        maxProbeSteps = 2048
        domainOf p =
            case M.lookup p bounds of
              Just (Itv mLo mHi) ->
                  let lo = max 0 (maybe 0 id mLo)
                  in  case mHi of
                        Just hi | hi >= lo -> (lo, Just hi)
                        _                  -> (lo, Nothing)
              Nothing -> (0, Nothing)
        doms = map (\p -> (p, domainOf p)) params
        allFinite = all (maybe False (const True) . snd . snd) doms
        boxSize =
            if allFinite
            then L.foldl' (\acc (_, (lo, mHi)) ->
                             case mHi of
                               Just hi -> min (maxExhaustiveBox + 1) (acc * max 0 (hi - lo + 1))
                               Nothing -> maxExhaustiveBox + 1)
                          1 doms
            else maxExhaustiveBox + 1
        isExhaustive = allFinite && boxSize <= maxExhaustiveBox
        valsFor (lo, Just hi) | isExhaustive =
            if lo == 0 && hi >= 1 then 1 : 0 : [2 .. hi] else [lo .. hi]
        valsFor (lo, mHi) =
            let hi = maybe (maxSymSizeBound - 1) id mHi
                smallHi = min hi (lo + 16)
                base = if lo == 0 && smallHi >= 1
                       then 1 : 0 : [2 .. smallHi]
                       else [lo .. smallHi]
                pows = [ x | k <- [5..63 :: Int]
                           , let x = (1 :: Integer) `shiftL` k
                           , x > smallHi && x <= hi ]
                tailVals = case reverse pows of
                             (x:_) | x == hi -> []
                             _               -> [ hi | hi > smallHi ]
            in  base ++ pows ++ tailVals
        -- Given a verified witness from the non-exhaustive probe, binary-search
        -- each parameter downward toward its interval lower bound to recover a
        -- minimal admissible value (e.g. w = 257 for w*w - 66048 >= 1).
        minimizeWitness sol0 = L.foldl' minOne sol0 doms
          where
            minOne env (p, (lo, _)) =
                let cur = M.findWithDefault lo p env
                    bsearch l h
                      | l >= h = M.insert p h env
                      | otherwise =
                          let mid = l + (h - l) `div` 2
                          in  if checkAll (M.insert p mid env)
                              then bsearch l mid
                              else bsearch (mid + 1) h
                in  if cur <= lo
                    then env
                    else if lo == 0 && cur > 1 && checkAll (M.insert p 1 env)
                         then M.insert p 1 env
                         else if checkAll (M.insert p lo env)
                              then M.insert p lo env
                              else bsearch (lo + 1) cur
        search :: Int -> M.Map Id Integer -> [(Id, (Integer, Maybe Integer))]
               -> (Maybe (M.Map Id Integer), Int)
        search budget acc [] =
            if checkAll acc then (Just acc, budget - 1) else (Nothing, budget - 1)
        search budget acc ((p, dom):rest) =
            goVals budget (valsFor dom)
          where
            goVals b _ | b <= 0 = (Nothing, 0)
            goVals b [] = (Nothing, b)
            goVals b (v:vs) =
                case search b (M.insert p v acc) rest of
                  (Just sol, b') -> (Just sol, b')
                  (Nothing,  b') -> goVals b' vs
    in  if isExhaustive
        then case search (fromInteger boxSize + 1) M.empty doms of
               (Just sol, _) -> SatWitness sol
               (Nothing,  _) -> UnsatProven reqs
        else case search maxProbeSteps M.empty doms of
               (Just sol, _) -> SatWitness (minimizeWitness sol)
               (Nothing,  _) -> SatUnknown

-- ==============================
-- Lower bound helpers

sizeLowerBound :: SizeDomain -> ASize -> Integer
sizeLowerBound sd s =
    case evalItv sd s of
      Itv (Just lo) _ -> max 0 lo
      _               -> 0

reqLowerBound :: ReqDomain -> ASize -> Integer
reqLowerBound (ReqDomain sd) = sizeLowerBound sd

reqMayBeZero :: ReqDomain -> ASize -> Bool
reqMayBeZero (ReqDomain sd) s =
    decideCmp sd CmpLE (SizeConst 1) (sizeMax s (negate s)) /= Just True &&
    case evalItv sd s of
      Itv mLo mHi -> maybe True (<= 0) mLo && maybe True (>= 0) mHi

-- ==============================
-- Instantiation-time requirement checking and propagation

data ReqViolation = ReqViolation {
    rv_req    :: !SizeReq,
    rv_detail :: !(Either SizeEvalError (Integer, Integer))
} deriving (Eq, Show)

formatSizeEvalError :: SizeEvalError -> String
formatSizeEvalError (SizeEvalUnbound v) =
    "Size parameter `" ++ getIdBaseString v ++ "' was not bound."
formatSizeEvalError (SizeEvalDivByZero s) =
    "Division by zero while evaluating " ++ ppString s ++ "."
formatSizeEvalError (SizeEvalLogNonPos s v) =
    "Non-positive operand (" ++ itos v ++ ") to TLog in " ++ ppString s ++ "."
formatSizeEvalError (SizeEvalNegExp s v) =
    "Negative exponent (" ++ itos v ++ ") to TExp in " ++ ppString s ++ "."
formatSizeEvalError (SizeEvalHugeExp s v) =
    "Exponent (" ++ itos v ++ ") too large in " ++ ppString s ++ "."

formatReqViolationDetail :: ReqViolation -> String
formatReqViolationDetail (ReqViolation req detail) =
    case detail of
      Right (vl, vr) ->
          case isNonZeroReq req of
            Just expr | vl == 0 ->
                "Evaluated " ++ ppString expr ++ " = 0, which must be non-zero."
            _ ->
                case (sr_lhs req, sr_rhs req) of
                  (SizeConst _, rhs) ->
                      "Evaluated " ++ ppString rhs ++ " = " ++ itos vr ++
                      ", which exceeds " ++ itos vl ++ "."
                  (lhs, SizeConst _) ->
                      "Evaluated " ++ ppString lhs ++ " = " ++ itos vl ++
                      ", which is less than " ++ itos vr ++ "."
                  (lhs, rhs) ->
                      "Evaluated " ++ ppString lhs ++ " = " ++ itos vl ++
                      ", which is less than " ++ ppString rhs ++ " = " ++ itos vr ++ "."
      Left err -> formatSizeEvalError err

-- Check a child module's SizeReqs against concrete parameter values.
checkSizeReqsConcrete :: M.Map Id Integer -> [SizeReq] -> [ReqViolation]
checkSizeReqsConcrete env = concatMap checkOne
  where
    checkOne req =
        case (evalSizeConcrete env (sr_lhs req), evalSizeConcrete env (sr_rhs req)) of
          (Left err, _) -> [ReqViolation req (Left err)]
          (_, Left err) -> [ReqViolation req (Left err)]
          (Right vl, Right vr)
            | vl < vr   -> [ReqViolation req (Right (vl, vr))]
            | otherwise -> []

-- Variant keyed by parameter base name (for VModInfo SizeParam VName lookups).
checkSizeReqsConcreteByName :: M.Map String Integer -> [SizeReq] -> [ReqViolation]
checkSizeReqsConcreteByName nameEnv reqs =
    let vars = S.unions [ S.union (freeSizeVars (sr_lhs r)) (freeSizeVars (sr_rhs r))
                        | r <- reqs ]
        idEnv = M.fromList (mapMaybe (\v -> fmap (\n -> (v, n))
                                                 (M.lookup (getIdBaseString v) nameEnv))
                                     (S.toList vars))
    in  checkSizeReqsConcrete idEnv reqs

-- Propagate a child module's SizeReqs into a polymorphic parent's SizeDomain,
-- substituting the parent's symbolic size arguments and preserving the leaf
-- requirement's source position when available.
propagateSizeReqsByName :: Position
                        -> String
                        -> M.Map String ASize
                        -> [SizeReq]
                        -> SizeDomain
                        -> Either SizeReq SizeDomain
propagateSizeReqsByName instPos childName nameSubst reqs sd0 =
    let vars = S.unions [ S.union (freeSizeVars (sr_lhs r)) (freeSizeVars (sr_rhs r))
                        | r <- reqs ]
        idSubst = M.fromList (mapMaybe (\v -> fmap (\s -> (v, s))
                                                   (M.lookup (getIdBaseString v) nameSubst))
                                       (S.toList vars))
        step (Left err) _ = Left err
        step (Right sd) req =
            let origPos = if sr_pos req /= noPosition then sr_pos req else instPos
                lhs' = substSizeExpr idSubst (sr_lhs req)
                rhs' = substSizeExpr idSubst (sr_rhs req)
                req' = SizeReq {
                           sr_lhs    = lhs',
                           sr_rhs    = rhs',
                           sr_pos    = origPos,
                           sr_reason = SRChildReq childName (sr_reason req)
                       }
                opReqs = [ r { sr_reason = SRChildReq childName (sr_reason r) }
                         | r <- aSizeOpReqs origPos lhs' ++ aSizeOpReqs origPos rhs' ]
                addOne (Left e)  _ = Left e
                addOne (Right s) r = recordReq r s
            in  L.foldl' addOne (Right sd) (opReqs ++ [req'])
    in  L.foldl' step (Right sd0) reqs

-- Distribute products over sums and differences up to a bounded depth so
-- affine expressions such as `2*(i + 1) - (2*i + 2)` or `(i + off)*w - i*w`
-- cancel cleanly in LinForm.
expandMul :: ASize -> ASize
expandMul = expandSizeMul

mulFactors :: ASize -> [ASize]
mulFactors (SizeMul a b) = mulFactors a ++ mulFactors b
mulFactors s             = [s]

rebuildMul :: [ASize] -> ASize
rebuildMul []     = SizeConst 1
rebuildMul (x:xs) = L.foldl' (\a b -> normSizeExpr (SizeMul a b)) x xs

removeOneFactor :: ASize -> [ASize] -> Maybe [ASize]
removeOneFactor _ [] = Nothing
removeOneFactor f (x:xs)
    | x == f    = Just xs
    | otherwise = (x :) <$> removeOneFactor f xs

-- Factor out a common non-unit multiplicative factor `(f, q)` such that
-- `s == f * q` (concrete GCD > 1 or a common symbolic multiplicative factor
-- when the constant term is 0).
factorCommonFactor :: ASize -> Maybe (ASize, ASize)
factorCommonFactor s0 =
    let s  = expandMul s0
        lf = toSizeLin s
        c  = constPartLF lf
        ts = termsLF lf
    in  case ts of
          [] -> Nothing
          _ ->
            let g = L.foldl' gcd (abs c) [ abs k | (_, k) <- ts ]
            in  if g > 1
                  then
                    let qTerms = [ SizeMul (SizeConst (k `div` g)) a | (a, k) <- ts ]
                        q0     = SizeConst (c `div` g)
                        q      = normSizeExpr (L.foldl' SizeAdd q0 qTerms)
                    in  Just (SizeConst g, q)
                  else if c == 0
                  then
                    let factorLists = map (mulFactors . fst) ts
                        commonSet =
                            case factorLists of
                              []     -> S.empty
                              (f:fs) -> L.foldl' S.intersection (S.fromList f) (map S.fromList fs)
                        cands = [ f | f <- S.toList commonSet, not (isConcreteSize f) ]
                        trySym [] = Nothing
                        trySym (f:fs) =
                            case mapM (\(a, k) -> (\remFs -> (rebuildMul remFs, k)) <$> removeOneFactor f (mulFactors a)) ts of
                              Just qTerms ->
                                  let q = normSizeExpr (L.foldl' (\acc (a, k) -> SizeAdd acc (SizeMul (SizeConst k) a)) (SizeConst 0) qTerms)
                                  in  Just (f, q)
                              Nothing -> trySym fs
                    in  trySym cands
                  else Nothing

-- Sound universal min/max projection over bounded index variables
-- (e.g. `0 <= v <= n - 1`). Tracks whether each projected bound is exact
-- (equivalent to the universal quantifier) or a conservative over-approximation.
data ProjBounds = ProjBounds {
    pb_lo       :: !ASize,
    pb_hi       :: !ASize,
    pb_lo_exact :: !Bool,
    pb_hi_exact :: !Bool,
    pb_vars     :: !(S.Set Id)
} deriving (Eq, Show)

data ProjReqResult
    = ProjExact !SizeReq
    | ProjApprox !SizeReq
    | ProjUnprojectable
    deriving (Eq, Show)

projectBoundedSize :: SizeDomain
                   -> M.Map Id (ASize, ASize)
                   -> ASize
                   -> Maybe (ASize, ASize)
projectBoundedSize sd bmap expr =
    fmap (\pb -> (pb_lo pb, pb_hi pb)) (projectBoundedSizeEx sd bmap expr)

projectBoundedSizeEx :: SizeDomain
                     -> M.Map Id (ASize, ASize)
                     -> ASize
                     -> Maybe ProjBounds
projectBoundedSizeEx sd bmap expr
    | M.null bmap || S.disjoint (freeSizeVars expr) bkeys =
        Just (ProjBounds expr expr True True S.empty)
    | otherwise = projectLin S.empty expr
  where
    bkeys = M.keysSet bmap
    isNonNegExpr s = case evalItv sd s of { Itv (Just lo) _ -> lo >= 0; _ -> False }
    isPosExpr s    = case evalItv sd s of { Itv (Just lo) _ -> lo >= 1; _ -> False }
    isNonPosExpr s = case evalItv sd s of { Itv _ (Just hi) -> hi <= 0; _ -> False }
    isNegExpr s    = case evalItv sd s of { Itv _ (Just hi) -> hi <= -1; _ -> False }

    sdMax x y
      | decideCmp sd CmpLE x y == Just True = y
      | decideCmp sd CmpLE y x == Just True = x
      | otherwise = sizeMax x y
    sdMin x y
      | decideCmp sd CmpLE x y == Just True = x
      | decideCmp sd CmpLE y x == Just True = y
      | otherwise = sizeMin x y

    isUnitStepExpr x =
        case termsLF (toSizeLin x) of
          [(SizeVar v, k)] -> abs k == 1 && M.member v bmap
          _                -> False

    -- Combine two additive ProjBounds, preserving exactness only when their
    -- bounded variable dependencies are disjoint.
    addPB (ProjBounds l1 h1 le1 he1 v1) (ProjBounds l2 h2 le2 he2 v2) =
        let indep = S.disjoint v1 v2
        in  ProjBounds (normSizeExpr (l1 + l2))
                       (normSizeExpr (h1 + h2))
                       (indep && le1 && le2)
                       (indep && he1 && he2)
                       (S.union v1 v2)

    scalePB k (ProjBounds lo hi loEx hiEx vs)
        | k >= 0    = ProjBounds (normSizeExpr (SizeConst k * lo))
                                 (normSizeExpr (SizeConst k * hi))
                                 loEx hiEx vs
        | otherwise = ProjBounds (normSizeExpr (SizeConst k * hi))
                                 (normSizeExpr (SizeConst k * lo))
                                 hiEx loEx vs

    -- Exact projection for a univariate quadratic `a*v^2 + b*v` (a > 0) over
    -- a bounded variable `v` in `[lo, hi]`.
    projectPosQuad a b (ProjBounds lo hi loEx hiEx vs) =
        let evalQ x = normSizeExpr (SizeConst a * x * x + SizeConst b * x)
            evalQI x = a * x * x + b * x
            hiVal = sdMax (evalQ lo) (evalQ hi)
            hiEx' = loEx && hiEx
            -- Nearest integers to the continuous vertex -b / (2*a).
            vFl = (-b) `div` (2 * a)
            vCe = (-b + 2 * a - 1) `div` (2 * a)
            globalMin = min (evalQI vFl) (evalQI vCe)
            vOpt = if evalQI vFl <= evalQI vCe then vFl else vCe
            (loVal, loEx')
              | decideCmp sd CmpLE (SizeConst vCe) lo == Just True =
                  (evalQ lo, loEx)
              | decideCmp sd CmpLE hi (SizeConst vFl) == Just True =
                  (evalQ hi, hiEx)
              | lo == SizeConst vOpt && loEx =
                  -- For every non-empty interval [lo, hi], vOpt == lo lies in
                  -- [lo, hi] and attains the global integer minimum.
                  (SizeConst globalMin, True)
              | hi == SizeConst vOpt && hiEx =
                  (SizeConst globalMin, True)
              | decideCmp sd CmpLE lo (SizeConst vOpt) == Just True &&
                decideCmp sd CmpLE (SizeConst vOpt) hi == Just True =
                  (SizeConst globalMin, True)
              | otherwise =
                  (SizeConst globalMin, False)
        in  ProjBounds loVal hiVal loEx' hiEx' vs

    projectLin vis s = do
        let lf = toSizeLin s
            c0 = SizeConst (constPartLF lf)
            ts = termsLF lf
            -- Detect univariate quadratic terms `a * (v * v) + b * v` for a
            -- bounded variable `v` that does not occur in any other term.
            quadVars = [ (v, a) | (SizeMul (SizeVar v) (SizeVar v'), a) <- ts
                                , v == v', M.member v bmap ]
            pickQuad [] accTs = ([], accTs)
            pickQuad ((v, a):rest) accTs =
                let isSq (SizeMul (SizeVar u) (SizeVar u'), _) = u == v && u' == v
                    isSq _ = False
                    isLin (SizeVar u, _) = u == v
                    isLin _ = False
                    others = filter (\t -> not (isSq t) && not (isLin t)) accTs
                    bCoeff = sum [ k | t@(_, k) <- accTs, isLin t ]
                in  if all (\(atom, _) -> S.notMember v (freeSizeVars atom)) others
                      then let (qs, remTs) = pickQuad rest others
                           in  ((v, a, bCoeff) : qs, remTs)
                      else pickQuad rest accTs
            (quads, linTs) = pickQuad quadVars ts
        acc0 <- foldM stepQuad (ProjBounds c0 c0 True True S.empty) quads
        foldM stepTerm acc0 linTs
      where
        stepQuad acc (v, a, b) = do
            pbV <- projectAtom vis (SizeVar v)
            let pbQ = if a > 0
                        then projectPosQuad a b pbV
                        else scalePB (-1) (projectPosQuad (-a) (-b) pbV)
            Just (addPB acc pbQ)

        stepTerm acc (atom, k) = do
            pbA <- projectAtom vis atom
            Just (addPB acc (scalePB k pbA))

    projectAtom _ (SizeConst c) = Just (ProjBounds (SizeConst c) (SizeConst c) True True S.empty)
    projectAtom vis (SizeVar v) =
        case M.lookup v bmap of
          Nothing -> Just (ProjBounds (SizeVar v) (SizeVar v) True True S.empty)
          Just (lo, hi)
            | S.member v vis -> Nothing  -- cyclic bounded-var dependency
            | otherwise -> do
                let vis' = S.insert v vis
                pbLo <- projectLin vis' lo
                pbHi <- projectLin vis' hi
                Just (ProjBounds (pb_lo pbLo)
                                 (pb_hi pbHi)
                                 (pb_lo_exact pbLo)
                                 (pb_hi_exact pbHi)
                                 (S.insert v (S.union (pb_vars pbLo) (pb_vars pbHi))))
    projectAtom vis (SizeMul a b) = do
        pbA <- projectLin vis a
        pbB <- projectLin vis b
        let aLo = pb_lo pbA
            aHi = pb_hi pbA
            bLo = pb_lo pbB
            bHi = pb_hi pbB
            vs  = S.union (pb_vars pbA) (pb_vars pbB)
            indep = S.disjoint (pb_vars pbA) (pb_vars pbB)
        if S.null (pb_vars pbA)
          then if isNonNegExpr aLo
                 then Just (ProjBounds (normSizeExpr (aLo * bLo)) (normSizeExpr (aLo * bHi))
                                       (pb_lo_exact pbB) (pb_hi_exact pbB) vs)
                 else if isNonPosExpr aHi
                 then Just (ProjBounds (normSizeExpr (aLo * bHi)) (normSizeExpr (aLo * bLo))
                                       (pb_hi_exact pbB) (pb_lo_exact pbB) vs)
                 else let p1 = normSizeExpr (aLo * bLo)
                          p2 = normSizeExpr (aLo * bHi)
                          ex = pb_lo_exact pbB && pb_hi_exact pbB
                      in  Just (ProjBounds (sdMin p1 p2) (sdMax p1 p2) ex ex vs)
        else if S.null (pb_vars pbB)
          then if isNonNegExpr bLo
                 then Just (ProjBounds (normSizeExpr (aLo * bLo)) (normSizeExpr (aHi * bLo))
                                       (pb_lo_exact pbA) (pb_hi_exact pbA) vs)
                 else if isNonPosExpr bHi
                 then Just (ProjBounds (normSizeExpr (aHi * bLo)) (normSizeExpr (aLo * bLo))
                                       (pb_hi_exact pbA) (pb_lo_exact pbA) vs)
                 else let p1 = normSizeExpr (aLo * bLo)
                          p2 = normSizeExpr (aHi * bLo)
                          ex = pb_lo_exact pbA && pb_hi_exact pbA
                      in  Just (ProjBounds (sdMin p1 p2) (sdMax p1 p2) ex ex vs)
        else if isNonNegExpr aLo && isNonNegExpr bLo
          then Just (ProjBounds (normSizeExpr (aLo * bLo)) (normSizeExpr (aHi * bHi))
                                (indep && pb_lo_exact pbA && pb_lo_exact pbB)
                                (indep && pb_hi_exact pbA && pb_hi_exact pbB) vs)
          else let corners = [ normSizeExpr (x * y) | x <- [aLo, aHi], y <- [bLo, bHi] ]
               in  case corners of
                     (c:cs) -> Just (ProjBounds (L.foldl' sdMin c cs) (L.foldl' sdMax c cs)
                                                False False vs)
                     []     -> Nothing
    projectAtom vis (SizeMax a b)
        | normSizeExpr (a + b) == SizeConst 0 = do
            -- abs(a) = max(a, -a): upper bound is exact max(-aLo, aHi); lower
            -- bound is at least 0 (exact when a has constant sign).
            pbA <- projectLin vis a
            let aLo = pb_lo pbA
                aHi = pb_hi pbA
                hi' = sdMax (negate aLo) aHi
                hiEx' = pb_lo_exact pbA && pb_hi_exact pbA
            if isNonNegExpr aLo
              then Just (ProjBounds aLo aHi (pb_lo_exact pbA) (pb_hi_exact pbA) (pb_vars pbA))
              else if isNonPosExpr aHi
              then Just (ProjBounds (negate aHi) (negate aLo) (pb_hi_exact pbA) (pb_lo_exact pbA) (pb_vars pbA))
              else Just (ProjBounds (SizeConst 0) hi' False hiEx' (pb_vars pbA))
        | otherwise = do
            pbA <- projectLin vis a
            pbB <- projectLin vis b
            let vs = S.union (pb_vars pbA) (pb_vars pbB)
                indep = S.disjoint (pb_vars pbA) (pb_vars pbB)
                -- max commutes with universal max even across correlated vars.
                hiEx = pb_hi_exact pbA && pb_hi_exact pbB
                loEx = indep && pb_lo_exact pbA && pb_lo_exact pbB
            Just (ProjBounds (sdMax (pb_lo pbA) (pb_lo pbB))
                             (sdMax (pb_hi pbA) (pb_hi pbB))
                             loEx hiEx vs)
    projectAtom vis (SizeMin a b) = do
        pbA <- projectLin vis a
        pbB <- projectLin vis b
        let vs = S.union (pb_vars pbA) (pb_vars pbB)
            indep = S.disjoint (pb_vars pbA) (pb_vars pbB)
            -- min commutes with universal min even across correlated vars.
            loEx = pb_lo_exact pbA && pb_lo_exact pbB
            hiEx = indep && pb_hi_exact pbA && pb_hi_exact pbB
        Just (ProjBounds (sdMin (pb_lo pbA) (pb_lo pbB))
                         (sdMin (pb_hi pbA) (pb_hi pbB))
                         loEx hiEx vs)
    projectAtom vis (SizeDiv a b) = do
        pbA <- projectLin vis a
        pbB <- projectLin vis b
        let vs = S.union (pb_vars pbA) (pb_vars pbB)
            indep = S.disjoint (pb_vars pbA) (pb_vars pbB)
        if isNonNegExpr (pb_lo pbA) && isPosExpr (pb_lo pbB)
          then Just (ProjBounds (sizeDiv (pb_lo pbA) (pb_hi pbB))
                                (sizeDiv (pb_hi pbA) (pb_lo pbB))
                                (indep && pb_lo_exact pbA && pb_hi_exact pbB)
                                (indep && pb_hi_exact pbA && pb_lo_exact pbB) vs)
          else Nothing
    projectAtom vis (SizeLog2 a) = do
        pbA <- projectLin vis a
        if isPosExpr (pb_lo pbA)
          then Just (ProjBounds (sizeLog2 (pb_lo pbA)) (sizeLog2 (pb_hi pbA))
                                (pb_lo_exact pbA) (pb_hi_exact pbA) (pb_vars pbA))
          else Nothing
    projectAtom vis (SizeExp2 a) = do
        pbA <- projectLin vis a
        if isNonNegExpr (pb_lo pbA)
          then Just (ProjBounds (sizeExp2 (pb_lo pbA)) (sizeExp2 (pb_hi pbA))
                                (pb_lo_exact pbA) (pb_hi_exact pbA) (pb_vars pbA))
          else Nothing
    projectAtom vis (SizeIDiv kind a b) = do
        pbA <- projectLin vis a
        pbB <- projectLin vis b
        let aLo = pb_lo pbA
            aHi = pb_hi pbA
            bLo = pb_lo pbB
            bHi = pb_hi pbB
            vs  = S.union (pb_vars pbA) (pb_vars pbB)
            indep  = S.disjoint (pb_vars pbA) (pb_vars pbB)
            bFixed = S.null (pb_vars pbB) && bLo == bHi
        if isPosExpr bLo
          then case kind of
                 IDiv ->
                   if bFixed
                     then Just (ProjBounds (sizeIDiv IDiv aLo bLo) (divHiBound IDiv aHi bLo)
                                           (pb_lo_exact pbA) (pb_hi_exact pbA) vs)
                   else if isNonNegExpr aLo
                     then Just (ProjBounds (sizeIDiv IDiv aLo bHi) (divHiBound IDiv aHi bLo)
                                           (indep && pb_lo_exact pbA && pb_hi_exact pbB)
                                           (indep && pb_hi_exact pbA && pb_lo_exact pbB) vs)
                   else Just (ProjBounds (sdMin (sizeIDiv IDiv aLo bLo) (sizeIDiv IDiv aLo bHi))
                                         (sdMax (divHiBound IDiv aHi bLo) (divHiBound IDiv aHi bHi))
                                         False False vs)
                 IQuot ->
                   if bFixed
                     then Just (ProjBounds (sizeIDiv IQuot aLo bLo) (divHiBound IQuot aHi bLo)
                                           (pb_lo_exact pbA) (pb_hi_exact pbA) vs)
                   else if isNonNegExpr aLo
                     then Just (ProjBounds (sizeIDiv IQuot aLo bHi) (divHiBound IQuot aHi bLo)
                                           (indep && pb_lo_exact pbA && pb_hi_exact pbB)
                                           (indep && pb_hi_exact pbA && pb_lo_exact pbB) vs)
                   else Just (ProjBounds (sdMin (sizeIDiv IQuot aLo bLo) (sizeIDiv IQuot aLo bHi))
                                         (sdMax (divHiBound IQuot aHi bLo) (divHiBound IQuot aHi bHi))
                                         False False vs)
                 IMod ->
                   if isNonNegExpr aLo
                     then if decideCmp sd CmpLT aHi bLo == Just True
                            then Just (ProjBounds aLo aHi (pb_lo_exact pbA) (pb_hi_exact pbA) vs)
                            else let hi'  = sdMin (normSizeExpr (bHi - SizeConst 1)) aHi
                                     unit = bFixed && aLo == SizeConst 0 && isUnitStepExpr a
                                     loEx = unit && pb_lo_exact pbA
                                     hiEx = unit && pb_lo_exact pbA && pb_hi_exact pbA
                                 in  Just (ProjBounds (SizeConst 0) hi' loEx hiEx vs)
                     else Just (ProjBounds (SizeConst 0) (normSizeExpr (bHi - SizeConst 1))
                                           False False vs)
                 IRem ->
                   if isNonNegExpr aLo
                     then if decideCmp sd CmpLT aHi bLo == Just True
                            then Just (ProjBounds aLo aHi (pb_lo_exact pbA) (pb_hi_exact pbA) vs)
                            else let hi'  = sdMin (normSizeExpr (bHi - SizeConst 1)) aHi
                                     unit = bFixed && aLo == SizeConst 0 && isUnitStepExpr a
                                     loEx = unit && pb_lo_exact pbA
                                     hiEx = unit && pb_lo_exact pbA && pb_hi_exact pbA
                                 in  Just (ProjBounds (SizeConst 0) hi' loEx hiEx vs)
                     else let lo' = sdMax (normSizeExpr (SizeConst 1 - bHi)) (sdMin (SizeConst 0) aLo)
                              hi' = sdMin (normSizeExpr (bHi - SizeConst 1)) (sdMax (SizeConst 0) aHi)
                          in  Just (ProjBounds lo' hi' False False vs)
        else if isNegExpr bHi
          then case kind of
                 IDiv ->
                   if bFixed
                     then Just (ProjBounds (sizeIDiv IDiv aHi bLo) (sizeIDiv IDiv aLo bLo)
                                           (pb_hi_exact pbA) (pb_lo_exact pbA) vs)
                     else let cs = [ sizeIDiv IDiv x y | x <- [aLo, aHi], y <- [bLo, bHi] ]
                          in  case cs of
                                (c:rest) -> Just (ProjBounds (L.foldl' sdMin c rest)
                                                             (L.foldl' sdMax c rest)
                                                             False False vs)
                                []       -> Nothing
                 IQuot ->
                   if bFixed
                     then Just (ProjBounds (sizeIDiv IQuot aHi bLo) (sizeIDiv IQuot aLo bLo)
                                           (pb_hi_exact pbA) (pb_lo_exact pbA) vs)
                     else let cs = [ sizeIDiv IQuot x y | x <- [aLo, aHi], y <- [bLo, bHi] ]
                          in  case cs of
                                (c:rest) -> Just (ProjBounds (L.foldl' sdMin c rest)
                                                             (L.foldl' sdMax c rest)
                                                             False False vs)
                                []       -> Nothing
                 IMod ->
                   Just (ProjBounds (normSizeExpr (bLo + SizeConst 1)) (SizeConst 0) False False vs)
                 IRem ->
                   let lo' = sdMax (normSizeExpr (bLo + SizeConst 1)) (sdMin (SizeConst 0) aLo)
                       hi' = sdMin (normSizeExpr (negate bLo - SizeConst 1)) (sdMax (SizeConst 0) aHi)
                   in  Just (ProjBounds lo' hi' False False vs)
        else Nothing
      where
        -- Exact simplification: if aHi + 1 == q * b with b >= 1, then
        -- floor(aHi / b) = q - 1 (crucial for Vector.concat indexing); for
        -- truncated IQuot, require aHi >= 0.
        divHiBound k aH bL =
            case (k, normSizeExpr (aH + SizeConst 1)) of
              (IDiv, SizeMul x y) | x == bL -> normSizeExpr (y - SizeConst 1)
                                  | y == bL -> normSizeExpr (x - SizeConst 1)
              (IQuot, SizeMul x y) | isNonNegExpr aH && x == bL -> normSizeExpr (y - SizeConst 1)
                                   | isNonNegExpr aH && y == bL -> normSizeExpr (x - SizeConst 1)
              _ -> sizeIDiv k aH bL
    projectAtom vis s = projectLin vis s

-- Sound integer divisor known to divide every admissible valuation of an ASize.
atomKnownDivisor :: SizeDomain -> M.Map Id (ASize, ASize) -> Int -> ASize -> Integer
atomKnownDivisor sd bmap depth = go
  where
    go (SizeConst n) = abs n
    go (SizeMul a b) = go a * go b
    go (SizeAdd a b) = gcd (go a) (go b)
    go (SizeSub a b) = gcd (go a) (go b)
    go (SizeExp2 e)
      | depth > 0
      , decideCmpBoundedDepth (depth - 1) sd bmap CmpLE (SizeConst 1) e == Just True = 2
    go _ = 1

-- Prove `diff == 0` impossible via modular congruence (concrete GCD or
-- symbolic stride `m * q + r == 0` with `0 < |r| < m`).
modularEqImpossible :: SizeDomain -> M.Map Id (ASize, ASize) -> Int -> ASize -> Bool
modularEqImpossible sd bmap depth diff =
    let lf = toSizeLin diff
        c  = constPartLF lf
        ts = termsLF lf
        g  = L.foldl' gcd 0 [ abs k * atomKnownDivisor sd bmap depth a | (a, k) <- ts ]
        concreteContra = g > 1 && (c `mod` g /= 0)
        symContra
          | depth <= 0 = False
          | otherwise =
              let strides = S.toList $ S.fromList
                              [ f | (a, _) <- ts
                                  , f <- mulFactors a
                                  , not (isConcreteSize f) ]
                  checkStride m =
                      let remTerms = [ SizeMul (SizeConst k) a
                                     | (a, k) <- ts
                                     , isNothing (removeOneFactor m (mulFactors a)) ]
                          r = normSizeExpr (L.foldl' SizeAdd (SizeConst c) remTerms)
                          hasMult = length remTerms < length ts
                          sub = decideCmpBoundedDepth (depth - 1) sd bmap
                      in  hasMult &&
                          r /= SizeConst 0 &&
                          sub CmpLT (SizeConst 0) m == Just True &&
                          ((sub CmpLT (SizeConst 0) r == Just True && sub CmpLT r m == Just True) ||
                           (sub CmpLT (negate m) r == Just True && sub CmpLT r (SizeConst 0) == Just True) ||
                           (sub CmpLT (negate m) r == Just True && sub CmpLT r m == Just True &&
                            sub CmpEQ r (SizeConst 0) == Just False))
              in  any checkStride strides
    in  concreteContra || symContra
  where
    isNothing Nothing  = True
    isNothing (Just _) = False

-- Decide a comparison `s1 <op> s2` universally over bounded index variables
-- in `bmap` (e.g. `0 <= i <= n - 1`), combining LinForm cancellation, affine
-- injectivity (common-factor division), modular parity/congruence, interval
-- projection, and SizeDomain proviso facts.
decideCmpBounded :: SizeDomain
                 -> M.Map Id (ASize, ASize)
                 -> CmpOp
                 -> ASize
                 -> ASize
                 -> Maybe Bool
decideCmpBounded sd bmap = decideCmpBoundedDepth (3 :: Int) sd bmap

decideCmpBoundedDepth :: Int
                      -> SizeDomain
                      -> M.Map Id (ASize, ASize)
                      -> CmpOp
                      -> ASize
                      -> ASize
                      -> Maybe Bool
decideCmpBoundedDepth depth sd bmap op s1 s2 =
    let diff = expandMul (normSizeExpr (SizeSub s1 s2))
        bkeys = M.keysSet bmap
        hasBounded = not (M.null bmap) && not (S.disjoint (freeSizeVars diff) bkeys)
    in  if diff == SizeConst 0
        then Just (op /= CmpLT)
        else if op == CmpEQ && modularEqImpossible sd bmap depth diff
        then Just False
        else
            let factored =
                  case if depth > 0 then factorCommonFactor diff else Nothing of
                    Just (f, q)
                      | decideCmpBoundedDepth (depth - 1) sd bmap CmpLT (SizeConst 0) f == Just True ->
                          decideCmpBoundedDepth (depth - 1) sd bmap op q (SizeConst 0)
                      | decideCmpBoundedDepth (depth - 1) sd bmap CmpLT f (SizeConst 0) == Just True ->
                          decideCmpBoundedDepth (depth - 1) sd bmap op (SizeConst 0) q
                      | op == CmpEQ && decideCmpBoundedDepth (depth - 1) sd bmap CmpEQ f (SizeConst 0) == Just False ->
                          decideCmpBoundedDepth (depth - 1) sd bmap CmpEQ q (SizeConst 0)
                    _ -> Nothing
            in  case factored of
                  Just r -> Just r
                  Nothing ->
                    case decideCmp sd op diff (SizeConst 0) of
                      Just r -> Just r
                      Nothing
                        | not hasBounded -> decideCmp sd op s1 s2
                        | otherwise ->
                          case projectBoundedSize sd bmap diff of
                            Nothing -> Nothing
                            Just (dLo, dHi)
                              | decideCmp sd CmpLT dHi dLo == Just True -> Nothing
                              | otherwise ->
                                  case op of
                                    CmpEQ
                                      | dLo == SizeConst 0 && dHi == SizeConst 0 -> Just True
                                      | decideCmp sd CmpLE (SizeConst 1) dLo == Just True -> Just False
                                      | decideCmp sd CmpLE dHi (SizeConst (-1)) == Just True -> Just False
                                      | otherwise -> Nothing
                                    CmpLE
                                      | decideCmp sd CmpLE dHi (SizeConst 0) == Just True -> Just True
                                      | decideCmp sd CmpLE (SizeConst 1) dLo == Just True -> Just False
                                      | otherwise -> Nothing
                                    CmpLT
                                      | decideCmp sd CmpLE dHi (SizeConst (-1)) == Just True -> Just True
                                      | decideCmp sd CmpLE (SizeConst 0) dLo == Just True -> Just False
                                      | otherwise -> Nothing

-- Universally project a SizeReq (lhs >= rhs) over bounded index variables so
-- recorded module contracts contain only module size parameters.
projectBoundedReq :: SizeDomain
                  -> M.Map Id (ASize, ASize)
                  -> SizeReq
                  -> Maybe SizeReq
projectBoundedReq sd bmap req =
    case projectBoundedReqEx sd bmap req of
      ProjExact r  -> Just r
      ProjApprox r -> Just r
      ProjUnprojectable -> Nothing

projectBoundedReqEx :: SizeDomain
                    -> M.Map Id (ASize, ASize)
                    -> SizeReq
                    -> ProjReqResult
projectBoundedReqEx sd bmap req
    | M.null bmap = ProjExact req
    | S.disjoint (S.union (freeSizeVars l) (freeSizeVars r)) bkeys = ProjExact req
    | S.disjoint (freeSizeVars l) bkeys =
        case projectBoundedSizeEx sd bmap r of
          Nothing -> ProjUnprojectable
          Just pb ->
            let req' = req { sr_rhs = normSizeExpr (pb_hi pb) }
            in  if pb_hi_exact pb then ProjExact req' else ProjApprox req'
    | S.disjoint (freeSizeVars r) bkeys =
        case projectBoundedSizeEx sd bmap l of
          Nothing -> ProjUnprojectable
          Just pb ->
            let req' = req { sr_lhs = normSizeExpr (pb_lo pb) }
            in  if pb_lo_exact pb then ProjExact req' else ProjApprox req'
    | otherwise =
        case projectBoundedSizeEx sd bmap (normSizeExpr (SizeSub l r)) of
          Nothing -> ProjUnprojectable
          Just pb ->
            let req' = req { sr_lhs = normSizeExpr (pb_lo pb), sr_rhs = SizeConst 0 }
            in  if pb_lo_exact pb then ProjExact req' else ProjApprox req'
  where
    l = sr_lhs req
    r = sr_rhs req
    bkeys = M.keysSet bmap
