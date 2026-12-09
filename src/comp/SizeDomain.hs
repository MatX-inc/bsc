{-# LANGUAGE CPP #-}
{-# LANGUAGE PatternGuards #-}
-- Symbolic size/integer expressions, sound interval arithmetic, proviso
-- domains, and numeric requirement contracts for size-parameterized synthesis.
--
-- Two distinct domain constructions share the SizeDomain representation:
--   1. Proviso domains (`mkSizeDomain`), built strictly from the module's
--      declared numeric provisos and auxiliary-variable bindings. Elaboration
--      decisions (`decideCmp`) MUST consult only a proviso domain, never
--      accumulated body requirements (`sd_reqs`), so decisions cannot depend
--      on evaluation order or assume constraints they have not proved.
--   2. Requirement-derived domains (`mkSizeDomainFromReqs`), built after
--      elaboration from all recorded requirements (`apkg_size_reqs`) for
--      post-elaboration SAT bounds (`sizeLowerBound`) and Verilog parameter
--      defaults (`solveSizeDomain`).
--
-- Soundness contract: `evalItv` over-approximates every admissible integer
-- assignment; `decideCmp` returns `Just b` only when `b` holds for every
-- assignment satisfying `sd_facts`; `solveSizeDomain` returns `SatWitness`
-- only after concretely verifying all facts and requirements, and
-- `UnsatProven` only when unsatisfiability is mathematically proved.
module SizeDomain (
    -- Symbolic integer/size expressions (carried by ISyntax.ICSize)
    SymAtom(..),
    SymSize(..),
    ssConst,
    ssVar,
    ssAsConst,
    ssAdd,
    ssSub,
    ssNeg,
    ssScale,
    ssMul,
    ssQuot,
    ssRem,
    ssDiv,
    ssMod,
    ssLog2,
    ssExp2,
    iTypeToSymSize,
    aSizeToSymSize,
    symSizeToASize,
    symSizeVars,
    -- Interval domain
    Itv(..),
    -- Proviso & requirement domain
    SizeDomain(sd_params, sd_paramSet),
    CmpOp(..),
    emptySizeDomain,
    mkSizeDomain,
    mkSizeDomainFromReqs,
    evalItv,
    decideCmp,
    iTypeOpReqs,
    aSizeOpReqs,
    recordReq,
    getSizeReqs,
    SatResult(..),
    solveSizeDomain,
    sizeLowerBound,
    -- Instantiation-time checking & propagation
    ReqViolation(..),
    formatSizeEvalError,
    formatReqViolationDetail,
    checkSizeReqsConcreteByName,
    propagateSizeReqsByName,
    -- Symbolic integer lowering width planning (shared by IExpand and AConv)
    planNonModOpWidth,
    planShiftCountWidth,
    symSizeIntermReqs
) where

#if defined(__GLASGOW_HASKELL__) && (__GLASGOW_HASKELL__ >= 804)
import Prelude hiding ((<>))
#endif

import Data.Bits (shiftL)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S

import ASize
import Eval (NFData(..), rnf2, rnf5)
import Id (Id, cmpIdDet, getIdBaseString)
import IdPrint ()
import IType (IType(..))
import LinForm (LinForm(..), constLF, atomLF, addLF, subLF, negateLF, scaleLF,
                isConstLF, asConstLF, termsLF, constPartLF, normMaxMin)
import PPrint
import Position (Position, getPositionFile, isUsefulPosition)
import PreIds (idTAdd, idTSub, idTMul, idTDiv, idTLog, idTExp, idTMax, idTMin,
               idAdd, idMul, idDiv, idLog, idMax, idMin, idNumEq)
import Util (itos, divC, log2)

-- ==============================
-- Symbolic integer/size expressions

-- Atomic non-linear terms inside a SymSize linear combination.
-- Type-level ceiling division (SACDiv / TDiv) is kept distinct from value-level
-- truncating division (SAQuot / PrimIntegerQuot) and floor division (SADiv) so
-- interval bounds and algebraic identities stay sound for all operations.
data SymAtom
    = SAVar  !Id
    | SAMul  !SymSize !SymSize
    | SACDiv !SymSize !SymSize    -- TDiv: ceil(a / b), b >= 1
    | SAQuot !SymSize !SymSize    -- PrimIntegerQuot: truncating quot(a, b)
    | SARem  !SymSize !SymSize    -- PrimIntegerRem: rem(a, b)
    | SADiv  !SymSize !SymSize    -- PrimIntegerDiv: floor div(a, b)
    | SAMod  !SymSize !SymSize    -- PrimIntegerMod: mod(a, b)
    | SALog2 !SymSize             -- TLog / PrimIntegerLog2: ceil(log2(a)), a >= 1
    | SAExp2 !SymSize             -- TExp / 2 ** a: 2^a, a >= 0
    | SAMax  !SymSize !SymSize
    | SAMin  !SymSize !SymSize
    deriving (Eq, Show)

atomTag :: SymAtom -> Int
atomTag (SAVar _)    = 0
atomTag (SAMul _ _)  = 1
atomTag (SACDiv _ _) = 2
atomTag (SAQuot _ _) = 3
atomTag (SARem _ _)  = 4
atomTag (SADiv _ _)  = 5
atomTag (SAMod _ _)  = 6
atomTag (SALog2 _)   = 7
atomTag (SAExp2 _)   = 8
atomTag (SAMax _ _)  = 9
atomTag (SAMin _ _)  = 10

cmpSymAtom :: SymAtom -> SymAtom -> Ordering
cmpSymAtom (SAVar a)      (SAVar b)      = cmpIdDet a b
cmpSymAtom (SAMul a1 b1)  (SAMul a2 b2)  = cmpPair a1 b1 a2 b2
cmpSymAtom (SACDiv a1 b1) (SACDiv a2 b2) = cmpPair a1 b1 a2 b2
cmpSymAtom (SAQuot a1 b1) (SAQuot a2 b2) = cmpPair a1 b1 a2 b2
cmpSymAtom (SARem a1 b1)  (SARem a2 b2)  = cmpPair a1 b1 a2 b2
cmpSymAtom (SADiv a1 b1)  (SADiv a2 b2)  = cmpPair a1 b1 a2 b2
cmpSymAtom (SAMod a1 b1)  (SAMod a2 b2)  = cmpPair a1 b1 a2 b2
cmpSymAtom (SALog2 a)     (SALog2 b)     = compare a b
cmpSymAtom (SAExp2 a)     (SAExp2 b)     = compare a b
cmpSymAtom (SAMax a1 b1)  (SAMax a2 b2)  = cmpPair a1 b1 a2 b2
cmpSymAtom (SAMin a1 b1)  (SAMin a2 b2)  = cmpPair a1 b1 a2 b2
cmpSymAtom a b = compare (atomTag a) (atomTag b)

cmpPair :: Ord a => a -> a -> a -> a -> Ordering
cmpPair a1 b1 a2 b2 =
    case compare a1 a2 of
      EQ -> compare b1 b2
      o  -> o

instance Ord SymAtom where
    compare = cmpSymAtom

instance NFData SymAtom where
    rnf (SAVar v)    = rnf v
    rnf (SAMul a b)  = rnf2 a b
    rnf (SACDiv a b) = rnf2 a b
    rnf (SAQuot a b) = rnf2 a b
    rnf (SARem a b)  = rnf2 a b
    rnf (SADiv a b)  = rnf2 a b
    rnf (SAMod a b)  = rnf2 a b
    rnf (SALog2 a)   = rnf a
    rnf (SAExp2 a)   = rnf a
    rnf (SAMax a b)  = rnf2 a b
    rnf (SAMin a b)  = rnf2 a b

newtype SymSize = SymSize { unSymSize :: LinForm SymAtom }
    deriving (Eq, Ord, Show)

instance NFData SymSize where
    rnf (SymSize (LinForm m c)) = rnf2 m c

instance PPrint SymAtom where
    pPrint d p (SAVar v)    = pPrint d p v
    pPrint d p (SAMul a b)  = pparen (p > 7) (pPrint d 7 a <+> text "*" <+> pPrint d 8 b)
    pPrint d _ (SACDiv a b) = text "TDiv#(" <> pPrint d 0 a <> text ", " <> pPrint d 0 b <> text ")"
    pPrint d p (SAQuot a b) = pparen (p > 7) (pPrint d 7 a <+> text "/" <+> pPrint d 8 b)
    pPrint d p (SARem a b)  = pparen (p > 7) (pPrint d 7 a <+> text "%" <+> pPrint d 8 b)
    pPrint d _ (SADiv a b)  = text "div(" <> pPrint d 0 a <> text ", " <> pPrint d 0 b <> text ")"
    pPrint d _ (SAMod a b)  = text "mod(" <> pPrint d 0 a <> text ", " <> pPrint d 0 b <> text ")"
    pPrint d _ (SALog2 a)   = text "TLog#(" <> pPrint d 0 a <> text ")"
    pPrint d _ (SAExp2 a)   = text "TExp#(" <> pPrint d 0 a <> text ")"
    pPrint d _ (SAMax a b)  = text "TMax#(" <> pPrint d 0 a <> text ", " <> pPrint d 0 b <> text ")"
    pPrint d _ (SAMin a b)  = text "TMin#(" <> pPrint d 0 a <> text ", " <> pPrint d 0 b <> text ")"

instance PPrint SymSize where
    pPrint d p (SymSize lf)
        | isConstLF lf = text (itos (constPartLF lf))
        | otherwise =
            let c = constPartLF lf
                ts = termsLF lf
                mkTerm a 1 = pPrint d 7 a
                mkTerm a k = text (itos k) <+> text "*" <+> pPrint d 8 a
                posDocs = [ mkTerm a k    | (a, k) <- ts, k > 0 ]
                       ++ [ text (itos c) | c > 0 ]
                negDocs = [ mkTerm a (-k) | (a, k) <- ts, k < 0 ]
                       ++ [ text (itos (-c)) | c < 0 ]
                joinPlus []     = text "0"
                joinPlus (x:xs) = L.foldl' (\acc y -> acc <+> text "+" <+> y) x xs
            in  case (posDocs, negDocs) of
                  ([], []) -> text "0"
                  (ps, []) -> pparen (p > 6 && length ps > 1) (joinPlus ps)
                  ([], ns) -> pparen (p > 6) (text "-" <> pparen (length ns > 1) (joinPlus ns))
                  (ps, ns) -> pparen (p > 6) (joinPlus ps <+> text "-" <+> pparen (length ns > 1) (joinPlus ns))

-- Smart constructors

ssConst :: Integer -> SymSize
ssConst = SymSize . constLF

ssVar :: Id -> SymSize
ssVar = SymSize . atomLF . SAVar

ssAtom :: SymAtom -> SymSize
ssAtom = SymSize . atomLF

ssAsConst :: SymSize -> Maybe Integer
ssAsConst = asConstLF . unSymSize

ssAdd :: SymSize -> SymSize -> SymSize
ssAdd (SymSize a) (SymSize b) = SymSize (addLF a b)

ssSub :: SymSize -> SymSize -> SymSize
ssSub (SymSize a) (SymSize b) = SymSize (subLF a b)

ssNeg :: SymSize -> SymSize
ssNeg (SymSize a) = SymSize (negateLF a)

ssScale :: Integer -> SymSize -> SymSize
ssScale k (SymSize a) = SymSize (scaleLF k a)

ssMul :: SymSize -> SymSize -> SymSize
ssMul a b =
    case (ssAsConst a, ssAsConst b) of
      (Just k, _) -> ssScale k b
      (_, Just k) -> ssScale k a
      _           -> ssAtom (SAMul (min a b) (max a b))

ssCDiv :: SymSize -> SymSize -> SymSize
ssCDiv a b =
    case (ssAsConst a, ssAsConst b) of
      (Just x, Just y) | y > 0 -> ssConst (divC x y)
      (_, Just 1)              -> a
      _                        -> ssAtom (SACDiv a b)

ssQuot :: SymSize -> SymSize -> SymSize
ssQuot a b =
    case (ssAsConst a, ssAsConst b) of
      (Just x, Just y) | y /= 0 -> ssConst (x `quot` y)
      (_, Just 1)               -> a
      _                         -> ssAtom (SAQuot a b)

ssRem :: SymSize -> SymSize -> SymSize
ssRem a b =
    case (ssAsConst a, ssAsConst b) of
      (Just x, Just y) | y /= 0 -> ssConst (x `rem` y)
      (_, Just 1)               -> ssConst 0
      _                         -> ssAtom (SARem a b)

ssDiv :: SymSize -> SymSize -> SymSize
ssDiv a b =
    case (ssAsConst a, ssAsConst b) of
      (Just x, Just y) | y /= 0 -> ssConst (x `div` y)
      (_, Just 1)               -> a
      _                         -> ssAtom (SADiv a b)

ssMod :: SymSize -> SymSize -> SymSize
ssMod a b =
    case (ssAsConst a, ssAsConst b) of
      (Just x, Just y) | y /= 0 -> ssConst (x `mod` y)
      (_, Just 1)               -> ssConst 0
      _                         -> ssAtom (SAMod a b)

ssLog2 :: SymSize -> SymSize
ssLog2 a =
    case ssAsConst a of
      Just x | x > 0 -> ssConst (log2 x)
      _ -> case termsLF (unSymSize a) of
             [(SAExp2 x, 1)] | constPartLF (unSymSize a) == 0 ->
               case ssAsConst x of
                 Just n | n < 0 -> ssAtom (SALog2 a)
                 _              -> x
             _ -> ssAtom (SALog2 a)

ssExp2 :: SymSize -> SymSize
ssExp2 a =
    case ssAsConst a of
      Just x | x >= 0 && x <= 65536 -> ssConst (2 ^ x)
      _                             -> ssAtom (SAExp2 a)

flattenSSMax :: SymSize -> [SymSize]
flattenSSMax s0 = go s0 []
  where
    go (SymSize (LinForm m 0)) acc
        | [(SAMax a b, 1)] <- M.toList m = go a (go b acc)
    go s acc = s : acc

flattenSSMin :: SymSize -> [SymSize]
flattenSSMin s0 = go s0 []
  where
    go (SymSize (LinForm m 0)) acc
        | [(SAMin a b, 1)] <- M.toList m = go a (go b acc)
    go s acc = s : acc

ssMax :: SymSize -> SymSize -> SymSize
ssMax = normMaxMin True flattenSSMax unSymSize compare (\a b -> ssAtom (SAMax a b))

ssMin :: SymSize -> SymSize -> SymSize
ssMin = normMaxMin False flattenSSMin unSymSize compare (\a b -> ssAtom (SAMin a b))

-- Conversions

iTypeToSymSize :: IType -> Maybe SymSize
iTypeToSymSize (ITNum n) = Just (ssConst n)
iTypeToSymSize (ITVar v) = Just (ssVar v)
iTypeToSymSize (ITAp (ITCon op _ _) a)
    | op == idTLog = ssLog2 <$> iTypeToSymSize a
    | op == idTExp = ssExp2 <$> iTypeToSymSize a
iTypeToSymSize (ITAp (ITAp (ITCon op _ _) a) b)
    | op == idTAdd = ssAdd  <$> iTypeToSymSize a <*> iTypeToSymSize b
    | op == idTSub = ssSub  <$> iTypeToSymSize a <*> iTypeToSymSize b
    | op == idTMul = ssMul  <$> iTypeToSymSize a <*> iTypeToSymSize b
    | op == idTDiv = ssCDiv <$> iTypeToSymSize a <*> iTypeToSymSize b
    | op == idTMax = ssMax  <$> iTypeToSymSize a <*> iTypeToSymSize b
    | op == idTMin = ssMin  <$> iTypeToSymSize a <*> iTypeToSymSize b
iTypeToSymSize _ = Nothing

aSizeToSymSize :: ASize -> SymSize
aSizeToSymSize (SizeConst n) = ssConst n
aSizeToSymSize (SizeVar v)   = ssVar v
aSizeToSymSize (SizeAdd a b) = ssAdd  (aSizeToSymSize a) (aSizeToSymSize b)
aSizeToSymSize (SizeSub a b) = ssSub  (aSizeToSymSize a) (aSizeToSymSize b)
aSizeToSymSize (SizeMul a b) = ssMul  (aSizeToSymSize a) (aSizeToSymSize b)
aSizeToSymSize (SizeDiv a b) = ssCDiv (aSizeToSymSize a) (aSizeToSymSize b)
aSizeToSymSize (SizeLog2 a)  = ssLog2 (aSizeToSymSize a)
aSizeToSymSize (SizeExp2 a)  = ssExp2 (aSizeToSymSize a)
aSizeToSymSize (SizeMax a b) = ssMax  (aSizeToSymSize a) (aSizeToSymSize b)
aSizeToSymSize (SizeMin a b) = ssMin  (aSizeToSymSize a) (aSizeToSymSize b)

-- Convert a SymSize to an ASize when representable. Truncating/floor quotient
-- (SAQuot/SADiv) is only lowered to SizeDiv when a >= 0 and b >= 1 is known
-- in the given SizeDomain (otherwise Nothing, because floor(a/b) = ceil((a+1-b)/b)
-- only holds for truncating quot when a >= 0 and b > 0).
symSizeToASize :: Maybe SizeDomain -> SymSize -> Maybe ASize
symSizeToASize msd (SymSize lf) = do
    terms <- mapM convTerm (termsLF lf)
    let c = constPartLF lf
        total = L.foldl' (+) (SizeConst c) terms
    return (normSizeExpr total)
  where
    convTerm (atom, k) = do
        sa <- convAtom atom
        return (SizeConst k * sa)
    convAtom (SAVar v)    = Just (SizeVar v)
    convAtom (SAMul a b)  = (*) <$> symSizeToASize msd a <*> symSizeToASize msd b
    convAtom (SACDiv a b) = sizeDiv <$> symSizeToASize msd a <*> symSizeToASize msd b
    convAtom (SALog2 a)   = sizeLog2 <$> symSizeToASize msd a
    convAtom (SAExp2 a)   = sizeExp2 <$> symSizeToASize msd a
    convAtom (SAMax a b)  = sizeMax <$> symSizeToASize msd a <*> symSizeToASize msd b
    convAtom (SAMin a b)  = sizeMin <$> symSizeToASize msd a <*> symSizeToASize msd b
    convAtom (SAQuot a b) = convQuot a b
    convAtom (SARem a b)  = convRem a b
    convAtom (SADiv a b)  = convDiv a b
    convAtom (SAMod a b)  = convMod a b

    -- Floor division a `div` b for any a :: Integer and b >= 1:
    --   divC (a + 1 - b) b = ((a + 1 - b) + b - 1) `div` b = a `div` b.
    floorDivPosB aa bb = sizeDiv (aa + SizeConst 1 - bb) bb

    -- Truncating quotient a `quot` b for b >= 1.
    quotPosB aLo aHi aa bb
        | maybe False (>= 0) aLo = floorDivPosB aa bb
        | maybe False (<= 0) aHi = SizeConst 0 - floorDivPosB (SizeConst 0 - aa) bb
        | otherwise =
            floorDivPosB (sizeMax aa (SizeConst 0)) bb -
            floorDivPosB (sizeMax (SizeConst 0 - aa) (SizeConst 0)) bb

    convDiv a b = do
        sd <- msd
        let Itv bLo bHi = evalItv sd b
        aa <- symSizeToASize msd a
        bb <- symSizeToASize msd b
        if maybe False (>= 1) bLo
          then Just (floorDivPosB aa bb)
          else if maybe False (<= -1) bHi
               then Just (floorDivPosB (SizeConst 0 - aa) (SizeConst 0 - bb))
               else Nothing

    convMod a b = do
        sd <- msd
        let Itv bLo bHi = evalItv sd b
        aa <- symSizeToASize msd a
        bb <- symSizeToASize msd b
        if maybe False (>= 1) bLo
          then Just (aa - bb * floorDivPosB aa bb)
          else if maybe False (<= -1) bHi
               then let naa = SizeConst 0 - aa
                        nbb = SizeConst 0 - bb
                    in  Just (SizeConst 0 - (naa - nbb * floorDivPosB naa nbb))
               else Nothing

    convQuot a b = do
        sd <- msd
        let Itv aLo aHi = evalItv sd a
            Itv bLo bHi = evalItv sd b
        aa <- symSizeToASize msd a
        bb <- symSizeToASize msd b
        if maybe False (>= 1) bLo
          then Just (quotPosB aLo aHi aa bb)
          else if maybe False (<= -1) bHi
               then Just (SizeConst 0 - quotPosB aLo aHi aa (SizeConst 0 - bb))
               else Nothing

    convRem a b = do
        sd <- msd
        let Itv aLo aHi = evalItv sd a
            Itv bLo bHi = evalItv sd b
        aa <- symSizeToASize msd a
        bb <- symSizeToASize msd b
        if maybe False (>= 1) bLo
          then Just (aa - bb * quotPosB aLo aHi aa bb)
          else if maybe False (<= -1) bHi
               then let nbb = SizeConst 0 - bb
                    in  Just (aa - nbb * quotPosB aLo aHi aa nbb)
               else Nothing

symSizeVars :: SymSize -> S.Set Id
symSizeVars (SymSize lf) = S.unions (map (atomVars . fst) (termsLF lf))
  where
    atomVars (SAVar v)    = S.singleton v
    atomVars (SAMul a b)  = S.union (symSizeVars a) (symSizeVars b)
    atomVars (SACDiv a b) = S.union (symSizeVars a) (symSizeVars b)
    atomVars (SAQuot a b) = S.union (symSizeVars a) (symSizeVars b)
    atomVars (SARem a b)  = S.union (symSizeVars a) (symSizeVars b)
    atomVars (SADiv a b)  = S.union (symSizeVars a) (symSizeVars b)
    atomVars (SAMod a b)  = S.union (symSizeVars a) (symSizeVars b)
    atomVars (SALog2 a)   = symSizeVars a
    atomVars (SAExp2 a)   = symSizeVars a
    atomVars (SAMax a b)  = S.union (symSizeVars a) (symSizeVars b)
    atomVars (SAMin a b)  = S.union (symSizeVars a) (symSizeVars b)

evalSymSize :: M.Map Id Integer -> SymSize -> Either SizeEvalError Integer
evalSymSize env (SymSize lf) = do
    vals <- mapM evalTerm (termsLF lf)
    return (constPartLF lf + sum vals)
  where
    evalTerm (atom, k) = (* k) <$> evalAtom atom
    evalAtom (SAVar v) =
        case M.lookup v env of
          Just n  -> Right n
          Nothing -> Left (SizeEvalUnbound v)
    evalAtom (SAMul a b)  = (*) <$> evalSymSize env a <*> evalSymSize env b
    evalAtom (SACDiv a b) = do
        va <- evalSymSize env a
        vb <- evalSymSize env b
        if vb <= 0
          then Left (SizeEvalDivByZero (SizeConst 0))
          else Right (divC va vb)
    evalAtom (SAQuot a b) = do
        va <- evalSymSize env a
        vb <- evalSymSize env b
        if vb == 0
          then Left (SizeEvalDivByZero (SizeConst 0))
          else Right (va `quot` vb)
    evalAtom (SARem a b) = do
        va <- evalSymSize env a
        vb <- evalSymSize env b
        if vb == 0
          then Left (SizeEvalDivByZero (SizeConst 0))
          else Right (va `rem` vb)
    evalAtom (SADiv a b) = do
        va <- evalSymSize env a
        vb <- evalSymSize env b
        if vb == 0
          then Left (SizeEvalDivByZero (SizeConst 0))
          else Right (va `div` vb)
    evalAtom (SAMod a b) = do
        va <- evalSymSize env a
        vb <- evalSymSize env b
        if vb == 0
          then Left (SizeEvalDivByZero (SizeConst 0))
          else Right (va `mod` vb)
    evalAtom (SALog2 a) = do
        va <- evalSymSize env a
        if va <= 0
          then Left (SizeEvalLogNonPos (SizeConst va) va)
          else Right (log2 va)
    evalAtom (SAExp2 a) = do
        va <- evalSymSize env a
        if va < 0
          then Left (SizeEvalNegExp (SizeConst va) va)
          else if va > 65536
               then Left (SizeEvalHugeExp (SizeConst va) va)
               else Right (2 ^ va)
    evalAtom (SAMax a b) = max <$> evalSymSize env a <*> evalSymSize env b
    evalAtom (SAMin a b) = min <$> evalSymSize env a <*> evalSymSize env b

-- ==============================
-- Sound interval arithmetic

-- Closed integer interval [lo, hi]; Nothing represents -inf (lo) or +inf (hi).
data Itv = Itv !(Maybe Integer) !(Maybe Integer)
    deriving (Eq, Show)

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
        -- In KNum, TDiv#(a, b) is only defined for b >= 1, where ceil(a / b) in [0, a].
        Itv (Just 0) aHi
itvCDiv _ _ = itvTop

-- Sound interval for truncating quot(a, b) (and floor div(a, b) on a >= 0, b >= 1).
itvQuot :: Itv -> Itv -> Itv
itvQuot a b
    | itvEmpty a || itvEmpty b = itvEmptyVal
itvQuot (Itv (Just aLo) aHi) (Itv (Just bLo) bHi)
    | aLo >= 0 && bLo >= 1 =
        let lo = case bHi of
                   Just bh | bh >= 1 -> Just (aLo `quot` bh)
                   Just _            -> Nothing
                   Nothing           -> Just 0
            hi = (`quot` bLo) <$> aHi
        in  Itv lo hi
itvQuot _ _ = itvTop

-- Sound interval for rem(a, b) on a >= 0, b >= 1.
itvRem :: Itv -> Itv -> Itv
itvRem a b
    | itvEmpty a || itvEmpty b = itvEmptyVal
itvRem (Itv (Just aLo) aHi) (Itv (Just bLo) bHi)
    | aLo >= 0 && bLo >= 1 =
        Itv (Just 0) (minHi aHi (subtract 1 <$> bHi))
itvRem _ _ = itvTop

-- Sound interval for mod(a, b) on b >= 1.
itvMod :: Itv -> Itv -> Itv
itvMod a b
    | itvEmpty a || itvEmpty b = itvEmptyVal
itvMod _ (Itv (Just bLo) bHi)
    | bLo >= 1 = Itv (Just 0) (subtract 1 <$> bHi)
itvMod _ _ = itvTop

-- Sound interval for ceiling log2(a) (valid only on a >= 1).
-- Out-of-domain intervals (a <= 0) return itvTop rather than collapsing to [0,0].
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
-- Out-of-domain intervals (a < 0) return itvTop rather than collapsing to [1,1].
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
-- SizeDomain: immutable proviso facts + separate accumulated requirements

data SizeFact
    = SFGe !SymSize !SymSize    -- lhs >= rhs
    | SFEq !SymSize !SymSize    -- lhs == rhs
    deriving (Eq, Show)

instance NFData Itv where
    rnf (Itv lo hi) = rnf2 lo hi

instance NFData SizeFact where
    rnf (SFGe l r) = rnf2 l r
    rnf (SFEq l r) = rnf2 l r

data SizeDomain = SizeDomain {
    sd_params   :: ![Id],
    sd_paramSet :: !(S.Set Id),
    sd_bounds   :: !(M.Map Id Itv),
    sd_facts    :: ![SizeFact],
    sd_reqs     :: ![SizeReq]
} deriving (Eq, Show)

instance NFData SizeDomain where
    rnf (SizeDomain ps pset bnds fs rs) = rnf5 ps pset bnds fs rs

data CmpOp = CmpEQ | CmpLE | CmpLT
    deriving (Eq, Show)

emptySizeDomain :: SizeDomain
emptySizeDomain = SizeDomain [] S.empty M.empty [] []

-- Construct a SizeDomain from a module's KNum size parameters, solved auxiliary
-- variable bindings (each aux var has kind KNum, hence rhs >= 0), and all
-- numeric provisos (after substituting solved aux vars).
-- Base domain of every KNum parameter is [0, +inf).
mkSizeDomain :: Position -> [Id] -> [IType] -> [(Id, [IType])] -> SizeDomain
mkSizeDomain modPos params auxRhsTypes provisos =
    let pset = S.fromList params
        initBounds = M.fromList [ (p, itvNonNeg) | p <- params ]
        auxFacts = [ SFGe s (ssConst 0)
                   | ty <- auxRhsTypes
                   , Just s <- [iTypeToSymSize ty] ]
        provisoFacts = concatMap provisoToFacts provisos
        facts = auxFacts ++ provisoFacts
        sd0 = propagateFacts SizeDomain {
                  sd_params   = params,
                  sd_paramSet = pset,
                  sd_bounds   = initBounds,
                  sd_facts    = facts,
                  sd_reqs     = []
              }
        -- Seed non-tautological proviso constraints into sd_reqs so standalone
        -- Verilog defaults, Bluesim specialization, and SAT bounds preserve
        -- module proviso bounds even when no separate hardware width uses them.
        seedReq r sd =
            case recordReq r sd of
              Right sd' -> sd'
              Left _    -> sd
        factToReqs (SFGe l r) =
            case (symSizeToASize Nothing l, symSizeToASize Nothing r) of
              (Just al, Just ar) -> [SizeReq al ar modPos (SRTypeOp "proviso")]
              _                  -> []
        factToReqs (SFEq l r) =
            case (symSizeToASize Nothing l, symSizeToASize Nothing r) of
              (Just al, Just ar) ->
                  [ SizeReq al ar modPos (SRTypeOp "proviso")
                  , SizeReq ar al modPos (SRTypeOp "proviso") ]
              _ -> []
        opReqs = concatMap (iTypeOpReqs modPos) auxRhsTypes
        seedReqs = opReqs ++ concatMap factToReqs facts
    in  L.foldl' (flip seedReq) sd0 seedReqs

provisoToFacts :: (Id, [IType]) -> [SizeFact]
provisoToFacts (cls_id, [a, b, c])
    | Just sa <- iTypeToSymSize a
    , Just sb <- iTypeToSymSize b
    , Just sc <- iTypeToSymSize c =
        let nonNegs = [SFGe sa (ssConst 0), SFGe sb (ssConst 0), SFGe sc (ssConst 0)]
        in  if cls_id == idAdd
            then SFEq (ssAdd sa sb) sc : nonNegs
            else if cls_id == idMul
            then SFEq (ssMul sa sb) sc : nonNegs
            else if cls_id == idDiv
            then SFEq (ssCDiv sa sb) sc : SFGe sb (ssConst 1) : nonNegs
            else if cls_id == idMax
            then SFEq (ssMax sa sb) sc : SFGe sc sa : SFGe sc sb : nonNegs
            else if cls_id == idMin
            then SFEq (ssMin sa sb) sc : SFGe sa sc : SFGe sb sc : nonNegs
            else []
provisoToFacts (cls_id, [a, b])
    | Just sa <- iTypeToSymSize a
    , Just sb <- iTypeToSymSize b =
        if cls_id == idLog
        then [SFEq (ssLog2 sa) sb, SFGe sa (ssConst 1), SFGe sb (ssConst 0)]
        else if cls_id == idNumEq
        then [SFEq sa sb, SFGe sa (ssConst 0), SFGe sb (ssConst 0)]
        else []
provisoToFacts _ = []

-- Build a SizeDomain where all recorded SizeReqs are treated as facts
-- (for computing post-elaboration lower bounds, satisfiability, and defaults).
mkSizeDomainFromReqs :: [Id] -> [SizeReq] -> SizeDomain
mkSizeDomainFromReqs params reqs =
    let pset = S.fromList params
        initBounds = M.fromList [ (p, itvNonNeg) | p <- params ]
        facts = [ SFGe (aSizeToSymSize (sr_lhs r)) (aSizeToSymSize (sr_rhs r))
                | r <- reqs ]
        sd0 = SizeDomain {
                  sd_params   = params,
                  sd_paramSet = pset,
                  sd_bounds   = initBounds,
                  sd_facts    = facts,
                  sd_reqs     = reqs
              }
    in  propagateFacts sd0

-- Evaluate a SymSize to a sound interval under the domain's current bounds.
evalItv :: SizeDomain -> SymSize -> Itv
evalItv sd (SymSize lf) =
    L.foldl' step (itvConst (constPartLF lf)) (termsLF lf)
  where
    step acc (atom, k) = itvAdd acc (itvScale k (evalAtomItv sd atom))

evalAtomItv :: SizeDomain -> SymAtom -> Itv
evalAtomItv sd (SAVar v)
    | S.member v (sd_paramSet sd) = M.findWithDefault itvNonNeg v (sd_bounds sd)
    | otherwise                   = itvTop
evalAtomItv sd (SAMul a b)  = itvMul  (evalItv sd a) (evalItv sd b)
evalAtomItv sd (SACDiv a b) = itvCDiv (evalItv sd a) (evalItv sd b)
evalAtomItv sd (SAQuot a b) = itvQuot (evalItv sd a) (evalItv sd b)
evalAtomItv sd (SARem a b)  = itvRem  (evalItv sd a) (evalItv sd b)
evalAtomItv sd (SADiv a b)  = itvQuot (evalItv sd a) (evalItv sd b)
evalAtomItv sd (SAMod a b)  = itvMod  (evalItv sd a) (evalItv sd b)
evalAtomItv sd (SALog2 a)   = itvLog2 (evalItv sd a)
evalAtomItv sd (SAExp2 a)   = itvExp2 (evalItv sd a)
evalAtomItv sd (SAMax a b)  = itvMax  (evalItv sd a) (evalItv sd b)
evalAtomItv sd (SAMin a b)  = itvMin  (evalItv sd a) (evalItv sd b)

-- Propagate sd_facts into sd_bounds to a fixed point (bounded iterations),
-- stopping immediately once any variable interval becomes empty.
propagateFacts :: SizeDomain -> SizeDomain
propagateFacts sd0 = go (16 :: Int) sd0
  where
    hasEmpty = any itvEmpty . M.elems
    stepFact bmap f
      | hasEmpty bmap = bmap
      | otherwise     = propagateOneFact sd0 bmap f
    go 0 sd = sd
    go n sd
      | hasEmpty (sd_bounds sd) = sd
      | otherwise =
          let b0 = sd_bounds sd
              b1 = L.foldl' stepFact b0 (sd_facts sd)
          in  if b1 == b0 || hasEmpty b1
              then sd { sd_bounds = b1 }
              else go (n - 1) (sd { sd_bounds = b1 })

tightenVar :: SizeDomain -> Id -> Itv -> M.Map Id Itv -> M.Map Id Itv
tightenVar sd v newItv bmap
    | not (S.member v (sd_paramSet sd)) = bmap
    | otherwise =
        let oldItv = M.findWithDefault itvNonNeg v bmap
            inter@(Itv lo hi) = itvIntersect oldItv newItv
            bounded = case lo of
                        Just l | l >= maxSymSizeBound -> itvEmptyVal
                        _ -> case hi of
                               Just h | h < -maxSymSizeBound -> itvEmptyVal
                               _ -> inter
        in  M.insert v bounded bmap

propagateOneFact :: SizeDomain -> M.Map Id Itv -> SizeFact -> M.Map Id Itv
propagateOneFact sd bmap (SFGe lhs rhs) =
    let b1 = propagateLinearGe sd (ssSub lhs rhs) bmap
    in  propagateNonlinearGe sd lhs rhs b1
propagateOneFact sd bmap (SFEq lhs rhs) =
    let b1 = propagateLinearGe sd (ssSub lhs rhs) bmap
        b2 = propagateLinearGe sd (ssSub rhs lhs) b1
        b3 = propagateNonlinearGe sd lhs rhs b2
    in  propagateNonlinearGe sd rhs lhs b3

-- Given linear constraint `diff >= 0`, tighten each linear variable `v` in diff:
--   k*v + rest >= 0  with  rest <= rHi
--     k > 0:  v >= ceil(-rHi / k)
--     k < 0:  v <= floor(rHi / (-k))
propagateLinearGe :: SizeDomain -> SymSize -> M.Map Id Itv -> M.Map Id Itv
propagateLinearGe sd diff bmap0 =
    L.foldl' step bmap0 (termsLF (unSymSize diff))
  where
    step bmap (SAVar v, k) | S.member v (sd_paramSet sd) =
        let rest = ssSub diff (ssScale k (ssVar v))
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

-- Invert common monotonic non-linear inequalities lhs >= rhs:
--   LHS:
--     TLog#(a) >= c (c >= 1)         =>  a >= 2^(c-1) + 1
--     TExp#(a) >= c (c >= 1)         =>  a >= 0, a >= ceil(log2(c))
--     TDiv#(a, b) >= c (c >= 1, b>0) =>  a >= b*(c-1) + 1  and  b >= 1
--     a * b >= c (c >= 1, a,b >= 0)  =>  a >= 1, b >= 1, a >= ceil(c/bHi), b >= ceil(c/aHi)
--     TMin#(a, b) >= rhs             =>  a >= rhs  and  b >= rhs
--     TMax#(a, b) >= c (bHi < c)     =>  a >= c  (and symmetrically)
--   RHS:
--     lhs >= TMax#(a, b)             =>  lhs >= a  and  lhs >= b
--     lhs >= TMin#(a, b) (bLo > lHi) =>  a <= lHi  (and symmetrically)
--     lhs >= TLog#(a) (lhs <= c)     =>  a >= 1, a <= 2^c
--     lhs >= TExp#(a) (lhs <= c)     =>  a >= 0, a <= floor(log2(c)) (or empty if c <= 0)
--     lhs >= TDiv#(a, b) (lhs <= c)  =>  b >= 1, a <= bHi * c
--     lhs >= a * b (lhs <= c)        =>  a <= floor(c / bLo), b <= floor(c / aLo)
propagateNonlinearGe :: SizeDomain -> SymSize -> SymSize -> M.Map Id Itv -> M.Map Id Itv
propagateNonlinearGe sd lhs rhs bmap =
    let sd' = sd { sd_bounds = bmap }
        rhsItv@(Itv rLo _) = evalItv sd' rhs
        bmapL
          | itvEmpty rhsItv = bmap
          | otherwise =
              case termsLF (unSymSize lhs) of
                [(SALog2 a, 1)] | constPartLF (unSymSize lhs) == 0 ->
                    let b1 = propagateLinearGe sd' (ssSub a (ssConst 1)) bmap
                    in  case rLo of
                          Just c | c >= 1 ->
                              let minA = 2 ^ min (c - 1) maxItvExp + 1
                              in  propagateLinearGe (sd { sd_bounds = b1 }) (ssSub a (ssConst minA)) b1
                          _ -> b1
                [(SAExp2 a, 1)] | constPartLF (unSymSize lhs) == 0 ->
                    let b1 = propagateLinearGe sd' a bmap
                    in  case rLo of
                          Just c | c >= 1 ->
                              propagateLinearGe (sd { sd_bounds = b1 }) (ssSub a (ssConst (log2 c))) b1
                          _ -> b1
                [(SACDiv a b, 1)] | constPartLF (unSymSize lhs) == 0 ->
                    let b1 = propagateLinearGe sd' (ssSub b (ssConst 1)) bmap
                        Itv bLo _ = evalItv (sd { sd_bounds = b1 }) b
                    in  case (rLo, bLo) of
                          (Just c, Just bl) | c >= 1 && bl >= 1 ->
                              let minA = bl * (c - 1) + 1
                              in  propagateLinearGe (sd { sd_bounds = b1 }) (ssSub a (ssConst minA)) b1
                          _ -> b1
                [(SAMul a b, 1)] | constPartLF (unSymSize lhs) == 0 ->
                    let Itv aLo aHi = evalItv sd' a
                        Itv bLo bHi = evalItv sd' b
                    in  case rLo of
                          Just c | c >= 1 && maybe False (>= 0) aLo && maybe False (>= 0) bLo ->
                              let b1 = propagateLinearGe sd' (ssSub a (ssConst 1)) bmap
                                  b2 = propagateLinearGe (sd { sd_bounds = b1 }) (ssSub b (ssConst 1)) b1
                                  b3 = case bHi of
                                         Just bh | bh >= 1 ->
                                             propagateLinearGe (sd { sd_bounds = b2 })
                                                               (ssSub a (ssConst (divC c bh))) b2
                                         _ -> b2
                              in  case aHi of
                                    Just ah | ah >= 1 ->
                                        propagateLinearGe (sd { sd_bounds = b3 })
                                                          (ssSub b (ssConst (divC c ah))) b3
                                    _ -> b3
                          _ -> bmap
                [(SAMin a b, 1)] | constPartLF (unSymSize lhs) == 0 ->
                    let b1 = propagateOneFact sd' bmap (SFGe a rhs)
                    in  propagateOneFact (sd { sd_bounds = b1 }) b1 (SFGe b rhs)
                [(SAMax a b, 1)] | constPartLF (unSymSize lhs) == 0 ->
                    let Itv _ aHi = evalItv sd' a
                        Itv _ bHi = evalItv sd' b
                    in  case rLo of
                          Just c ->
                              let b1 = case bHi of
                                         Just bh | bh < c ->
                                             propagateLinearGe sd' (ssSub a (ssConst c)) bmap
                                         _ -> bmap
                              in  case aHi of
                                    Just ah | ah < c ->
                                        propagateLinearGe (sd { sd_bounds = b1 })
                                                          (ssSub b (ssConst c)) b1
                                    _ -> b1
                          _ -> bmap
                _ -> bmap
        sd'' = sd { sd_bounds = bmapL }
        lhsItv@(Itv _ lHi) = evalItv sd'' lhs
    in  if itvEmpty lhsItv
        then bmapL
        else case termsLF (unSymSize rhs) of
               [(SAMax a b, 1)] | constPartLF (unSymSize rhs) == 0 ->
                   let b1 = propagateOneFact sd'' bmapL (SFGe lhs a)
                   in  propagateOneFact (sd { sd_bounds = b1 }) b1 (SFGe lhs b)
               [(SAMin a b, 1)] | constPartLF (unSymSize rhs) == 0 ->
                   let Itv aLo _ = evalItv sd'' a
                       Itv bLo _ = evalItv sd'' b
                   in  case lHi of
                         Just c ->
                             let b1 = case bLo of
                                        Just bl | bl > c ->
                                            propagateLinearGe sd'' (ssSub (ssConst c) a) bmapL
                                        _ -> bmapL
                             in  case aLo of
                                   Just al | al > c ->
                                       propagateLinearGe (sd { sd_bounds = b1 })
                                                         (ssSub (ssConst c) b) b1
                                   _ -> b1
                         _ -> bmapL
               [(SALog2 a, 1)] | constPartLF (unSymSize rhs) == 0 ->
                   let b1 = propagateLinearGe sd'' (ssSub a (ssConst 1)) bmapL
                   in  case lHi of
                         Just c | c >= 0 && c <= maxItvExp ->
                             propagateLinearGe (sd { sd_bounds = b1 })
                                               (ssSub (ssConst (2 ^ c)) a) b1
                         Just c | c < 0 ->
                             propagateLinearGe (sd { sd_bounds = b1 })
                                               (ssSub (ssConst 0) a) b1
                         _ -> b1
               [(SAExp2 a, 1)] | constPartLF (unSymSize rhs) == 0 ->
                   let b1 = propagateLinearGe sd'' a bmapL
                   in  case lHi of
                         Just c | c >= 1 ->
                             let k = log2 c
                                 fl = if 2 ^ k == c then k else k - 1
                             in  propagateLinearGe (sd { sd_bounds = b1 })
                                                   (ssSub (ssConst fl) a) b1
                         Just c | c <= 0 ->
                             -- 2^a >= 1 > c is impossible; force a <= -1 against a >= 0.
                             propagateLinearGe (sd { sd_bounds = b1 })
                                               (ssSub (ssConst (-1)) a) b1
                         _ -> b1
               [(SACDiv a b, 1)] | constPartLF (unSymSize rhs) == 0 ->
                   let b1 = propagateLinearGe sd'' (ssSub b (ssConst 1)) bmapL
                       Itv _ bHi = evalItv (sd { sd_bounds = b1 }) b
                   in  case (lHi, bHi) of
                         (Just c, Just bh) | c >= 0 && bh >= 1 ->
                             propagateLinearGe (sd { sd_bounds = b1 })
                                               (ssSub (ssConst (bh * c)) a) b1
                         _ -> b1
               [(SAMul a b, 1)] | constPartLF (unSymSize rhs) == 0 ->
                   let Itv aLo _ = evalItv sd'' a
                       Itv bLo _ = evalItv sd'' b
                   in  case lHi of
                         Just c | c >= 0 ->
                             let b1 = case bLo of
                                        Just bl | bl >= 1 && maybe False (>= 0) aLo ->
                                            propagateLinearGe sd'' (ssSub (ssConst (c `div` bl)) a) bmapL
                                        _ -> bmapL
                             in  case aLo of
                                   Just al | al >= 1 && maybe False (>= 0) bLo ->
                                       propagateLinearGe (sd { sd_bounds = b1 })
                                                         (ssSub (ssConst (c `div` al)) b) b1
                                   _ -> b1
                         _ -> bmapL
               _ -> bmapL

-- ==============================
-- Sound comparison decision (uses ONLY sd_facts / sd_bounds, NEVER sd_reqs)

-- Structural non-negative deltas implied by the definitions of atoms present
-- in a SymSize (sound in every valid assignment satisfying sd_bounds):
--   TMax#(x, y) - x >= 0, TMax#(x, y) - y >= 0
--   x - TMin#(x, y) >= 0, y - TMin#(x, y) >= 0
--   x * y - x >= 0  (when x >= 0, y >= 1)
--   x * y - y >= 0  (when y >= 0, x >= 1)
--   x - TLog#(x) >= 0 (when x >= 1)
--   x - TDiv#(x, y) >= 0 (when x >= 0, y >= 1)
structuralGeDeltas :: SizeDomain -> SymSize -> [SymSize]
structuralGeDeltas sd = go
  where
    go (SymSize lf) = concatMap (atomDeltas . fst) (termsLF lf)
    loAtLeast k s = case evalItv sd s of
                      Itv (Just l) _ -> l >= k
                      _              -> False
    atomDeltas a@(SAMax x y) =
        let sa = ssAtom a
        in  [ssSub sa x, ssSub sa y] ++ go x ++ go y
    atomDeltas a@(SAMin x y) =
        let sa = ssAtom a
        in  [ssSub x sa, ssSub y sa] ++ go x ++ go y
    atomDeltas a@(SAMul x y) =
        let sa = ssAtom a
            d1 = [ssSub sa x | loAtLeast 0 x && loAtLeast 1 y]
            d2 = [ssSub sa y | loAtLeast 0 y && loAtLeast 1 x]
        in  d1 ++ d2 ++ go x ++ go y
    atomDeltas a@(SALog2 x) =
        [ssSub x (ssAtom a) | loAtLeast 1 x] ++ go x
    atomDeltas a@(SACDiv x y) =
        [ssSub x (ssAtom a) | loAtLeast 0 x && loAtLeast 1 y] ++ go x ++ go y
    atomDeltas (SAExp2 x)   = go x
    atomDeltas (SAQuot x y) = go x ++ go y
    atomDeltas (SARem x y)  = go x ++ go y
    atomDeltas (SADiv x y)  = go x ++ go y
    atomDeltas (SAMod x y)  = go x ++ go y
    atomDeltas (SAVar _)    = []

-- Decide whether `a `op` b` holds for EVERY admissible assignment satisfying
-- sd_facts. Returns Nothing when undecided.
decideCmp :: SizeDomain -> CmpOp -> SymSize -> SymSize -> Maybe Bool
decideCmp sd = decideCmpDepth sd (2 :: Int)

decideCmpDepth :: SizeDomain -> Int -> CmpOp -> SymSize -> SymSize -> Maybe Bool
decideCmpDepth sd depth op a b =
    let diff = ssSub a b
        -- Intersect the direct interval of (a - b) with:
        --   1. (a - b +/- (e1 - e2)) for every equality fact e1 == e2
        --   2. lower bound from (a - b - d) and upper bound from (a - b + d)
        --      for every inequality delta d >= 0 (from sd_facts and structural
        --      TMax/TMin/TMul/TLog/TDiv identities).
        baseItv = evalItv sd diff
        eqDeltas = [ ssSub e1 e2 | SFEq e1 e2 <- sd_facts sd ]
        geDeltas = [ ssSub fL fR | SFGe fL fR <- sd_facts sd ]
                ++ structuralGeDeltas sd a
                ++ structuralGeDeltas sd b
        eqItv = L.foldl'
                    (\acc delta ->
                       acc `itvIntersect` evalItv sd (ssAdd diff delta)
                           `itvIntersect` evalItv sd (ssSub diff delta))
                    baseItv
                    eqDeltas
        stepGe (Itv accLo accHi) d =
            let Itv dLo _ = evalItv sd (ssSub diff d)
                Itv _ dHi = evalItv sd (ssAdd diff d)
            in  Itv (maxLo accLo dLo) (minHi accHi dHi)
        relItv = L.foldl' stepGe eqItv geDeltas
        Itv lo hi = relItv
        direct
          | itvEmpty relItv = Nothing
          | otherwise =
              case op of
                CmpEQ
                  | lo == Just 0 && hi == Just 0                   -> Just True
                  | maybe False (> 0) lo || maybe False (< 0) hi   -> Just False
                  | otherwise                                      -> Nothing
                CmpLE
                  | maybe False (<= 0) hi                          -> Just True
                  | maybe False (> 0) lo                           -> Just False
                  | otherwise                                      -> Nothing
                CmpLT
                  | maybe False (< 0) hi                           -> Just True
                  | maybe False (>= 0) lo                          -> Just False
                  | otherwise                                      -> Nothing
    in  case direct of
          Just r -> Just r
          Nothing | depth > 0 && op == CmpLE ->
              -- Structural TMax/TMin/TLog monotonicity for a <= b:
              --   a <= TMax#(x, y) if a <= x || a <= y
              --   TMin#(x, y) <= b if x <= b || y <= b
              --   TLog#(x) <= b    if b >= 0 && x <= b + 1 (since 2^b >= b + 1)
              --   TLog#(2^e + 1) <= b if e >= 0 && e <= b - 1 (since 2^e + 1 <= 2^b)
              case termsLF (unSymSize b) of
                [(SAMax x y, 1)] | constPartLF (unSymSize b) == 0
                  && (decideCmpDepth sd (depth - 1) CmpLE a x == Just True
                   || decideCmpDepth sd (depth - 1) CmpLE a y == Just True) ->
                    Just True
                _ -> case termsLF (unSymSize a) of
                       [(SAMin x y, 1)] | constPartLF (unSymSize a) == 0
                         && (decideCmpDepth sd (depth - 1) CmpLE x b == Just True
                          || decideCmpDepth sd (depth - 1) CmpLE y b == Just True) ->
                           Just True
                       [(SALog2 x, 1)] | constPartLF (unSymSize a) == 0
                         && decideCmpDepth sd (depth - 1) CmpLE (ssConst 0) b == Just True ->
                           if decideCmpDepth sd (depth - 1) CmpLE x (ssAdd b (ssConst 1)) == Just True
                           then Just True
                           else case (termsLF (unSymSize x), constPartLF (unSymSize x)) of
                                  ([(SAExp2 e, 1)], c) | c <= 1
                                    && decideCmpDepth sd (depth - 1) CmpLE (ssConst 0) e == Just True
                                    && decideCmpDepth sd (depth - 1) CmpLE e (ssSub b (ssConst 1)) == Just True ->
                                      Just True
                                  _ -> Nothing
                       _ -> Nothing
          Nothing -> Nothing

-- ==============================
-- Recording and normalizing requirements

-- Normalize a SizeReq (lhs >= rhs) into canonical form with positive terms on
-- both sides and constant offsets collected on the RHS (e.g., w - 3 >= 0
-- becomes w >= 3; w - 1 >= 1 becomes w >= 2; 255 - w >= 0 becomes 255 >= w).
normSizeReq :: SizeReq -> SizeReq
normSizeReq req =
    let diff = ssSub (aSizeToSymSize (sr_lhs req)) (aSizeToSymSize (sr_rhs req))
        lf = unSymSize diff
        c = constPartLF lf
        (posTerms, negTerms) = L.partition ((> 0) . snd) (termsLF lf)
        convTerm (atom, k) = do
            s <- symSizeToASize Nothing (ssAtom atom)
            return (if k == 1 then s else normSizeExpr (SizeMul (SizeConst k) s))
        mPos = mapM convTerm posTerms
        mNeg = mapM (\(a, k) -> convTerm (a, -k)) negTerms
        sumSizes []     = SizeConst 0
        sumSizes (x:xs) = L.foldl' (\a b -> normSizeExpr (SizeAdd a b)) x xs
    in  case (mPos, mNeg) of
          (Just ps, Just ns) ->
              let posSum = sumSizes ps
                  negSum = sumSizes ns
                  (lhs', rhs')
                    | c <= 0 =
                        let r | null ns   = SizeConst (-c)
                              | c == 0    = negSum
                              | otherwise = normSizeExpr (SizeAdd negSum (SizeConst (-c)))
                        in  (posSum, r)
                    | null ps = (SizeConst c, negSum)
                    | otherwise = (normSizeExpr (SizeAdd posSum (SizeConst c)), negSum)
              in  req { sr_lhs = lhs', sr_rhs = rhs' }
          _ -> req

-- Extract type-level operator domain requirements from a numeric IType:
--   TSub a b => a >= b
--   TDiv a b => b >= 1
--   TLog a   => a >= 1
--   TExp a   => a >= 0
iTypeOpReqs :: Position -> IType -> [SizeReq]
iTypeOpReqs pos = go
  where
    go (ITAp (ITCon op _ _) a)
        | op == idTLog =
            let r = [ SizeReq sa (SizeConst 1) pos (SRTypeOp "TLog")
                    | Just ss <- [iTypeToSymSize a]
                    , Just sa <- [symSizeToASize Nothing ss] ]
            in  r ++ go a
        | op == idTExp =
            let r = [ req
                    | Just ss <- [iTypeToSymSize a]
                    , Just sa <- [symSizeToASize Nothing ss]
                    , req <- SizeReq sa (SizeConst 0) pos (SRTypeOp "TExp")
                           : [ SizeReq (SizeConst 62) sa pos (SRTypeOp "TExp")
                             | not (isConcreteSize sa) ] ]
            in  r ++ go a
    go (ITAp (ITAp (ITCon op _ _) a) b)
        | op == idTSub =
            let r = [ SizeReq sa sb pos (SRTypeOp "TSub")
                    | Just ssa <- [iTypeToSymSize a]
                    , Just ssb <- [iTypeToSymSize b]
                    , Just sa <- [symSizeToASize Nothing ssa]
                    , Just sb <- [symSizeToASize Nothing ssb] ]
            in  r ++ go a ++ go b
        | op == idTDiv =
            let r = [ SizeReq sb (SizeConst 1) pos (SRTypeOp "TDiv")
                    | Just ssb <- [iTypeToSymSize b]
                    , Just sb <- [symSizeToASize Nothing ssb] ]
            in  r ++ go a ++ go b
        | otherwise = go a ++ go b
    go (ITAp f a) = go f ++ go a
    go _ = []

-- Extract operator domain requirements from an ASize expression:
--   SizeDiv _ b => b >= 1
--   SizeLog2 a  => a >= 1
--   SizeExp2 a  => a >= 0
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
        : [ SizeReq (SizeConst 62) a pos (SRTypeOp "TExp")
          | not (isConcreteSize a) ]
        ++ go a
    go (SizeMax a b) = go a ++ go b
    go (SizeMin a b) = go a ++ go b

-- Record a SizeReq (sr_lhs >= sr_rhs) against a SizeDomain:
--   - First normalize the inequality (e.g. w - 3 >= 0 -> w >= 3).
--   - If provably contradicted by sd_facts: return Left req'.
--   - If tautologically true on the base KNum >= 0 domain: drop it (Right sd).
--   - Otherwise: record in sd_reqs (even if implied by a proviso, so the
--     exported contract, Verilog defaults, Bluesim validation, and SAT bounds
--     all see it; never mutating sd_facts or sd_bounds).
recordReq :: SizeReq -> SizeDomain -> Either SizeReq SizeDomain
recordReq req0 sd =
    let req = normSizeReq req0
        lhs = aSizeToSymSize (sr_lhs req)
        rhs = aSizeToSymSize (sr_rhs req)
        baseSd = SizeDomain {
                     sd_params   = sd_params sd,
                     sd_paramSet = sd_paramSet sd,
                     sd_bounds   = M.fromList [ (p, itvNonNeg) | p <- sd_params sd ],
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
-- Multiple constant lower bounds on the same expression (e.g. w >= 1 and w >= 3)
-- tighten to the strongest bound (w >= 3); similarly multiple constant upper
-- bounds (e.g. w <= 255 and w <= 15) tighten to the strongest (w <= 15).
-- Finally, any requirement provably implied by the remaining requirements is
-- dropped while preserving the exact set of admissible parameter assignments.
getSizeReqs :: SizeDomain -> [SizeReq]
getSizeReqs sd =
    let raw = reverse (sd_reqs sd)
        -- Prefer user-source positions over Prelude / unknown positions when two
        -- requirements express the exact same numeric bound.
        isUserPos p = isUsefulPosition p && getPositionFile p /= "Prelude.bs"
        preferNew r oldR = isUserPos (sr_pos r) && not (isUserPos (sr_pos oldR))
        -- Split into constant lower bounds (lhs >= c), constant upper bounds
        -- (c >= rhs), and general relational bounds (lhs >= rhs).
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
        loReqs  = map snd (M.elems loMap)
        hiReqs  = map snd (M.elems hiMap)
        genReqs = M.elems genMap
        deduped = L.sortBy (\a b -> compare (sr_lhs a, sr_rhs a) (sr_lhs b, sr_rhs b))
                           (loReqs ++ hiReqs ++ genReqs)
    in  pruneSubsumedReqs (sd_params sd) deduped

-- Sound greedy subsumption pruning: removes a requirement `r` only when the
-- remaining requirements (with non-empty consistent bounds) provably imply `r`.
-- Tests more complex/compound requirements first so simpler parameter bounds
-- are retained when two requirements are mutually equivalent.
pruneSubsumedReqs :: [Id] -> [SizeReq] -> [SizeReq]
pruneSubsumedReqs _      reqs | length reqs <= 1 || length reqs > 128 = reqs
pruneSubsumedReqs params reqs =
    let sdAll = mkSizeDomainFromReqs params reqs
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
                        sdOthers = mkSizeDomainFromReqs params others
                        implied = not (any itvEmpty (M.elems (sd_bounds sdOthers)))
                               && decideCmp sdOthers CmpLE
                                    (aSizeToSymSize (sr_rhs r))
                                    (aSizeToSymSize (sr_lhs r))
                                  == Just True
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
  where
    sizeCost (SizeConst _) = 0
    sizeCost (SizeVar _)   = 1
    sizeCost (SizeAdd a b) = 1 + sizeCost a + sizeCost b
    sizeCost (SizeSub a b) = 1 + sizeCost a + sizeCost b
    sizeCost (SizeMul a b) = 5 + sizeCost a + sizeCost b
    sizeCost (SizeDiv a b) = 8 + sizeCost a + sizeCost b
    sizeCost (SizeLog2 a)  = 8 + sizeCost a
    sizeCost (SizeExp2 a)  = 8 + sizeCost a
    sizeCost (SizeMax a b) = 6 + sizeCost a + sizeCost b
    sizeCost (SizeMin a b) = 6 + sizeCost a + sizeCost b

-- ==============================
-- Satisfiability checking and minimal admissible parameter defaults

-- Three-valued result for SizeDomain satisfiability:
--   SatWitness env    : verified concrete assignment satisfying all facts and reqs
--   UnsatProven bads  : provably unsatisfiable system (empty interval, negative
--                       difference cycle, contradicted req, or exhausted finite box)
--   SatUnknown        : no contradiction proved, no concrete witness found within budget
data SatResult
    = SatWitness !(M.Map Id Integer)
    | UnsatProven ![SizeReq]
    | SatUnknown
    deriving (Eq, Show)

-- Detect contradictions among coupled linear difference constraints using
-- Bellman-Ford negative-cycle detection over nodes {0 = ZERO, 1..n = sd_params}.
-- An edge (u, v, w) encodes x_v - x_u <= w.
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
            let lf = unSymSize diff
                ts = termsLF lf
                varTerms = [ (v, k) | (SAVar v, k) <- ts, S.member v (sd_paramSet sd) ]
            in  case varTerms of
                  [(v, k)] | k /= 0 ->
                      let rest = ssSub diff (ssScale k (ssVar v))
                      in  case (M.lookup v idxMap, evalItv sd rest) of
                            (Just iv, Itv _ (Just h))
                              | k > 0     -> [(iv, 0, -(divC (-h) k))]
                              | otherwise -> [(0, iv, h `div` (-k))]
                            _ -> []
                  [(v1, k1), (v2, k2)] | k1 == -k2 && k1 /= 0 ->
                      let rest = ssSub diff (ssAdd (ssScale k1 (ssVar v1)) (ssScale k2 (ssVar v2)))
                      in  case (M.lookup v1 idxMap, M.lookup v2 idxMap, evalItv sd rest) of
                            (Just iv1, Just iv2, Itv _ (Just h))
                              | k1 > 0    -> [(iv1, iv2, h `div` k1)]
                              | otherwise -> [(iv2, iv1, h `div` (-k1))]
                            _ -> []
                  _ -> []
        factEdges (SFGe l r) = geEdges (ssSub l r)
        factEdges (SFEq l r) = geEdges (ssSub l r) ++ geEdges (ssSub r l)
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

-- Combine sd_facts and sd_reqs and check for provable contradictions via
-- fixed-point interval propagation and Bellman-Ford difference-cycle detection.
checkCombinedDomain :: SizeDomain -> Either [SizeReq] SizeDomain
checkCombinedDomain sd =
    let reqs = getSizeReqs sd
        reqFacts = [ SFGe (aSizeToSymSize (sr_lhs r)) (aSizeToSymSize (sr_rhs r))
                   | r <- reqs ]
        sdAll = propagateFacts (sd { sd_facts = sd_facts sd ++ reqFacts })
        badVar = any itvEmpty (M.elems (sd_bounds sdAll))
        badCycle = not badVar && hasLinearDiffCycle sdAll
        badReq = [ r | r <- reqs
                 , decideCmp sdAll CmpLE (aSizeToSymSize (sr_rhs r)) (aSizeToSymSize (sr_lhs r)) == Just False ]
    in  if badVar || badCycle || not (null badReq)
        then Left (if null badReq then reqs else badReq)
        else Right sdAll

-- Solve a SizeDomain for a verified minimal admissible assignment of its size
-- parameters (used for satisfiability checking and Verilog parameter defaults).
-- Every SatWitness returned is verified against all sd_facts and sd_reqs.
solveSizeDomain :: SizeDomain -> SatResult
solveSizeDomain sd =
    case checkCombinedDomain sd of
      Left bads -> UnsatProven bads
      Right sdAll ->
          let params = sd_params sdAll
              bounds = sd_bounds sdAll
              loOf p = case M.lookup p bounds of
                         Just (Itv (Just l) _) -> max 0 l
                         _                     -> 0
              hiOf p = case M.lookup p bounds of
                         Just (Itv _ h) -> h
                         _              -> Nothing
              -- Prefer 1 over 0 when unconstrained so standalone Verilog defaults
              -- avoid 0-bit declarations whenever 1 is admissible.
              initVal p =
                  let lo = loOf p
                  in  if lo == 0 && maybe True (>= 1) (hiOf p)
                      then 1
                      else lo
              env0 = M.fromList [ (p, initVal p) | p <- params ]
              envZero = M.fromList [ (p, loOf p) | p <- params ]
              facts = sd_facts sdAll
              reqs  = getSizeReqs sd
              checkFact env (SFGe l r) =
                  case (evalSymSize env l, evalSymSize env r) of
                    (Right vl, Right vr) -> vl >= vr
                    _                    -> False
              checkFact env (SFEq l r) =
                  case (evalSymSize env l, evalSymSize env r) of
                    (Right vl, Right vr) -> vl == vr
                    _                    -> False
              inBoundsAll env =
                  all (\p -> let v = M.findWithDefault (-1) p env
                             in  v >= 0 && v < maxSymSizeBound) params
              checkAll env =
                  inBoundsAll env &&
                  all (checkFact env) facts &&
                  null (checkSizeReqsConcrete env reqs)
          in  if checkAll env0
              then SatWitness env0
              else if checkAll envZero
              then SatWitness envZero
              else case repairEnv sdAll bounds facts reqs checkAll env0 of
                     Just env' -> SatWitness env'
                     Nothing ->
                       case repairEnv sdAll bounds facts reqs checkAll envZero of
                         Just env' -> SatWitness env'
                         Nothing -> boundedSearch params bounds reqs checkAll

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
        valsFor (lo, Just hi) =
            let base = [lo .. hi]
            in  if lo == 0 && hi >= 1 then 1 : 0 : [2 .. hi] else base
        valsFor (lo, Nothing) =
            let hi = lo + 16
            in  if lo == 0 then 1 : 0 : [2 .. hi] else [lo .. hi]
        -- Enumerate assignments in deterministic sd_params order with a hard step budget.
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
    in  if allFinite && boxSize <= maxExhaustiveBox
        then case search (fromInteger boxSize + 1) M.empty doms of
               (Just sol, _) -> SatWitness sol
               (Nothing,  _) -> UnsatProven reqs
        else case search maxProbeSteps M.empty doms of
               (Just sol, _) -> SatWitness sol
               (Nothing,  _) -> SatUnknown

-- Greedy bounded repair for coupled linear and non-linear constraints:
-- repeatedly picks the first violated fact/req and nudges a variable appearing in
-- it within its [lo, hi] interval, always in deterministic sd_params order.
repairEnv :: SizeDomain
          -> M.Map Id Itv
          -> [SizeFact]
          -> [SizeReq]
          -> (M.Map Id Integer -> Bool)
          -> M.Map Id Integer
          -> Maybe (M.Map Id Integer)
repairEnv sd bounds facts reqs checkAll env0 = go (64 :: Int) env0
  where
    params = sd_params sd

    inBounds p v =
        v >= 0 && v < maxSymSizeBound &&
        case M.lookup p bounds of
          Just (Itv ml mh) -> maybe True (v >=) ml && maybe True (v <=) mh
          Nothing          -> True

    allFacts = facts ++ [ SFGe (aSizeToSymSize (sr_lhs r)) (aSizeToSymSize (sr_rhs r)) | r <- reqs ]

    factDeficit env (SFGe l r) =
        case evalSymSize env (ssSub l r) of
          Right d -> Right (if d < 0 then -d else 0)
          Left _  -> Left ()
    factDeficit env (SFEq l r) =
        case evalSymSize env (ssSub l r) of
          Right d -> Right (abs d)
          Left _  -> Left ()

    improvesFact env env' f =
        case (factDeficit env f, factDeficit env' f) of
          (Left (), Right _)  -> True
          (Right d0, Right d1) -> d1 < d0
          _                   -> False

    go 0 env = if checkAll env then Just env else Nothing
    go n env
      | checkAll env = Just env
      | otherwise =
          case firstViolated env allFacts of
            Nothing -> if checkAll env then Just env else Nothing
            Just f ->
              case nudge env f of
                Just env' | env' /= env && improvesFact env env' f -> go (n - 1) env'
                _                                                  -> Nothing

    firstViolated _   []     = Nothing
    firstViolated env (f:fs) =
        let ok = case f of
                   SFGe l r -> case (evalSymSize env l, evalSymSize env r) of
                                 (Right vl, Right vr) -> vl >= vr
                                 _                    -> False
                   SFEq l r -> case (evalSymSize env l, evalSymSize env r) of
                                 (Right vl, Right vr) -> vl == vr
                                 _                    -> False
        in  if ok then firstViolated env fs else Just f

    nudge env (SFGe l r) =
        let diff = ssSub l r
        in  case evalSymSize env diff of
              Right d | d < 0 ->
                  case nudgeLin env diff (-d) of
                    Just env' -> Just env'
                    Nothing   -> nudgeNonlin (4 :: Int) env diff (-d)
              Left (SizeEvalLogNonPos _ _) -> bumpAnyVar env (symSizeVars l)
              Left (SizeEvalDivByZero _)   -> bumpAnyVar env (symSizeVars l)
              _ -> Nothing
    nudge env (SFEq l r) =
        let diff = ssSub l r
        in  case evalSymSize env diff of
              Right d | d < 0 ->
                  case nudgeLin env diff (-d) of
                    Just env' -> Just env'
                    Nothing   -> nudgeNonlin (4 :: Int) env diff (-d)
                      | d > 0 ->
                  case nudgeLin env (ssNeg diff) d of
                    Just env' -> Just env'
                    Nothing   -> nudgeNonlin (4 :: Int) env (ssNeg diff) d
              Left (SizeEvalLogNonPos _ _) -> bumpAnyVar env (S.union (symSizeVars l) (symSizeVars r))
              Left (SizeEvalDivByZero _)   -> bumpAnyVar env (S.union (symSizeVars l) (symSizeVars r))
              _ -> Nothing

    -- Increase `diff` by at least `need > 0` by adjusting one linear variable
    -- in deterministic sd_params order.
    nudgeLin env diff need =
        let coeffMap = M.fromList [ (v, k) | (SAVar v, k) <- termsLF (unSymSize diff)
                                           , S.member v (sd_paramSet sd) ]
            cands = [ (v, k) | v <- params, Just k <- [M.lookup v coeffMap] ]
            tryCand [] = Nothing
            tryCand ((v, k):rest) =
                let cur = M.findWithDefault 0 v env
                    nxt | k > 0     = cur + divC need k
                        | otherwise = cur - divC need (-k)
                in  if inBounds v nxt
                    then Just (M.insert v nxt env)
                    else tryCand rest
        in  tryCand cands

    -- Increase `expr` by at least `need > 0` by nudging through nonlinear atoms.
    nudgeNonlin 0 _ _ _ = Nothing
    nudgeNonlin depth env expr need =
        firstJust [ nudgeAtom (depth - 1) env atom (k > 0) (divC need (abs k))
                  | (atom, k) <- termsLF (unSymSize expr), k /= 0 ]

    nudgeExpr d env expr wantInc amt
      | amt <= 0  = Nothing
      | wantInc   =
          case nudgeLin env expr amt of
            Just env' -> Just env'
            Nothing   -> nudgeNonlin d env expr amt
      | otherwise =
          case nudgeLin env (ssNeg expr) amt of
            Just env' -> Just env'
            Nothing   -> nudgeNonlin d env (ssNeg expr) amt

    nudgeAtom _ env (SAVar v) wantInc amt =
        let cur = M.findWithDefault 0 v env
            nxt = if wantInc then cur + amt else cur - amt
        in  if S.member v (sd_paramSet sd) && inBounds v nxt
            then Just (M.insert v nxt env)
            else Nothing
    nudgeAtom d env (SAMul a b) True amt =
        case (evalSymSize env a, evalSymSize env b) of
          (Right va, Right vb) | va >= 0 && vb >= 0 ->
              let stepA = if vb > 0 then divC amt vb else 1
                  stepB = if va > 0 then divC amt va else 1
              in  firstJust [ if vb == 0 then nudgeExpr d env b True 1 else nudgeExpr d env a True stepA
                            , if va == 0 then nudgeExpr d env a True 1 else nudgeExpr d env b True stepB ]
          _ -> Nothing
    nudgeAtom d env (SAMul a b) False amt =
        case (evalSymSize env a, evalSymSize env b) of
          (Right va, Right vb) | va >= 0 && vb >= 0 ->
              let stepA = if vb > 0 then divC amt vb else 1
                  stepB = if va > 0 then divC amt va else 1
              in  firstJust [ nudgeExpr d env a False stepA
                            , nudgeExpr d env b False stepB ]
          _ -> Nothing
    nudgeAtom d env (SAMax a b) True amt =
        case (evalSymSize env a, evalSymSize env b) of
          (Right va, Right vb) ->
              let target = max va vb + amt
              in  firstJust [ nudgeExpr d env a True (target - va)
                            , nudgeExpr d env b True (target - vb) ]
          _ -> Nothing
    nudgeAtom d env (SAMax a b) False amt =
        case (evalSymSize env a, evalSymSize env b) of
          (Right va, Right vb) ->
              let target = max va vb - amt
              in  firstJust [ if va > target then nudgeExpr d env a False (va - target) else Nothing
                            , if vb > target then nudgeExpr d env b False (vb - target) else Nothing ]
          _ -> Nothing
    nudgeAtom d env (SAMin a b) True amt =
        case (evalSymSize env a, evalSymSize env b) of
          (Right va, Right vb) ->
              let target = min va vb + amt
              in  firstJust [ if va < target then nudgeExpr d env a True (target - va) else Nothing
                            , if vb < target then nudgeExpr d env b True (target - vb) else Nothing ]
          _ -> Nothing
    nudgeAtom d env (SAMin a b) False amt =
        case (evalSymSize env a, evalSymSize env b) of
          (Right va, Right vb) ->
              let target = min va vb - amt
              in  firstJust [ nudgeExpr d env a False (va - target)
                            , nudgeExpr d env b False (vb - target) ]
          _ -> Nothing
    nudgeAtom d env (SAExp2 a) True amt =
        case evalSymSize env a of
          Right va | va >= 0 && va <= 62 ->
              let targetExp = log2 ((2 ^ va) + amt)
              in  nudgeExpr d env a True (max 1 (targetExp - va))
          _ -> Nothing
    nudgeAtom d env (SAExp2 a) False _ =
        nudgeExpr d env a False 1
    nudgeAtom d env (SALog2 a) True amt =
        case evalSymSize env a of
          Right va | va >= 1 ->
              let curLog = log2 va
                  targetLog = min maxItvExp (curLog + amt)
                  targetA = (2 ^ (targetLog - 1)) + 1
              in  nudgeExpr d env a True (max 1 (targetA - va))
          _ -> Nothing
    nudgeAtom d env (SALog2 a) False _ =
        nudgeExpr d env a False 1
    nudgeAtom d env (SACDiv a b) True amt =
        case (evalSymSize env a, evalSymSize env b) of
          (Right _, Right vb) | vb >= 1 ->
              firstJust [ nudgeExpr d env a True (amt * vb)
                        , if vb > 1 then nudgeExpr d env b False 1 else Nothing ]
          _ -> Nothing
    nudgeAtom d env (SACDiv a b) False amt =
        case (evalSymSize env a, evalSymSize env b) of
          (Right _, Right vb) | vb >= 1 ->
              firstJust [ nudgeExpr d env a False (amt * vb)
                        , nudgeExpr d env b True 1 ]
          _ -> Nothing
    nudgeAtom _ _ _ _ _ = Nothing

    firstJust []           = Nothing
    firstJust (Just x : _) = Just x
    firstJust (Nothing:xs) = firstJust xs

    bumpAnyVar env vs =
        case [ (v, cur + 1) | v <- params
                            , S.member v vs
                            , let cur = M.findWithDefault 0 v env
                            , inBounds v (cur + 1) ] of
          ((v, nxt):_) -> Just (M.insert v nxt env)
          []           -> Nothing

-- ==============================
-- Lower bound helper (used by SAT abstraction)

sizeLowerBound :: SizeDomain -> ASize -> Integer
sizeLowerBound sd s =
    case evalItv sd (aSizeToSymSize s) of
      Itv (Just lo) _ -> max 0 lo
      _               -> 0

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
-- substituting the parent's symbolic size arguments. Returns Left on the first
-- requirement provably contradicted by the parent's facts.
propagateSizeReqs :: Position
                  -> String
                  -> M.Map Id ASize
                  -> [SizeReq]
                  -> SizeDomain
                  -> Either SizeReq SizeDomain
propagateSizeReqs instPos childName substMap reqs sd0 =
    L.foldl' step (Right sd0) reqs
  where
    step (Left err) _ = Left err
    step (Right sd) req =
        let lhs' = substSizeExpr substMap (sr_lhs req)
            rhs' = substSizeExpr substMap (sr_rhs req)
            req' = SizeReq {
                       sr_lhs    = lhs',
                       sr_rhs    = rhs',
                       sr_pos    = instPos,
                       sr_reason = SRChildReq childName (sr_reason req)
                   }
        in  recordReq req' sd

-- Variant keyed by parameter base name (for VModInfo SizeParam VName lookups).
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
    in  propagateSizeReqs instPos childName idSubst reqs sd0

-- ==============================
-- Symbolic integer lowering width planning (shared by IExpand and AConv)

-- Plan the concrete evaluation bit width for a non-modular SymSize operation
-- with operands `xs` targeting `targetSz`.
--   * Bounded operands use the exact width required by their interval (at least
--     max 32 targetBits).
--   * Unbounded operands use max 64 targetBits and emit exact SRIntermWidth
--     requirements ensuring no silent intermediate overflow.
--   * If an unbounded operand cannot be converted to ASize (so no contract can
--     guard against overflow), returns Nothing.
planNonModOpWidth :: SizeDomain -> Position -> ASize -> Bool -> [SymSize]
                  -> Maybe (Integer, [SizeReq])
planNonModOpWidth sd pos targetSz needSigned xs = do
    let minW = case targetSz of
                 SizeConst k | k > 32 -> k
                 _                    -> 32
        defaultUnboundedW = max 64 minW
        widthOf x =
            case evalItv sd x of
              Itv (Just lo) (Just hi) ->
                  let reqW
                        | needSigned = 1 + log2 (max (abs lo) (abs hi) + 1)
                        | otherwise  = if hi <= 0 then 1 else log2 (hi + 1)
                  in  Just (max minW reqW, False)
              _ -> do
                  _ <- symSizeToASize (Just sd) x
                  Just (defaultUnboundedW, True)
    widths <- mapM widthOf xs
    let w = maximum (minW : map fst widths)
        mkReqs (x, isUnbounded)
          | not isUnbounded = Just []
          | otherwise = do
              sz <- symSizeToASize (Just sd) x
              if needSigned
                then let lim = (1 `shiftL` fromInteger (w - 1)) - 1
                     in  Just [ SizeReq sz (SizeConst (-lim)) pos (SRIntermWidth w)
                              , SizeReq (SizeConst lim) sz pos (SRIntermWidth w)
                              ]
                else let lim = (1 `shiftL` fromInteger w) - 1
                     in  Just [ SizeReq (SizeConst lim) sz pos (SRIntermWidth w) ]
    reqLists <- mapM mkReqs (zip xs (map snd widths))
    Just (w, concat reqLists)

-- Plan the evaluation width for a shift count (SAExp2 exponent).
-- Keeps routine shift counts at 32 bits with an explicit upper bound when unbounded.
planShiftCountWidth :: SizeDomain -> Position -> SymSize -> Maybe (Integer, [SizeReq])
planShiftCountWidth sd pos e =
    case evalItv sd e of
      Itv (Just _) (Just hi) ->
          let reqW = if hi <= 0 then 1 else log2 (hi + 1)
          in  Just (max 32 reqW, [])
      _ -> do
          sz <- symSizeToASize (Just sd) e
          let lim = (1 `shiftL` (32 :: Int)) - 1
          Just (32, [SizeReq (SizeConst lim) sz pos (SRIntermWidth 32)])

-- Collect all intermediate-width SizeReqs needed to soundly lower `ss` into
-- `targetSz`. Returns Nothing if any non-modular intermediate cannot be proved
-- or constrained against overflow.
symSizeIntermReqs :: SizeDomain -> Position -> ASize -> SymSize -> Maybe [SizeReq]
symSizeIntermReqs sd pos = go
  where
    isNonNeg x = case evalItv sd x of { Itv (Just lo) _ -> lo >= 0; _ -> False }
    isPos    x = case evalItv sd x of { Itv (Just lo) _ -> lo >= 1; _ -> False }

    go dstSz (SymSize lf) =
        concat <$> mapM (goAtom dstSz . fst) (termsLF lf)

    goAtom _     (SAVar _)    = Just []
    goAtom dstSz (SAMul a b)  = (++) <$> go dstSz a <*> go dstSz b
    goAtom dstSz (SACDiv a b) = do
        let num = ssAdd (ssAdd a b) (ssConst (-1))
        (w, rs) <- planNonModOpWidth sd pos dstSz False [num, b]
        rs1 <- go (SizeConst w) num
        rs2 <- go (SizeConst w) b
        Just (rs ++ rs1 ++ rs2)
    goAtom dstSz (SAQuot a b) = goDivOp dstSz a b
    goAtom dstSz (SARem a b)  = goDivOp dstSz a b
    goAtom dstSz (SADiv a b)  = goDivOp dstSz a b
    goAtom dstSz (SAMod a b)  = goDivOp dstSz a b
    goAtom dstSz (SALog2 a)   = do
        (w, rs) <- planNonModOpWidth sd pos dstSz False [a]
        rs1 <- go (SizeConst w) a
        Just (rs ++ rs1)
    goAtom _     (SAExp2 a)   = do
        (sw, rs) <- planShiftCountWidth sd pos a
        rs1 <- go (SizeConst sw) a
        Just (rs ++ rs1)
    goAtom dstSz (SAMax a b)  = goMinMaxOp dstSz a b
    goAtom dstSz (SAMin a b)  = goMinMaxOp dstSz a b

    goDivOp dstSz a b = do
        let needSigned = not (isNonNeg a && isPos b)
        (w, rs) <- planNonModOpWidth sd pos dstSz needSigned [a, b]
        rs1 <- go (SizeConst w) a
        rs2 <- go (SizeConst w) b
        Just (rs ++ rs1 ++ rs2)

    goMinMaxOp dstSz a b = do
        let needSigned = not (isNonNeg a && isNonNeg b)
        (w, rs) <- planNonModOpWidth sd pos dstSz needSigned [a, b]
        rs1 <- go (SizeConst w) a
        rs2 <- go (SizeConst w) b
        Just (rs ++ rs1 ++ rs2)
