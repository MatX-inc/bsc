{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveDataTypeable #-}
module ASize (
    ASize(..),
    IntDivKind(..),
    intDivKindName,
    hasSizeIDiv,
    isConcreteSize,
    concreteSize,
    instantiatedSize,
    SizeRel(..),
    compareSize,
    normSizeExpr,
    expandSizeMul,
    sizeAlgEq,
    toSizeLin,
    toSizeLinShallow,
    fromSizeLin,
    maxConcreteExp,
    sizeDiv,
    sizeIDiv,
    sizeLog2,
    sizeExp2,
    sizeMax,
    sizeMin,
    sizeDivNumerator,
    substSizeExpr,
    freeSizeVars,
    SizeEvalError(..),
    evalSizeConcrete,
    LitKind(..),
    litKindName,
    minBits,
    litKindRange,
    SizeReason(..),
    SizeReq(..),
    SizeFact(..),
    ppSizeReqCond,
    showSizeReqCond,
    ppSizeReason,
    showASizeCanon,
    showSizeReqCondCanon,
    ppSizeReasonCanon,
    isNonZeroReq
) where

#if defined(__GLASGOW_HASKELL__) && (__GLASGOW_HASKELL__ >= 804)
import Prelude hiding ((<>))
#endif

import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Generics as Generic

import Classic (isClassic)
import Eval (NFData(..), rnf2, rnf4)
import ErrorUtil (internalError)
import Id (Id, cmpIdDet)
import IdPrint ()
import LinForm (LinForm(..), constLF, atomLF, addLF, subLF, scaleLF,
                isConstLF, termsLF, constPartLF, normMaxMin)
import PPrint
import Position (Position(..))
import FStringCompat (getFString)
import Util (itos, divC, log2)

-- Bit-width and array-length expressions in ASyntax and VModInfo.
-- Concrete widths use SizeConst; size-parameterized modules carry symbolic
-- expressions over module size parameters (SizeVar) and type-level numeric
-- operators (SizeAdd, SizeSub, SizeMul, SizeDiv, SizeLog2, SizeExp2, SizeMax,
-- SizeMin).
--
-- Algebraic operations (+, -, *) and the smart constructors (sizeDiv, sizeLog2,
-- sizeExp2, sizeMax, sizeMin) normalize via normSizeExpr so that equal linear
-- combinations (e.g. (w + 1) - 1 and w) and reassociated/dominated max/min
-- expressions compare equal under (==).
--
-- The Ord instance is a deterministic structural ordering (comparing SizeVar
-- by base and qualifier name rather than intern order) for Map/Set keys and
-- canonical term ordering; it is NOT semantic numeric ordering. Use compareSize
-- (or SizeDomain for proviso-aware reasoning) for semantic comparisons.
-- Integer division/remainder flavor for value-level `Integer` expressions.
data IntDivKind
    = IDiv   -- floored division toward -infinity (BSV/Haskell `div`)
    | IMod   -- floored modulus matching `div` (BSV/Haskell `mod`)
    | IQuot  -- truncated division toward 0 (BSV/Haskell `quot` / `/`)
    | IRem   -- truncated remainder matching `quot` (BSV/Haskell `rem` / `%`)
    deriving (Eq, Ord, Show, Generic.Data)

instance NFData IntDivKind where
    rnf IDiv  = ()
    rnf IMod  = ()
    rnf IQuot = ()
    rnf IRem  = ()

intDivKindName :: IntDivKind -> String
intDivKindName IDiv  = "div"
intDivKindName IMod  = "mod"
intDivKindName IQuot = "quot"
intDivKindName IRem  = "rem"

data ASize
    = SizeConst !Integer
    | SizeVar   !Id
    | SizeAdd   !ASize !ASize
    | SizeSub   !ASize !ASize
    | SizeMul   !ASize !ASize
    | SizeDiv   !ASize !ASize
    | SizeLog2  !ASize
    | SizeExp2  !ASize
    | SizeMax   !ASize !ASize
    | SizeMin   !ASize !ASize
    | SizeIDiv  !IntDivKind !ASize !ASize
    deriving (Eq, Show, Generic.Data)

sizeTag :: ASize -> Int
sizeTag (SizeConst _)    = 0
sizeTag (SizeVar _)      = 1
sizeTag (SizeAdd _ _)    = 2
sizeTag (SizeSub _ _)    = 3
sizeTag (SizeMul _ _)    = 4
sizeTag (SizeDiv _ _)    = 5
sizeTag (SizeLog2 _)     = 6
sizeTag (SizeExp2 _)     = 7
sizeTag (SizeMax _ _)    = 8
sizeTag (SizeMin _ _)    = 9
sizeTag (SizeIDiv _ _ _) = 10

cmpASize :: ASize -> ASize -> Ordering
cmpASize (SizeConst a) (SizeConst b) = compare a b
cmpASize (SizeVar a)   (SizeVar b)   = cmpIdDet a b
cmpASize (SizeAdd a1 b1) (SizeAdd a2 b2) =
    case cmpASize a1 a2 of { EQ -> cmpASize b1 b2; o -> o }
cmpASize (SizeSub a1 b1) (SizeSub a2 b2) =
    case cmpASize a1 a2 of { EQ -> cmpASize b1 b2; o -> o }
cmpASize (SizeMul a1 b1) (SizeMul a2 b2) =
    case cmpASize a1 a2 of { EQ -> cmpASize b1 b2; o -> o }
cmpASize (SizeDiv a1 b1) (SizeDiv a2 b2) =
    case cmpASize a1 a2 of { EQ -> cmpASize b1 b2; o -> o }
cmpASize (SizeLog2 a)  (SizeLog2 b)  = cmpASize a b
cmpASize (SizeExp2 a)  (SizeExp2 b)  = cmpASize a b
cmpASize (SizeMax a1 b1) (SizeMax a2 b2) =
    case cmpASize a1 a2 of { EQ -> cmpASize b1 b2; o -> o }
cmpASize (SizeMin a1 b1) (SizeMin a2 b2) =
    case cmpASize a1 a2 of { EQ -> cmpASize b1 b2; o -> o }
cmpASize (SizeIDiv k1 a1 b1) (SizeIDiv k2 a2 b2) =
    case compare k1 k2 of
      EQ -> case cmpASize a1 a2 of { EQ -> cmpASize b1 b2; o -> o }
      o  -> o
cmpASize a b = compare (sizeTag a) (sizeTag b)

instance Ord ASize where
    compare = cmpASize

instance NFData ASize where
    rnf (SizeConst n)    = rnf n
    rnf (SizeVar v)      = rnf v
    rnf (SizeAdd a b)    = rnf2 a b
    rnf (SizeSub a b)    = rnf2 a b
    rnf (SizeMul a b)    = rnf2 a b
    rnf (SizeDiv a b)    = rnf2 a b
    rnf (SizeLog2 a)     = rnf a
    rnf (SizeExp2 a)     = rnf a
    rnf (SizeMax a b)    = rnf2 a b
    rnf (SizeMin a b)    = rnf2 a b
    rnf (SizeIDiv k a b) = rnf k `seq` rnf2 a b

instance Num ASize where
    a + b                = normSizeExpr (SizeAdd a b)
    a - b                = normSizeExpr (SizeSub a b)
    a * b                = normSizeExpr (SizeMul a b)
    negate (SizeConst n) = SizeConst (negate n)
    negate a             = normSizeExpr (SizeSub (SizeConst 0) a)
    abs (SizeConst n)    = SizeConst (abs n)
    abs s                = internalError ("ASize.abs: symbolic ASize: " ++ ppReadable s)
    signum (SizeConst n) = SizeConst (signum n)
    signum s             = internalError ("ASize.signum: symbolic ASize: " ++ ppReadable s)
    fromInteger n        = SizeConst n

ppASizeWith :: Bool -> PDetail -> Int -> ASize -> Doc
ppASizeWith _       _ _ (SizeConst n) = text (itos n)
ppASizeWith _       d p (SizeVar v)   = pPrint d p v
ppASizeWith classic d p (SizeAdd a b) = pparen (p > 6) (ppASizeWith classic d 6 a <+> text "+" <+> ppASizeWith classic d 7 b)
ppASizeWith classic d p (SizeSub a b) = pparen (p > 6) (ppASizeWith classic d 6 a <+> text "-" <+> ppASizeWith classic d 7 b)
ppASizeWith classic d p (SizeMul a b) = pparen (p > 7) (ppASizeWith classic d 7 a <+> text "*" <+> ppASizeWith classic d 8 b)
ppASizeWith classic d p (SizeDiv a b)
    | classic   = pparen (p > 9) (text "TDiv" <+> ppASizeWith classic d 10 a <+> ppASizeWith classic d 10 b)
    | otherwise = text "TDiv#(" <> ppASizeWith classic d 0 a <> text ", " <> ppASizeWith classic d 0 b <> text ")"
ppASizeWith classic d p (SizeLog2 a)
    | classic   = pparen (p > 9) (text "TLog" <+> ppASizeWith classic d 10 a)
    | otherwise = text "TLog#(" <> ppASizeWith classic d 0 a <> text ")"
ppASizeWith classic d p (SizeExp2 a)
    | classic   = pparen (p > 9) (text "TExp" <+> ppASizeWith classic d 10 a)
    | otherwise = text "TExp#(" <> ppASizeWith classic d 0 a <> text ")"
ppASizeWith classic d p (SizeMax a b)
    | classic   = pparen (p > 9) (text "TMax" <+> ppASizeWith classic d 10 a <+> ppASizeWith classic d 10 b)
    | otherwise = text "TMax#(" <> ppASizeWith classic d 0 a <> text ", " <> ppASizeWith classic d 0 b <> text ")"
ppASizeWith classic d p (SizeMin a b)
    | classic   = pparen (p > 9) (text "TMin" <+> ppASizeWith classic d 10 a <+> ppASizeWith classic d 10 b)
    | otherwise = text "TMin#(" <> ppASizeWith classic d 0 a <> text ", " <> ppASizeWith classic d 0 b <> text ")"
ppASizeWith classic d p (SizeIDiv k a b) =
    case k of
      IQuot -> pparen (p > 7) (ppASizeWith classic d 7 a <+> text "/" <+> ppASizeWith classic d 8 b)
      IRem  -> pparen (p > 7) (ppASizeWith classic d 7 a <+> text "%" <+> ppASizeWith classic d 8 b)
      IDiv  | classic   -> pparen (p > 9) (text "div" <+> ppASizeWith classic d 10 a <+> ppASizeWith classic d 10 b)
            | otherwise -> text "div(" <> ppASizeWith classic d 0 a <> text ", " <> ppASizeWith classic d 0 b <> text ")"
      IMod  | classic   -> pparen (p > 9) (text "mod" <+> ppASizeWith classic d 10 a <+> ppASizeWith classic d 10 b)
            | otherwise -> text "mod(" <> ppASizeWith classic d 0 a <> text ", " <> ppASizeWith classic d 0 b <> text ")"

instance PPrint ASize where
    pPrint = ppASizeWith (isClassic())

-- Render an ASize in syntax-independent canonical BSV spelling (never reading
-- process-wide isClassic()), for deterministic generated Verilog comments.
showASizeCanon :: ASize -> String
showASizeCanon sz =
    case reverse (pretty 100000 100000 (ppASizeWith False PDReadable 0 sz)) of
      ('\n':rs) -> reverse rs
      rs        -> reverse rs

hasSizeIDiv :: ASize -> Bool
hasSizeIDiv (SizeIDiv _ _ _) = True
hasSizeIDiv (SizeAdd a b)    = hasSizeIDiv a || hasSizeIDiv b
hasSizeIDiv (SizeSub a b)    = hasSizeIDiv a || hasSizeIDiv b
hasSizeIDiv (SizeMul a b)    = hasSizeIDiv a || hasSizeIDiv b
hasSizeIDiv (SizeDiv a b)    = hasSizeIDiv a || hasSizeIDiv b
hasSizeIDiv (SizeLog2 a)     = hasSizeIDiv a
hasSizeIDiv (SizeExp2 a)     = hasSizeIDiv a
hasSizeIDiv (SizeMax a b)    = hasSizeIDiv a || hasSizeIDiv b
hasSizeIDiv (SizeMin a b)    = hasSizeIDiv a || hasSizeIDiv b
hasSizeIDiv _                = False

-- ----------
-- Total size queries and post-instantiation assertions

isConcreteSize :: ASize -> Bool
isConcreteSize (SizeConst _) = True
isConcreteSize _             = False

concreteSize :: ASize -> Maybe Integer
concreteSize (SizeConst n) = Just n
concreteSize _             = Nothing

-- Assert that a size has already been instantiated to a concrete integer.
-- Use only in passes that run strictly after specialization (e.g., Bluesim C++
-- code generation after SimExpand). Passes that may encounter symbolic sizes
-- must use concreteSize or compareSize instead.
instantiatedSize :: String -> ASize -> Integer
instantiatedSize _      (SizeConst n) = n
instantiatedSize caller s =
    internalError (caller ++ ": unexpected symbolic ASize after instantiation: " ++ ppReadable s)

data SizeRel
    = SizeLT
    | SizeEQ
    | SizeGT
    | SizeUnknown
    deriving (Eq, Ord, Show)

-- Algebraically compare two sizes by normalizing their difference.
compareSize :: ASize -> ASize -> SizeRel
compareSize a b =
    case normSizeExpr (SizeSub a b) of
      SizeConst d
          | d < 0     -> SizeLT
          | d == 0    -> SizeEQ
          | otherwise -> SizeGT
      _ -> SizeUnknown

-- ----------
-- Normalization and smart constructors

flattenMul :: ASize -> (Integer, [ASize])
flattenMul = go (1, [])
  where
    go (k, fs) (SizeMul a b) =
        let (k1, fs1) = go (k, fs) a
        in  go (k1, fs1) b
    go (k, fs) (SizeConst n) = (k * n, fs)
    go (k, fs) x             = (k, x : fs)

toSizeLin :: ASize -> LinForm ASize
toSizeLin (SizeConst n) = constLF n
toSizeLin (SizeAdd a b) = addLF (toSizeLin a) (toSizeLin b)
toSizeLin (SizeSub a b) = subLF (toSizeLin a) (toSizeLin b)
toSizeLin (SizeMul a b) =
    let (k1, fs1) = flattenMul (normSizeExpr a)
        (k2, fs2) = flattenMul (normSizeExpr b)
        k = k1 * k2
    in  if k == 0
          then constLF 0
          else case L.sort (fs1 ++ fs2) of
                 []     -> constLF k
                 [x]    -> scaleLF k (toSizeLin x)
                 (x:xs) -> scaleLF k (atomLF (L.foldl' SizeMul x xs))
toSizeLin s =
    case normSizeAtom s of
      SizeConst n -> constLF n
      s'          -> atomLF s'

flattenMax :: ASize -> [ASize]
flattenMax s = go s []
  where
    go (SizeMax a b) acc = go a (go b acc)
    go x             acc = x : acc

flattenMin :: ASize -> [ASize]
flattenMin s = go s []
  where
    go (SizeMin a b) acc = go a (go b acc)
    go x             acc = x : acc

-- Linearize an already-normalized ASize without re-normalizing nonlinear
-- atoms (SizeMax, SizeMin, SizeDiv, SizeLog2, SizeExp2, SizeMul), avoiding
-- exponential re-traversal on alternating TMax/TMin nests.
toSizeLinShallow :: ASize -> LinForm ASize
toSizeLinShallow (SizeConst n) = constLF n
toSizeLinShallow (SizeAdd a b) = addLF (toSizeLinShallow a) (toSizeLinShallow b)
toSizeLinShallow (SizeSub a b) = subLF (toSizeLinShallow a) (toSizeLinShallow b)
toSizeLinShallow (SizeMul (SizeConst k) b) = scaleLF k (toSizeLinShallow b)
toSizeLinShallow (SizeMul a (SizeConst k)) = scaleLF k (toSizeLinShallow a)
toSizeLinShallow s = atomLF s

normSizeAtom :: ASize -> ASize
normSizeAtom s@(SizeConst _) = s
normSizeAtom s@(SizeVar _)   = s
normSizeAtom (SizeDiv a b) =
    case (normSizeExpr a, normSizeExpr b) of
      (SizeConst x, SizeConst y) | y > 0 -> SizeConst (divC x y)
      (x, SizeConst 1)                   -> x
      (a', b')                           -> SizeDiv a' b'
normSizeAtom (SizeLog2 a) =
    case normSizeExpr a of
      SizeConst x | x > 0 -> SizeConst (log2 x)
      SizeExp2 x -> case x of
                      SizeConst n | n < 0 -> SizeLog2 (SizeExp2 x)
                      _                   -> x
      a'                  -> SizeLog2 a'
normSizeAtom (SizeExp2 a) =
    case normSizeExpr a of
      SizeConst x | x >= 0 && x <= maxConcreteExp -> SizeConst (2 ^ x)
      a'                                          -> SizeExp2 a'
normSizeAtom (SizeMax a b) =
    normMaxMin True flattenMax toSizeLinShallow compare SizeMax (normSizeExpr a) (normSizeExpr b)
normSizeAtom (SizeMin a b) =
    normMaxMin False flattenMin toSizeLinShallow compare SizeMin (normSizeExpr a) (normSizeExpr b)
normSizeAtom (SizeIDiv k a b) =
    case (normSizeExpr a, normSizeExpr b) of
      (SizeConst x, SizeConst y) | y /= 0 ->
          SizeConst $ case k of
                        IDiv  -> x `div` y
                        IMod  -> x `mod` y
                        IQuot -> x `quot` y
                        IRem  -> x `rem` y
      (x, SizeConst 1) ->
          case k of { IDiv -> x; IQuot -> x; IMod -> SizeConst 0; IRem -> SizeConst 0 }
      (x, SizeConst (-1)) ->
          case k of
            IDiv  -> normSizeExpr (SizeSub (SizeConst 0) x)
            IQuot -> normSizeExpr (SizeSub (SizeConst 0) x)
            IMod  -> SizeConst 0
            IRem  -> SizeConst 0
      (a', b') -> SizeIDiv k a' b'
normSizeAtom s = normSizeExpr s

fromSizeLin :: LinForm ASize -> ASize
fromSizeLin lf
    | isConstLF lf = SizeConst (constPartLF lf)
    | otherwise =
        let c = constPartLF lf
            ts = termsLF lf
            mkTerm a 1 = a
            mkTerm a k = SizeMul (SizeConst k) a
            posAtoms = [ mkTerm a k | (a, k) <- ts, k > 0 ]
            negAtoms = [ mkTerm a (-k) | (a, k) <- ts, k < 0 ]
            posAll = if c > 0 then posAtoms ++ [SizeConst c] else posAtoms
            negAll = if c < 0 then negAtoms ++ [SizeConst (-c)] else negAtoms
            sumTerms []     = SizeConst 0
            sumTerms (t:us) = L.foldl' SizeAdd t us
        in  if null negAll
            then sumTerms posAll
            else SizeSub (sumTerms posAll) (sumTerms negAll)

normSizeExpr :: ASize -> ASize
normSizeExpr s@(SizeConst _) = s
normSizeExpr s@(SizeVar _)   = s
normSizeExpr s@(SizeAdd _ _) = fromSizeLin (toSizeLin s)
normSizeExpr s@(SizeSub _ _) = fromSizeLin (toSizeLin s)
normSizeExpr s@(SizeMul _ _) = fromSizeLin (toSizeLin s)
normSizeExpr s               = normSizeAtom s

-- Distribute products over sums and differences up to a bounded depth so
-- algebraically equal size expressions such as `(n + 2) * w` and `n * w + 2 * w`
-- normalize to the same LinForm.
expandSizeMul :: ASize -> ASize
expandSizeMul = normSizeExpr . go (4 :: Int)
  where
    go 0 s = s
    go d (SizeAdd a b) = SizeAdd (go d a) (go d b)
    go d (SizeSub a b) = SizeSub (go d a) (go d b)
    go d (SizeMul a b) =
        case (go (d - 1) a, go (d - 1) b) of
          (SizeAdd x y, r) -> SizeAdd (go (d - 1) (SizeMul x r)) (go (d - 1) (SizeMul y r))
          (SizeSub x y, r) -> SizeSub (go (d - 1) (SizeMul x r)) (go (d - 1) (SizeMul y r))
          (l, SizeAdd x y) -> SizeAdd (go (d - 1) (SizeMul l x)) (go (d - 1) (SizeMul l y))
          (l, SizeSub x y) -> SizeSub (go (d - 1) (SizeMul l x)) (go (d - 1) (SizeMul l y))
          (l, r)           -> SizeMul l r
    go _ s = s

sizeAlgEq :: ASize -> ASize -> Bool
sizeAlgEq a b =
    a == b || normSizeExpr (expandSizeMul a - expandSizeMul b) == SizeConst 0

sizeDiv :: ASize -> ASize -> ASize
sizeDiv a b = normSizeExpr (SizeDiv a b)

sizeIDiv :: IntDivKind -> ASize -> ASize -> ASize
sizeIDiv k a b = normSizeExpr (SizeIDiv k a b)

sizeLog2 :: ASize -> ASize
sizeLog2 a = normSizeExpr (SizeLog2 a)

sizeExp2 :: ASize -> ASize
sizeExp2 a = normSizeExpr (SizeExp2 a)

sizeMax :: ASize -> ASize -> ASize
sizeMax a b = normSizeExpr (SizeMax a b)

sizeMin :: ASize -> ASize -> ASize
sizeMin a b = normSizeExpr (SizeMin a b)

-- TDiv#(a, b) is ceiling division ceil(a / b). In Verilog and ASyntax, integer
-- division truncates toward zero, so ceiling division is encoded as
-- ((a + b - 1) / b) for positive b.
sizeDivNumerator :: ASize -> ASize -> ASize
sizeDivNumerator a b = normSizeExpr (SizeAdd a (SizeSub b (SizeConst 1)))

substSizeExpr :: M.Map Id ASize -> ASize -> ASize
substSizeExpr env = normSizeExpr . go
  where
    go s@(SizeConst _) = s
    go (SizeVar v)     = M.findWithDefault (SizeVar v) v env
    go (SizeAdd a b)   = SizeAdd (go a) (go b)
    go (SizeSub a b)   = SizeSub (go a) (go b)
    go (SizeMul a b)   = SizeMul (go a) (go b)
    go (SizeDiv a b)   = SizeDiv (go a) (go b)
    go (SizeLog2 a)    = SizeLog2 (go a)
    go (SizeExp2 a)    = SizeExp2 (go a)
    go (SizeMax a b)   = SizeMax (go a) (go b)
    go (SizeMin a b)      = SizeMin (go a) (go b)
    go (SizeIDiv k a b)   = SizeIDiv k (go a) (go b)

freeSizeVars :: ASize -> S.Set Id
freeSizeVars (SizeConst _)    = S.empty
freeSizeVars (SizeVar v)      = S.singleton v
freeSizeVars (SizeAdd a b)    = S.union (freeSizeVars a) (freeSizeVars b)
freeSizeVars (SizeSub a b)    = S.union (freeSizeVars a) (freeSizeVars b)
freeSizeVars (SizeMul a b)    = S.union (freeSizeVars a) (freeSizeVars b)
freeSizeVars (SizeDiv a b)    = S.union (freeSizeVars a) (freeSizeVars b)
freeSizeVars (SizeLog2 a)     = freeSizeVars a
freeSizeVars (SizeExp2 a)     = freeSizeVars a
freeSizeVars (SizeMax a b)    = S.union (freeSizeVars a) (freeSizeVars b)
freeSizeVars (SizeMin a b)    = S.union (freeSizeVars a) (freeSizeVars b)
freeSizeVars (SizeIDiv _ a b) = S.union (freeSizeVars a) (freeSizeVars b)

-- ----------
-- Total concrete evaluation

data SizeEvalError
    = SizeEvalUnbound !Id
    | SizeEvalDivByZero !ASize
    | SizeEvalLogNonPos !ASize !Integer
    | SizeEvalNegExp !ASize !Integer
    | SizeEvalHugeExp !ASize !Integer
    deriving (Eq, Show)

-- Upper bound on exponent in SizeExp2 during concrete evaluation to prevent
-- out-of-memory blowups on bogus parameter values (e.g., 2^4294967295).
maxConcreteExp :: Integer
maxConcreteExp = 65536

evalSizeConcrete :: M.Map Id Integer -> ASize -> Either SizeEvalError Integer
evalSizeConcrete env = go
  where
    go (SizeConst n) = Right n
    go (SizeVar v) =
        case M.lookup v env of
          Just n  -> Right n
          Nothing -> Left (SizeEvalUnbound v)
    go (SizeAdd a b) = (+) <$> go a <*> go b
    go (SizeSub a b) = (-) <$> go a <*> go b
    go (SizeMul a b) = (*) <$> go a <*> go b
    go s@(SizeDiv a b) = do
        va <- go a
        vb <- go b
        if vb <= 0
          then Left (SizeEvalDivByZero s)
          else Right (divC va vb)
    go s@(SizeLog2 a) = do
        va <- go a
        if va <= 0
          then Left (SizeEvalLogNonPos s va)
          else Right (log2 va)
    go s@(SizeExp2 a) = do
        va <- go a
        if va < 0
          then Left (SizeEvalNegExp s va)
          else if va > maxConcreteExp
               then Left (SizeEvalHugeExp s va)
               else Right (2 ^ va)
    go (SizeMax a b) = max <$> go a <*> go b
    go (SizeMin a b) = min <$> go a <*> go b
    go s@(SizeIDiv k a b) = do
        va <- go a
        vb <- go b
        if vb == 0
          then Left (SizeEvalDivByZero s)
          else Right $ case k of
                         IDiv  -> va `div` vb
                         IMod  -> va `mod` vb
                         IQuot -> va `quot` vb
                         IRem  -> va `rem` vb

-- ----------
-- Numeric requirements (module contract carrier)

-- Literal type category for width-fit checks, matching IExpand's
-- PrimIntegerToBit / PrimIntegerToUIntBits / PrimIntegerToIntBits semantics:
--   LKBit:  0 fits at w = 0; at w >= 1, -(2^(w-1)) <= v < 2^w
--   LKUInt: 0 fits at w = 0; at w >= 1, 0          <= v < 2^w
--   LKInt:  0 fits at w = 0; at w >= 1, -(2^(w-1)) <= v < 2^(w-1)
data LitKind
    = LKBit
    | LKUInt
    | LKInt
    deriving (Eq, Ord, Show, Generic.Data)

instance NFData LitKind where
    rnf LKBit  = ()
    rnf LKUInt = ()
    rnf LKInt  = ()

litKindName :: LitKind -> String
litKindName LKBit  = "Bit"
litKindName LKUInt = "UInt"
litKindName LKInt  = "Int"

-- Minimum non-negative bit width required to represent integer `v` in a value
-- of the given LitKind. Returns Nothing if `v` is out of range at every width
-- (negative values for LKUInt).
minBits :: LitKind -> Integer -> Maybe Integer
minBits LKBit v
    | v == 0    = Just 0
    | v > 0     = Just (log2 (v + 1))
    | otherwise = Just (1 + log2 (-v))
minBits LKUInt v
    | v < 0     = Nothing
    | v == 0    = Just 0
    | otherwise = Just (log2 (v + 1))
minBits LKInt v
    | v == 0    = Just 0
    | v > 0     = Just (1 + log2 (v + 1))
    | otherwise = Just (1 + log2 (-v))

-- Inclusive (minVal, maxVal) range of values representable in `k >= 0` bits
-- under the given LitKind.
litKindRange :: LitKind -> Integer -> (Integer, Integer)
litKindRange _ k | k <= 0 = (0, 0)
litKindRange LKBit  k = (-(2 ^ (k - 1)), 2 ^ k - 1)
litKindRange LKUInt k = (0,              2 ^ k - 1)
litKindRange LKInt  k = (-(2 ^ (k - 1)), 2 ^ (k - 1) - 1)

-- Provenance of a numeric requirement recorded during elaboration/codegen.
data SizeReason
    = SRNonZeroWidth !String
    | SRLiteralFit !LitKind !Integer
    | SRNarrowing !LitKind !Integer
    | SRSymFit !LitKind !ASize
    | SRIntermWidth !Integer
    | SRTypeOp !String
    | SRExtractBounds
    | SRChildReq !String !SizeReason
    | SRArrayBounds
    deriving (Eq, Ord, Show, Generic.Data)

instance NFData SizeReason where
    rnf (SRNonZeroWidth s) = rnf s
    rnf (SRLiteralFit k v) = rnf2 k v
    rnf (SRNarrowing k w)  = rnf2 k w
    rnf (SRSymFit k s)     = rnf2 k s
    rnf (SRIntermWidth w)  = rnf w
    rnf (SRTypeOp s)       = rnf s
    rnf SRExtractBounds    = ()
    rnf (SRChildReq m r)   = rnf2 m r
    rnf SRArrayBounds      = ()

-- A numeric inequality requirement (sr_lhs >= sr_rhs) recorded by a
-- size-parameterized synthesized module and checked at instantiation sites.
data SizeReq = SizeReq {
    sr_lhs    :: !ASize,
    sr_rhs    :: !ASize,
    sr_pos    :: !Position,
    sr_reason :: !SizeReason
} deriving (Eq, Show, Generic.Data)

-- Deterministic Ord independent of FString intern order.
instance Ord SizeReq where
    compare r1 r2 =
        case compare (sr_lhs r1, sr_rhs r1, sr_reason r1)
                     (sr_lhs r2, sr_rhs r2, sr_reason r2) of
          EQ -> compare (posKey (sr_pos r1)) (posKey (sr_pos r2))
          o  -> o
      where
        posKey p = (getFString (pos_file p), pos_line p, pos_column p)

instance NFData SizeReq where
    rnf (SizeReq l r p rsn) = rnf4 l r p rsn

-- Immutable numeric proviso fact (lhs >= rhs or lhs == rhs) carried from
-- elaboration into AConv without making ISyntax depend on SizeDomain.
data SizeFact
    = SFGe !ASize !ASize
    | SFEq !ASize !ASize
    deriving (Eq, Ord, Show)

instance NFData SizeFact where
    rnf (SFGe l r) = rnf2 l r
    rnf (SFEq l r) = rnf2 l r

isIntDivOpName :: String -> Bool
isIntDivOpName s = s == "div" || s == "mod" || s == "quot" || s == "rem"

unwrapChildReason :: SizeReason -> SizeReason
unwrapChildReason (SRChildReq _ r) = unwrapChildReason r
unwrapChildReason r                = r

isNonZeroReq :: SizeReq -> Maybe ASize
isNonZeroReq req =
    case (sr_lhs req, sr_rhs req) of
      (SizeMax x y, SizeConst 1)
        | normSizeExpr (SizeAdd x y) == SizeConst 0 ->
            Just $ case termsLF (toSizeLin x) of
                     ((_, c):_) | c < 0 -> y
                     _                  -> x
      (lhs, SizeConst 1)
        | not (isConcreteSize lhs)
        , SRTypeOp op <- unwrapChildReason (sr_reason req)
        , isIntDivOpName op -> Just lhs
      _ -> Nothing

ppSizeReqCondWith :: Bool -> PDetail -> SizeReq -> Doc
ppSizeReqCondWith classic d req
    | Just expr <- isNonZeroReq req = ppASizeWith classic d 0 expr <+> text "must be non-zero"
    | otherwise =
        case (sr_lhs req, sr_rhs req) of
          (SizeConst n, rhs) | not (isConcreteSize rhs) ->
              ppASizeWith classic d 0 rhs <+> text "<=" <+> text (itos n)
          (lhs, rhs) ->
              ppASizeWith classic d 0 lhs <+> text ">=" <+> ppASizeWith classic d 0 rhs

ppSizeReqCond :: PDetail -> SizeReq -> Doc
ppSizeReqCond = ppSizeReqCondWith (isClassic())

showSizeReqCondWith :: Bool -> SizeReq -> String
showSizeReqCondWith classic req =
    case reverse (pretty 100000 100000 (ppSizeReqCondWith classic PDReadable req)) of
      ('\n':rs) -> reverse rs
      rs        -> reverse rs

showSizeReqCond :: SizeReq -> String
showSizeReqCond = showSizeReqCondWith (isClassic())

showSizeReqCondCanon :: SizeReq -> String
showSizeReqCondCanon = showSizeReqCondWith False

ppSizeReasonWith :: Bool -> SizeReason -> String
ppSizeReasonWith _       (SRNonZeroWidth what) = what ++ " must be at least 1 bit"
ppSizeReasonWith _       (SRLiteralFit lk v)   =
    "literal " ++ itos v ++ " must fit in " ++ litKindName lk
ppSizeReasonWith classic (SRNarrowing lk w)    =
    "size expression must fit in " ++ fmtLitTypeWith classic lk (itos w)
ppSizeReasonWith classic (SRSymFit lk s)       =
    let sStr = if classic then ppString s else showASizeCanon s
    in  "size expression must fit in " ++ fmtLitTypeWith classic lk sStr
ppSizeReasonWith _       (SRIntermWidth w)     =
    "intermediate integer subexpression must fit in " ++ itos w ++ " bits"
ppSizeReasonWith classic (SRTypeOp "proviso")  =
    if classic then "required by module context" else "required by module proviso"
ppSizeReasonWith _       (SRTypeOp op)
    | isIntDivOpName op = "divisor of " ++ op
    | otherwise         = op ++ " operand must be in domain"
ppSizeReasonWith _       SRExtractBounds       = "bit-slice bounds must be valid"
ppSizeReasonWith _       SRArrayBounds         = "array index bounds must be valid"
ppSizeReasonWith classic (SRChildReq m r)      =
    "required by submodule " ++ m ++ " (" ++ ppSizeReasonWith classic r ++ ")"

ppSizeReason :: SizeReason -> String
ppSizeReason = ppSizeReasonWith (isClassic())

ppSizeReasonCanon :: SizeReason -> String
ppSizeReasonCanon = ppSizeReasonWith False

fmtLitTypeWith :: Bool -> LitKind -> String -> String
fmtLitTypeWith classic lk widthStr
    | classic =
        let arg = if ' ' `elem` widthStr then "(" ++ widthStr ++ ")" else widthStr
        in  litKindName lk ++ " " ++ arg
    | otherwise = litKindName lk ++ "#(" ++ widthStr ++ ")"

instance PPrint SizeReq where
    pPrint d _ req = ppSizeReqCond d req <+> parens (text (ppSizeReason (sr_reason req)))
