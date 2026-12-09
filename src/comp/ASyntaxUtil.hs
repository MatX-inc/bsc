{-# LANGUAGE PatternGuards #-}
module ASyntaxUtil where
import ASyntax

import ErrorUtil(internalError)

import qualified Data.Set as S
import qualified Data.Map as M
import Prim
import PPrint
import IntLit
import SCC(tsort)
import Util(separate, makePairs)
import Data.Bits(shiftR)
import Data.List(nub, genericIndex, genericDrop)
import Data.Maybe(mapMaybe, fromMaybe, maybeToList)
import Id(Id, mkId, getIdPosition, getIdBaseString)
import Control.Monad(liftM)
import FStringCompat(mkFString)
import Position(noPosition)
import PreIds(idInout_, idVReg)
import VModInfo(VName(..), VArgInfo(..), VFieldInfo(..),
                VClockInfo(..), VResetInfo(..), VPathInfo(..),
                VeriPortProp(..), mkVModInfo)
import SchedInfo(SchedInfo(..), MethodConflictInfo(..))

-- ---------------

-- Lower a PrimCase / PrimPriMux / PrimMux into nested PrimIf expressions
-- for Verilog-2001 constant-expression contexts (localparam / parameter args)
-- and parameter-only combinational defs (which cannot use always @(param)).
aCaseMuxToIf :: AExpr -> AExpr
aCaseMuxToIf (APrim aid t PrimCase (x : defarm : ces)) =
    let pairs = makePairs ces
        fullcase = case aSize x of
                     SizeConst n -> (2^n * 2) == length ces
                     _           -> False
        go [] = defarm
        go [(_, e)] | fullcase = e
        go ((c, e) : rest) =
            APrim aid t PrimIf [APrim aid aTBool PrimEQ [x, c], e, go rest]
    in  go pairs
aCaseMuxToIf (APrim aid t op es)
  | op == PrimPriMux || op == PrimMux =
    let go []              = ASAny t Nothing
        go [(_, e)]        = e
        go ((c, e) : rest) = APrim aid t PrimIf [c, e, go rest]
    in  go (makePairs es)
aCaseMuxToIf e = e

-- IsLiteral is a class to check if A or AX expressions are integer or string literals or not
-- _ is counted as a literal for convenience
-- isLiteralExp is an expression with only literal arguments
isLiteralExp :: AExpr -> Bool
isLiteralExp x = isLiteral x

isLiteral :: AExpr -> Bool
isLiteral (ASInt {}) = True
isLiteral (ASStr {}) = True
isLiteral (ASAny {}) = True
isLiteral (APrim {ae_args = es}) = all isLiteral es
isLiteral _ = False

-- What counts as a constant when generating Verilog. The Verilog backend
-- uses these to decide what it may print where Verilog requires a constant
-- expression (part-select bounds, replication counts, parameter values) and
-- what may stay inline instead of being bound to a wire.
--
--  * isConst: a literal (ASInt) or an unspecified value (ASAny), whose value
--    bsc knows (or may choose).
--  * isConstOrParamExpr: a Verilog constant expression: literals and module
--    parameters (ASParam) combined by primitive operators and $clog2, as
--    sizeToAExpr produces for a symbolic size. Verilog fixes its value when
--    the module is elaborated, but bsc does not know it, so a rewrite that
--    depends on the value (for example, that e[h:l] is h-l+1 bits wide, or
--    that an operation gives the same result at the wider width Verilog
--    evaluates it at) has to be justified from the types instead (see
--    isExactPartSelect and isSameWidthConstArith).
--  * hasParamExpr: mentions a module parameter.
--
-- An ATuple or ATupleSel is never a constant, even when its elements are. A
-- tuple has no Verilog form: ATuple only carries a method argument that is
-- split across several ports, and the backend connects each element to its
-- own port or wire (connectTuplePorts, vDefMpd); ATupleSel is printed as the
-- selected element or the wire for it (vExpr). So a tuple never appears as a
-- part-select bound, a replication count or a parameter value, and each
-- element is checked on its own where it is used. Answering False is also
-- the safe answer here: it only keeps an expression in a wire or on the
-- general (non-constant) lowering path.
isConst :: AExpr -> Bool
isConst (ASInt _ _ (IntLit {})) = True
isConst (ASAny {}) = True
isConst _ = False

-- True when e is a Verilog constant expression built strictly from literals
-- and size parameters in `spset` (excluding ordinary value parameters).
isConstOrSizeParamExpr :: S.Set AId -> AExpr -> Bool
isConstOrSizeParamExpr _     e | isConst e = True
isConstOrSizeParamExpr spset (ASParam _ i) = S.member i spset
isConstOrSizeParamExpr spset (AFunCall _ _ fn False es) | fn == clog2FunName =
    all (isConstOrSizeParamExpr spset) es
isConstOrSizeParamExpr spset (APrim _ _ _ es) =
    all (isConstOrSizeParamExpr spset) es
isConstOrSizeParamExpr _ _ = False

hasSizeParamExpr :: S.Set AId -> AExpr -> Bool
hasSizeParamExpr spset (ASParam _ i) = S.member i spset
hasSizeParamExpr spset (AFunCall _ _ _ _ es) = any (hasSizeParamExpr spset) es
hasSizeParamExpr spset (APrim _ _ _ es) = any (hasSizeParamExpr spset) es
hasSizeParamExpr _ _ = False

-- Extract static size bounds (hi, lo) from a PrimExtract's index operands,
-- accepting only literals and sizeToAExpr expressions over `spset`.
extractBoundsIn :: S.Set AId -> AExpr -> AExpr -> Maybe (ASize, ASize)
extractBoundsIn spset h l = (,) <$> aExprToSizeExprIn spset h <*> aExprToSizeExprIn spset l

-- Match a canonical static slice (source, hi, lo): both bounds are static size
-- expressions over `spset` and the extract's result width is provably hi - lo + 1.
staticSliceIn :: S.Set AId -> AExpr -> Maybe (AExpr, ASize, ASize)
staticSliceIn spset (APrim _ (ATBit k) PrimExtract [e, h, l])
  | Just (hi, lo) <- extractBoundsIn spset h l
  , compareSize k (hi - lo + 1) == SizeEQ = Just (e, hi, lo)
staticSliceIn _ _ = Nothing

-- Whether e[h:l] :: t may be printed as a Verilog part-select (or folded as a
-- slice of width hi - lo + 1): the bounds are static size expressions over
-- `spset` whose slice width hi - lo + 1 provably equals the result width.
isExactPartSelectIn :: S.Set AId -> AType -> AExpr -> AExpr -> Bool
isExactPartSelectIn spset (ATBit k) h l
  | Just (hi, lo) <- extractBoundsIn spset h l = compareSize k (hi - lo + 1) == SizeEQ
isExactPartSelectIn _ _ _ _ = False

-- True when `v` is in the canonical unsigned range [0, 2^w - 1] for width `w >= 0`.
isCanonicalBitLit :: Integer -> Integer -> Bool
isCanonicalBitLit w v
  | w < 0     = False
  | v < 0     = False
  | v == 0    = True
  | w == 0    = False
  | w > toInteger (maxBound :: Int) = True
  | otherwise = shiftR v (fromInteger w) == 0

-- Mask an integer literal value to its canonical unsigned w-bit
-- representation in [0, 2^w - 1] (0 for w <= 0).
maskToWidth :: Integer -> Integer -> Integer
maskToWidth w v
  | w <= 0                = 0
  | isCanonicalBitLit w v = v
  | otherwise             = v `mod` (2 ^ w)

-- Canonical sized bit literal with value masked to [0, 2^w - 1].
mkSizedLit :: AId -> Integer -> Integer -> AExpr
mkSizedLit aid w v = ASInt aid (ATBit (SizeConst w)) (ilSizedDec w (maskToWidth w v))

-- Smart constructor for an all-ones bit literal at concrete or symbolic width.
-- Concrete widths use 2^n - 1 (non-negative, satisfying ACheck); symbolic
-- widths use -1 (printed with 1-extension in Verilog and masked in Bluesim).
aAllOnesBase :: AId -> Integer -> ASize -> AExpr
aAllOnesBase aid b sz@(SizeConst n) = ASInt aid (ATBit sz) (IntLit Nothing b (2^n - 1))
aAllOnesBase aid b sz               = ASInt aid (ATBit sz) (IntLit Nothing b (-1))

aAllOnes :: AId -> ASize -> AExpr
aAllOnes aid = aAllOnesBase aid 10

isASAny :: AExpr -> Bool
isASAny (ASAny {}) = True
isASAny _          = False

is_aidef :: AIFace -> Bool
is_aidef (AIDef {}) = True
is_aidef _ = False

is_aiaction :: AIFace -> Bool
is_aiaction (AIAction {}) = True
is_aiaction _ = False

isInoutType :: AType -> Bool
isInoutType (ATAbstract i _) = i == idInout_
isInoutType _ = False

-- ---------------

-- aVars is a class that tells you the variables used by a "thing"
class AVars a where
    aVars :: a -> [AId]
    aVars _ = []

instance (AVars a, AVars b) => AVars (a, b) where
    aVars (a, b) = aVars a ++ aVars b

instance AVars AExpr where
    aVars (ASDef _ i) = [i]
    aVars (ASPort _ i) = [i]
    aVars (ASParam _ i) = [i]
    aVars (APrim _ _ _ es) = concatMap aVars es
    aVars (ANoInlineFunCall _ _ _ es) = concatMap aVars es
    aVars (AFunCall _ _ _ _ es) = concatMap aVars es
    aVars (AMethCall _ _ _ es) = concatMap aVars es
    aVars (ATuple _ es) = concatMap aVars es
    aVars (ATupleSel _ e _) = aVars e
--  aVars (ATaskValue ...) = [] -- because the variables are really "used"
-- by the action which sets it
-- same for AMethValue
    aVars _ = []


instance AVars AAction where
    aVars aa = concatMap aVars (aact_args aa)


instance AVars AForeignCall where
    aVars afc = concatMap aVars (afc_args afc)
                        ++ concatMap aVars (afc_resets afc)

instance AVars AIFace where
    aVars (AIDef _ _ _ p d _ asmps) = aVars p ++ aVars d ++ aVars asmps
    aVars (AIAction _ _ p _ rs _) = aVars p ++ aVars rs
    aVars (AIActionValue _ _ p _ rs d _) = aVars p ++ aVars rs ++ aVars d

    -- XXX wire variables?
    aVars _ = []

instance AVars ARule where
    aVars (ARule _ _ _ _ p as asmps _) = aVars p ++ concatMap aVars as ++ concatMap aVars asmps

instance AVars AAssumption where
    aVars (AAssumption p as) = aVars p ++ concatMap aVars as

instance (AVars a) => AVars [a] where
    aVars xs = concatMap aVars xs

instance AVars ADef where
    aVars (ADef _ _ e _) = aVars e

instance AVars AVInst where
    aVars inst = aVars (avi_iargs inst)

instance AVars AGenBlock where
    aVars (AGenPack { agp_var = v, agp_body = b, agp_local_defs = ds }) =
        filter (/= v) (aVars b ++ aVars ds)
    aVars (AGenReduce { agr_var = v, agr_init = ini, agr_body = b, agr_local_defs = ds }) =
        filter (/= v) (maybe [] aVars ini ++ aVars b ++ aVars ds)
    aVars (AGenStateArray { ags_var = v, ags_init = ini, ags_clk = c, ags_rst = mr,
                            ags_d_in = di, ags_lane_en = le, ags_en = en, ags_local_defs = ds }) =
        di : le : en : filter (/= v) (maybe [] aVars ini ++ aVars c ++ maybe [] aVars mr ++ aVars ds)
    aVars (AGenRule { agrl_var = v, agrl_guard = g, agrl_val = val }) =
        filter (/= v) (aVars g ++ aVars val)


-- ---------------

-- find AMethValue uses in an AExpr
aMethValues :: AExpr -> [(AId, AId, AType)]
aMethValues e@(APrim {}) = concatMap aMethValues (ae_args e)
aMethValues e@(AMethCall {}) = concatMap aMethValues (ae_args e)
aMethValues (AMethValue ty obj meth) = [(obj,meth,ty)]
aMethValues (ATuple _ es) = concatMap aMethValues es
aMethValues (ATupleSel _ e _) = aMethValues e
aMethValues e@(ANoInlineFunCall {}) = concatMap aMethValues (ae_args e)
aMethValues e@(AFunCall {}) = concatMap aMethValues (ae_args e)
aMethValues (ATaskValue {}) = []
aMethValues (ASPort {}) = []
aMethValues (ASParam {}) = []
aMethValues (ASDef {}) = []
aMethValues (ASInt {}) = []
aMethValues (ASReal {}) = []
aMethValues (ASStr {}) = []
aMethValues (ASAny {}) = []
aMethValues (ASClock {}) = []
aMethValues (ASReset {}) = []
aMethValues (ASInout {}) = []
aMethValues (AMGate {}) = []

-- find AMethCall uses in an AExpr (ignore references to AV values)
aMethCalls :: AExpr -> [(AId, AId)]
aMethCalls e@(APrim {}) = concatMap aMethCalls (ae_args e)
aMethCalls (AMethCall _ obj meth es) = ((obj,meth) : concatMap aMethCalls es)
aMethCalls (AMethValue _ obj meth) = []
aMethCalls (ATuple _ es) = concatMap aMethCalls es
aMethCalls (ATupleSel _ e _) = aMethCalls e
aMethCalls e@(ANoInlineFunCall {}) = concatMap aMethCalls (ae_args e)
aMethCalls e@(AFunCall {}) = concatMap aMethCalls (ae_args e)
aMethCalls (ATaskValue {}) = []
aMethCalls (ASPort {}) = []
aMethCalls (ASParam {}) = []
aMethCalls (ASDef {}) = []
aMethCalls (ASInt {}) = []
aMethCalls (ASReal {}) = []
aMethCalls (ASStr {}) = []
aMethCalls (ASAny {}) = []
aMethCalls (ASClock {}) = []
aMethCalls (ASReset {}) = []
aMethCalls (ASInout {}) = []
aMethCalls (AMGate {}) = []

-- find ATaskValue uses in an AExpr
aTaskValues :: AExpr -> [(AId, Integer, AType)]
aTaskValues e@(APrim {}) = concatMap aTaskValues (ae_args e)
aTaskValues e@(AMethCall {}) = concatMap aTaskValues (ae_args e)
aTaskValues (AMethValue {}) = []
aTaskValues (ATuple _ es) = concatMap aTaskValues es
aTaskValues (ATupleSel _ e _) = aTaskValues e
aTaskValues e@(ANoInlineFunCall {}) = concatMap aTaskValues (ae_args e)
aTaskValues e@(AFunCall {}) = concatMap aTaskValues (ae_args e)
aTaskValues (ATaskValue ty f_id fun isC cookie) = [(f_id, cookie, ty)]
aTaskValues (ASPort {}) = []
aTaskValues (ASParam {}) = []
aTaskValues (ASDef {}) = []
aTaskValues (ASInt {}) = []
aTaskValues (ASReal {}) = []
aTaskValues (ASStr {}) = []
aTaskValues (ASAny {}) = []
aTaskValues (ASClock {}) = []
aTaskValues (ASReset {}) = []
aTaskValues (ASInout {}) = []
aTaskValues (AMGate {}) = []

-- find calls to foreign functions in an AExpr
exprForeignCalls :: AExpr -> [AExpr]
exprForeignCalls e@(AFunCall {})  =
  if (ae_isC e)
  then e : concatMap exprForeignCalls (ae_args e)
  else (concatMap exprForeignCalls (ae_args e))
exprForeignCalls e@(APrim {})     = concatMap exprForeignCalls (ae_args e)
exprForeignCalls e@(AMethCall {}) = concatMap exprForeignCalls (ae_args e)
exprForeignCalls (ATuple _ es) = concatMap exprForeignCalls es
exprForeignCalls (ATupleSel _ e _) = exprForeignCalls e
exprForeignCalls e@(ANoInlineFunCall {}) =
  concatMap exprForeignCalls (ae_args e)
exprForeignCalls _                  = []

-- find calls to foreign functions in an AAction
actionForeignCalls :: AAction -> [Either AAction AExpr]
actionForeignCalls a@(AFCall {}) =
  if (afcall_isC a)
  then Left a : map Right (concatMap exprForeignCalls (aact_args a))
  else map Right (concatMap exprForeignCalls (aact_args a))
actionForeignCalls a@(ATaskAction {}) =
  if (ataskact_isC a)
  then Left a : map Right (concatMap exprForeignCalls (aact_args a))
  else map Right (concatMap exprForeignCalls (aact_args a))
actionForeignCalls a@(ACall {})  =
  map Right (concatMap exprForeignCalls (aact_args a))

getForeignCallNames :: APackage -> [String]
getForeignCallNames apkg =
  let ffunc_expr_uses    = nub $ findAExprs exprForeignCalls apkg
      ffunc_expr_names   =
        [ i | (AFunCall { ae_funname = i, ae_isC = True }) <- ffunc_expr_uses ]
      ifc_rules          = concatMap aIfaceRules (apkg_interface apkg)
      ffunc_action_uses  = concatMap arule_actions
                                     ((apkg_rules apkg) ++ ifc_rules)
      -- this returns action and expr uses, so take just the fst
      calls              = concatMap actionForeignCalls ffunc_action_uses
      ffunc_actions      = nub $ fst $ separate calls
      ffunc_action_names =
        let getName (AFCall { afcall_fun = i, afcall_isC = True }) = Just i
            getName (ATaskAction { ataskact_fun = i, ataskact_isC = True }) = Just i
            getName _ = Nothing
        in mapMaybe getName ffunc_actions
  in nub (ffunc_expr_names ++ ffunc_action_names)

-- ---------------

-- extract the type and sizes of ASyntax expressions
class ATypeC a where
    aType :: a -> AType
    aSize :: a -> ASize
    aSize e = aSize (aType e)

aSizeConcrete :: (ATypeC a) => a -> Maybe Integer
aSizeConcrete = concreteSize . aSize

aSizeInt :: (ATypeC a) => a -> Integer
aSizeInt e = instantiatedSize "aSizeInt" (aSize e)

instance ATypeC AType where
    aSize e =
        case aType e of
        ATBit s -> s
        ATTuple ts -> sum (map aSize ts)
        ATString (Just s) -> 8*s   -- 8 bits per character
        ATAbstract i [n] | i==idInout_ -> n
        ATArray sz t -> sz * (aSize t)
        ATReal -> 64
        t -> internalError ("aSize: " ++ (ppReadable t))
    aType t = t

instance ATypeC AExpr where
    aType e = ae_type e
    aSize e = aSize (ae_type e)

instance ATypeC ADef where
    aType d = adef_type d
    aSize d = aSize $ adef_type d

-- The bit range [hi:lo] occupied by element `idx` (1-based) of a tuple type,
-- whose elements are laid out with the first in the most-significant position.
-- Used by the Bluesim lowering of ATupleSel (SimCCBlock); the Verilog backend
-- gives each element its own wire instead (vDefMpd).
tupleElemRange :: AType -> Integer -> (ASize, ASize)
tupleElemRange (ATTuple ts) idx =
    let sizes = map aSize ts
        lo    = sum (genericDrop idx sizes)          -- bits below the element
        hi    = lo + (sizes `genericIndex` (idx - 1)) - 1
    in  (hi, lo)
tupleElemRange t _ =
    internalError ("tupleElemRange: not a tuple type: " ++ ppReadable t)


-- ---------------

-- Return the AExprs that drive the input ports for a method argument.
argInputPorts :: AExpr -> [AExpr]
argInputPorts (ATuple _ es) = es
argInputPorts e = case aType e of
  ATTuple ts -> [ ATupleSel t e idx | (idx, t) <- zip [1..] ts ]
  _          -> [e]

-- ---------------

class ATypes a where
    mapATypes :: (AType -> AType) -> a -> a
    findATypes :: (AType -> [b]) -> a -> [b]

instance ATypes AType where
    mapATypes f = f
    findATypes f = f

instance (ATypes a) => ATypes [a] where
    mapATypes f = map (mapATypes f)
    findATypes f = concatMap (findATypes f)

instance (ATypes a) => ATypes (Maybe a) where
    mapATypes f = fmap (mapATypes f)
    findATypes f = maybe [] (findATypes f)

instance ATypes AAbstractInput where
    mapATypes f (AAI_Port (i, t)) = AAI_Port (i, f t)
    mapATypes _ ai                = ai
    findATypes f (AAI_Port (_, t)) = f t
    findATypes _ _                 = []

instance ATypes ADef where
    mapATypes f (ADef i t e p) = ADef i (f t) e p
    findATypes f (ADef _ t _ _) = f t

instance ATypes AAction where
    mapATypes f a@(ATaskAction { ataskact_value_type = t }) = a { ataskact_value_type = f t }
    mapATypes _ a = a
    findATypes f (ATaskAction { ataskact_value_type = t }) = f t
    findATypes _ _ = []

instance ATypes AAssumption where
    mapATypes f (AAssumption p acts) = AAssumption p (mapATypes f acts)
    findATypes f (AAssumption _ acts) = findATypes f acts

instance ATypes ARule where
    mapATypes f r = r { arule_actions = mapATypes f (arule_actions r)
                      , arule_assumps = mapATypes f (arule_assumps r) }
    findATypes f r = findATypes f (arule_actions r) ++ findATypes f (arule_assumps r)

instance ATypes AIFace where
    mapATypes f ifc@(AIDef {}) =
        ifc { aif_inputs  = map (map (\(i, t) -> (i, f t))) (aif_inputs ifc)
            , aif_value   = mapATypes f (aif_value ifc)
            , aif_assumps = mapATypes f (aif_assumps ifc) }
    mapATypes f ifc@(AIAction {}) =
        ifc { aif_inputs = map (map (\(i, t) -> (i, f t))) (aif_inputs ifc)
            , aif_body   = mapATypes f (aif_body ifc) }
    mapATypes f ifc@(AIActionValue {}) =
        ifc { aif_inputs = map (map (\(i, t) -> (i, f t))) (aif_inputs ifc)
            , aif_body   = mapATypes f (aif_body ifc)
            , aif_value  = mapATypes f (aif_value ifc) }
    mapATypes _ ifc = ifc
    findATypes f ifc@(AIDef {}) =
        concatMap (concatMap (f . snd)) (aif_inputs ifc) ++
        findATypes f (aif_value ifc) ++ findATypes f (aif_assumps ifc)
    findATypes f ifc@(AIAction {}) =
        concatMap (concatMap (f . snd)) (aif_inputs ifc) ++
        findATypes f (aif_body ifc)
    findATypes f ifc@(AIActionValue {}) =
        concatMap (concatMap (f . snd)) (aif_inputs ifc) ++
        findATypes f (aif_body ifc) ++ findATypes f (aif_value ifc)
    findATypes _ _ = []

instance ATypes AVInst where
    mapATypes f avi =
        avi { avi_type       = f (avi_type avi)
            , avi_meth_types = [ (map (map f) ins, fmap f men, map f outs)
                               | (ins, men, outs) <- avi_meth_types avi ] }
    findATypes f avi =
        f (avi_type avi) ++
        concat [ concatMap (concatMap f) ins ++ maybe [] f men ++ concatMap f outs
               | (ins, men, outs) <- avi_meth_types avi ]

instance ATypes AGenBlock where
    mapATypes f gb@(AGenPack { agp_local_defs = ds }) =
        gb { agp_local_defs = mapATypes f ds }
    mapATypes f gb@(AGenReduce { agr_local_defs = ds }) =
        gb { agr_local_defs = mapATypes f ds }
    mapATypes f gb@(AGenStateArray { ags_local_defs = ds }) =
        gb { ags_local_defs = mapATypes f ds }
    mapATypes _ gb@(AGenRule {}) = gb
    findATypes f (AGenPack { agp_len = l, agp_elem_w = w, agp_local_defs = ds }) =
        f (ATBit (normSizeExpr (l * w))) ++ f (ATBit w) ++ findATypes f ds
    findATypes f (AGenReduce { agr_elem_w = w, agr_local_defs = ds }) =
        f (ATBit w) ++ findATypes f ds
    findATypes f (AGenStateArray { ags_len = l, ags_elem_w = w, ags_local_defs = ds }) =
        f (ATBit (normSizeExpr (l * w))) ++ f (ATBit w) ++ findATypes f ds
    findATypes _ (AGenRule {}) = []

instance ATypes APackage where
    mapATypes f pack =
        pack { apkg_inputs          = mapATypes f (apkg_inputs pack)
             , apkg_state_instances = mapATypes f (apkg_state_instances pack)
             , apkg_local_defs      = mapATypes f (apkg_local_defs pack)
             , apkg_rules           = mapATypes f (apkg_rules pack)
             , apkg_interface       = mapATypes f (apkg_interface pack)
             , apkg_gen_blocks      = mapATypes f (apkg_gen_blocks pack) }
    findATypes f pack =
        findATypes f (apkg_inputs pack) ++
        findATypes f (apkg_state_instances pack) ++
        findATypes f (apkg_local_defs pack) ++
        findATypes f (apkg_rules pack) ++
        findATypes f (apkg_interface pack) ++
        findATypes f (apkg_gen_blocks pack)

substATypeSizes :: M.Map Id ASize -> AType -> AType
substATypeSizes m = go
  where
    go (ATBit sz)         = ATBit (substSizeExpr m sz)
    go (ATString msz)     = ATString (fmap (substSizeExpr m) msz)
    go ATReal             = ATReal
    go (ATArray len ety)  = ATArray (substSizeExpr m len) (go ety)
    go (ATTuple tys)      = ATTuple (map go tys)
    go (ATAbstract i szs) = ATAbstract i (map (substSizeExpr m) szs)

aExprSubExprs :: AExpr -> [AExpr]
aExprSubExprs (APrim _ _ _ es)            = es
aExprSubExprs (AMethCall _ _ _ es)        = es
aExprSubExprs (ATuple _ es)               = es
aExprSubExprs (ATupleSel _ e _)           = [e]
aExprSubExprs (ANoInlineFunCall _ _ _ es) = es
aExprSubExprs (AFunCall _ _ _ _ es)       = es
aExprSubExprs (ASAny _ (Just v))          = [v]
aExprSubExprs (ASClock _ (AClock o g))    = [o, g]
aExprSubExprs (ASReset _ (AReset w))      = [w]
aExprSubExprs (ASInout _ (AInout w))      = [w]
aExprSubExprs _                           = []

-- Bottom-up map transforming both the AType and sub-expressions of every AExpr node.
mapAExprWithType :: (AType -> AType) -> (AExpr -> AExpr) -> AExpr -> AExpr
mapAExprWithType ft fe = go
  where
    go (APrim oid ty op es)            = fe (APrim oid (ft ty) op (map go es))
    go (AMethCall ty oid mid es)       = fe (AMethCall (ft ty) oid mid (map go es))
    go (AMethValue ty oid mid)         = fe (AMethValue (ft ty) oid mid)
    go (ATuple ty es)                  = fe (ATuple (ft ty) (map go es))
    go (ATupleSel ty e idx)            = fe (ATupleSel (ft ty) (go e) idx)
    go (ANoInlineFunCall ty oid fn es) = fe (ANoInlineFunCall (ft ty) oid fn (map go es))
    go (AFunCall ty oid fn isC es)     = fe (AFunCall (ft ty) oid fn isC (map go es))
    go (ATaskValue ty oid fn isC c)    = fe (ATaskValue (ft ty) oid fn isC c)
    go (ASPort ty oid)                 = fe (ASPort (ft ty) oid)
    go (ASParam ty oid)                = fe (ASParam (ft ty) oid)
    go (ASDef ty oid)                  = fe (ASDef (ft ty) oid)
    go (ASInt oid ty lit)              = fe (ASInt oid (ft ty) lit)
    go (ASReal oid ty r)               = fe (ASReal oid (ft ty) r)
    go (ASStr oid ty s)                = fe (ASStr oid (ft ty) s)
    go (ASAny ty mv)                   = fe (ASAny (ft ty) (fmap go mv))
    go (ASClock ty (AClock o g))       = fe (ASClock (ft ty) (AClock (go o) (go g)))
    go (ASReset ty (AReset w))         = fe (ASReset (ft ty) (AReset (go w)))
    go (ASInout ty (AInout w))         = fe (ASInout (ft ty) (AInout (go w)))
    go (AMGate ty oid cid)             = fe (AMGate (ft ty) oid cid)

-- ---------------

class AExprs a where
    mapAExprs :: (AExpr -> AExpr) -> a -> a
    mapMAExprs :: (Monad m) => (AExpr -> m AExpr) -> a -> m a
    findAExprs :: (AExpr -> [b]) -> a -> [b]

instance (AExprs a, AExprs b) => AExprs (a, b) where
    mapAExprs f (a, b) = (mapAExprs f a, mapAExprs f b)
    -- monadic
    mapMAExprs f (a, b) = do a' <- mapMAExprs f a
                             b' <- mapMAExprs f b
                             return (a', b')
    -- find
    findAExprs f (a, b) = findAExprs f a ++ findAExprs f b

instance AExprs AExpr where
    mapAExprs f = f
    -- monadic
    mapMAExprs f = f
    -- find
    findAExprs f = f

instance (AExprs b) => AExprs [b] where
    mapAExprs f l = map (mapAExprs f) l
    -- monadic
    mapMAExprs f l = mapM (mapMAExprs f) l
    -- find
    findAExprs f l = concatMap (findAExprs f) l

instance AExprs AAction where
    mapAExprs f (ACall id mid es) =
        (ACall id mid (mapAExprs f es))
    mapAExprs f (AFCall id fun isC es isA) =
        (AFCall id fun isC (mapAExprs f es) isA)
    mapAExprs f (ATaskAction id fun isC n es tid tty isA) =
        (ATaskAction id fun isC n (mapAExprs f es) tid tty isA)
    -- monadic
    mapMAExprs f (ACall id mid es) =
        do es' <- mapMAExprs f es
           return (ACall id mid es')
    mapMAExprs f (AFCall id fun isC es isA) =
        do es' <- mapMAExprs f es
           return (AFCall id fun isC es' isA)
    mapMAExprs f (ATaskAction id fun isC n es tid tty isA) =
        do es' <- mapMAExprs f es
           return (ATaskAction id fun isC n es' tid tty isA)
    -- find
    findAExprs f (ACall id mid es) = findAExprs f es
    findAExprs f (AFCall id fun isC es isA) = findAExprs f es
    findAExprs f (ATaskAction id fun isC n es tid tty isA) = findAExprs f es

instance AExprs ADef where
    mapAExprs f (ADef id ty e p) = (ADef id ty (mapAExprs f e) p)
    -- monadic
    mapMAExprs f (ADef id ty e p) = do e' <- mapMAExprs f e
                                       return (ADef id ty e' p)
    -- find
    findAExprs f (ADef _ _ e _) = findAExprs f e

instance AExprs AForeignCall where
    -- XXX resets?
    mapAExprs f (AForeignCall id fun es ids resets) =
        (AForeignCall id fun (mapAExprs f es) ids (mapAExprs f resets))
    -- monadic
    mapMAExprs f (AForeignCall id fun es ids resets) =
        do es' <- mapMAExprs f es
           resets' <- mapMAExprs f resets
           return (AForeignCall id fun es' ids resets')
    -- find
    findAExprs f (AForeignCall _ _ es _ resets) =
        findAExprs f es ++ findAExprs f resets

instance AExprs ARule where
    mapAExprs f (ARule rid rps d wp p as asmps splitorig) =
        ARule rid rps d wp (mapAExprs f p) (mapAExprs f as) (mapAExprs f asmps) splitorig
    -- monadic
    mapMAExprs f (ARule rid rps d wp p as asmps splitorig) =
        do p' <- mapMAExprs f p
           as' <- mapMAExprs f as
           asmps' <- mapMAExprs f asmps
           return (ARule rid rps d wp p' as' asmps' splitorig)
    -- find
    findAExprs f (ARule _ _ _ _ p as asmps _) = findAExprs f p ++ findAExprs f as ++ findAExprs f asmps

instance AExprs AAssumption where
   mapAExprs f (AAssumption p as) = AAssumption (mapAExprs f p) (mapAExprs f as)
   mapMAExprs f (AAssumption p as) = do
      p' <- mapMAExprs f p
      as' <- mapMAExprs f as
      return (AAssumption p' as')
   findAExprs f (AAssumption p as) = findAExprs f p ++ findAExprs f as

instance AExprs AIFace where
    mapAExprs f (AIDef mid is wp p def fi asmps) =
        AIDef mid is wp (mapAExprs f p) (mapAExprs f def) fi (mapAExprs f asmps)
    mapAExprs f (AIAction is wp p id rs fi) =
        AIAction is wp (mapAExprs f p) id (mapAExprs f rs) fi
    mapAExprs f (AIActionValue is wp p id rs def fi) =
        AIActionValue is wp (mapAExprs f p) id (mapAExprs f rs) (mapAExprs f def) fi
    mapAExprs f c@(AIClock { }) = c
    mapAExprs f r@(AIReset { }) = r
    mapAExprs f r@(AIInout { }) = r
    -- monadic
    mapMAExprs f (AIDef mid is wp p def fi asmps) =
        do p' <- mapMAExprs f p
           def' <- mapMAExprs f def
           asmps' <- mapMAExprs f asmps
           return (AIDef mid is wp p' def' fi asmps')
    mapMAExprs f (AIAction is wp p id rs fi) =
        do p' <- mapMAExprs f p
           rs' <- mapMAExprs f rs
           return (AIAction is wp p' id rs' fi)
    mapMAExprs f (AIActionValue is wp p id rs def fi) =
        do p' <- mapMAExprs f p
           rs' <- mapMAExprs f rs
           def' <- mapMAExprs f def
           return (AIActionValue is wp p' id rs' def' fi)
    mapMAExprs f c@(AIClock { }) = return c
    mapMAExprs f r@(AIReset { }) = return r
    mapMAExprs f r@(AIInout { }) = return r
    -- find
    findAExprs f (AIDef mid is wp p def fi asmps) =
        findAExprs f p ++ findAExprs f def ++ findAExprs f asmps
    findAExprs f (AIAction is wp p id rs fi) =
        findAExprs f p ++ findAExprs f rs
    findAExprs f (AIActionValue is wp p id rs def fi) =
        findAExprs f p ++ findAExprs f rs ++ findAExprs f def
    findAExprs f c@(AIClock { }) = []
    findAExprs f r@(AIReset { }) = []
    findAExprs f r@(AIInout { }) = []

instance AExprs AVInst where
    mapAExprs f inst = inst { avi_iargs = (mapAExprs f (avi_iargs inst)) }
    -- monadic
    mapMAExprs f inst = do iargs' <- mapMAExprs f (avi_iargs inst)
                           return (inst { avi_iargs = iargs' })
    -- find
    findAExprs f inst = findAExprs f (avi_iargs inst)

instance AExprs AGenBlock where
    mapAExprs f gb@(AGenPack { agp_body = b, agp_local_defs = ds }) =
        gb { agp_body = mapAExprs f b, agp_local_defs = mapAExprs f ds }
    mapAExprs f gb@(AGenReduce { agr_init = ini, agr_body = b, agr_local_defs = ds }) =
        gb { agr_init = fmap (mapAExprs f) ini
           , agr_body = mapAExprs f b
           , agr_local_defs = mapAExprs f ds }
    mapAExprs f gb@(AGenStateArray { ags_init = ini, ags_clk = c, ags_rst = mr, ags_local_defs = ds }) =
        gb { ags_init = fmap (mapAExprs f) ini
           , ags_clk = mapAExprs f c
           , ags_rst = fmap (mapAExprs f) mr
           , ags_local_defs = mapAExprs f ds }
    mapAExprs f gb@(AGenRule { agrl_guard = g, agrl_val = val }) =
        gb { agrl_guard = mapAExprs f g, agrl_val = mapAExprs f val }
    mapMAExprs f gb@(AGenPack { agp_body = b, agp_local_defs = ds }) = do
        b' <- mapMAExprs f b
        ds' <- mapMAExprs f ds
        return (gb { agp_body = b', agp_local_defs = ds' })
    mapMAExprs f gb@(AGenReduce { agr_init = ini, agr_body = b, agr_local_defs = ds }) = do
        ini' <- mapM (mapMAExprs f) ini
        b' <- mapMAExprs f b
        ds' <- mapMAExprs f ds
        return (gb { agr_init = ini', agr_body = b', agr_local_defs = ds' })
    mapMAExprs f gb@(AGenStateArray { ags_init = ini, ags_clk = c, ags_rst = mr, ags_local_defs = ds }) = do
        ini' <- mapM (mapMAExprs f) ini
        c' <- mapMAExprs f c
        mr' <- mapM (mapMAExprs f) mr
        ds' <- mapMAExprs f ds
        return (gb { ags_init = ini', ags_clk = c', ags_rst = mr', ags_local_defs = ds' })
    mapMAExprs f gb@(AGenRule { agrl_guard = g, agrl_val = val }) = do
        g' <- mapMAExprs f g
        val' <- mapMAExprs f val
        return (gb { agrl_guard = g', agrl_val = val' })
    findAExprs f (AGenPack { agp_body = b, agp_local_defs = ds }) =
        findAExprs f b ++ findAExprs f ds
    findAExprs f (AGenReduce { agr_init = ini, agr_body = b, agr_local_defs = ds }) =
        maybe [] (findAExprs f) ini ++ findAExprs f b ++ findAExprs f ds
    findAExprs f (AGenStateArray { ags_init = ini, ags_clk = c, ags_rst = mr, ags_local_defs = ds }) =
        maybe [] (findAExprs f) ini ++ findAExprs f c ++ maybe [] (findAExprs f) mr ++ findAExprs f ds
    findAExprs f (AGenRule { agrl_guard = g, agrl_val = val }) =
        findAExprs f g ++ findAExprs f val

instance AExprs ASPackage where
    mapAExprs f pkg@(ASPackage { aspkg_state_instances = vs,
                                aspkg_values = defs,
                                aspkg_inout_values = iodefs,
                                aspkg_foreign_calls = fs,
                                aspkg_gen_blocks = gbs })
        = pkg { aspkg_state_instances = (mapAExprs f vs),
                aspkg_values = (mapAExprs f defs),
                aspkg_inout_values = (mapAExprs f iodefs),
                aspkg_foreign_calls = (mapAExprs f fs),
                aspkg_gen_blocks = (mapAExprs f gbs) }
    -- monadic
    mapMAExprs f pkg@(ASPackage { aspkg_state_instances = vs,
                                  aspkg_values = defs,
                                  aspkg_inout_values = iodefs,
                                  aspkg_foreign_calls = fs,
                                  aspkg_gen_blocks = gbs })
        = do vs' <- mapMAExprs f vs
             defs' <- mapMAExprs f defs
             iodefs' <- mapMAExprs f iodefs
             fs' <- mapMAExprs f fs
             gbs' <- mapMAExprs f gbs
             return (pkg { aspkg_state_instances = vs',
                           aspkg_values = defs',
                           aspkg_inout_values = iodefs',
                           aspkg_foreign_calls = fs',
                           aspkg_gen_blocks = gbs' })
    -- find
    findAExprs f pkg@(ASPackage { aspkg_state_instances = vs,
                                aspkg_values = defs,
                                aspkg_inout_values = iodefs,
                                aspkg_foreign_calls = fs,
                                aspkg_gen_blocks = gbs })
        = findAExprs f vs ++ findAExprs f defs ++
          findAExprs f iodefs ++ findAExprs f fs ++ findAExprs f gbs

instance AExprs APackage where
    mapAExprs f pack = pack {
        apkg_interface = mapAExprs f (apkg_interface pack),
        apkg_rules = mapAExprs f (apkg_rules pack),
        apkg_state_instances = mapAExprs f (apkg_state_instances pack),
        apkg_local_defs = mapAExprs f (apkg_local_defs pack),
        apkg_gen_blocks = mapAExprs f (apkg_gen_blocks pack) }
    -- monadic
    mapMAExprs f pack@(APackage { apkg_interface = ifc,
                                  apkg_rules = rs,
                                  apkg_state_instances = insts,
                                  apkg_local_defs = defs,
                                  apkg_gen_blocks = gbs })
        = do ifc' <- mapMAExprs f ifc
             rs' <- mapMAExprs f rs
             insts' <- mapMAExprs f insts
             defs' <- mapMAExprs f defs
             gbs' <- mapMAExprs f gbs
             return (pack { apkg_interface = ifc',
                            apkg_rules = rs',
                            apkg_state_instances = insts',
                            apkg_local_defs = defs',
                            apkg_gen_blocks = gbs' })
    -- find
    findAExprs f pack =
        findAExprs f (apkg_interface pack) ++
        findAExprs f (apkg_rules pack) ++
        findAExprs f (apkg_state_instances pack) ++
        findAExprs f (apkg_local_defs pack) ++
        findAExprs f (apkg_gen_blocks pack)


-- ---------------

-- substitute into b using a map from AIds to AExprs
-- defined in terms of mapAExprs

type EMap a = M.Map AId a

aSubst :: (AExprs a) => EMap AExpr -> a -> a
aSubst m = mapAExprs xsub
  where xsub :: AExpr -> AExpr
        xsub x@(ASPort _ i) = M.findWithDefault x i m
        xsub x@(ASParam _ i) = M.findWithDefault x i m
        xsub x@(ASDef _ i) = M.findWithDefault x i m
        xsub (APrim aid t p es) = APrim aid t p (aSubst m es)
        xsub (AMethCall t i meth es) = AMethCall t i meth (aSubst m es)
        xsub (ATuple t es) = ATuple t (aSubst m es)
        xsub (ATupleSel t e n) = ATupleSel t (aSubst m e) n
        xsub (ANoInlineFunCall t i f es) = ANoInlineFunCall t i f (aSubst m es)
        xsub (AFunCall t i f isC es) = AFunCall t i f isC (aSubst m es)
        xsub (ASAny t me) = ASAny t (fmap (aSubst m) me)
        xsub x = x


-- ---------------
-- recursive expression mapping

exprMap :: (AExpr -> Maybe AExpr) -> AExpr -> AExpr
exprMap f e@(ASAny t (Just v)) =
  let e' = ASAny t (Just ((exprMap f) v))
  in fromMaybe e' (f e)
exprMap f e@(APrim i t o args) =
  let e' = APrim i t o (map (exprMap f) args)
  in fromMaybe e' (f e)
exprMap f e@(AMethCall t i m args) =
  let e' = AMethCall t i m (map (exprMap f) args)
  in fromMaybe e' (f e)
exprMap f e@(ATuple t args) =
  let e' = ATuple t (map (exprMap f) args)
  in fromMaybe e' (f e)
exprMap f e@(ATupleSel t expr n) =
  let e' = ATupleSel t (exprMap f expr) n
  in fromMaybe e' (f e)
exprMap f e@(ANoInlineFunCall t i fun args) =
  let e' = ANoInlineFunCall t i fun (map (exprMap f) args)
  in fromMaybe e' (f e)
exprMap f e@(AFunCall t i fun isC args) =
  let e' = AFunCall t i fun isC (map (exprMap f) args)
  in fromMaybe e' (f e)
exprMap f e = fromMaybe e (f e)

exprMapM :: (Monad m) => (AExpr -> m (Maybe AExpr)) -> AExpr -> m AExpr
exprMapM f e@(ASAny t (Just v)) = do
  me <- f e
  case me of
    Just e' -> return e'
    Nothing -> do v' <- (exprMapM f) v
                  return $ ASAny t (Just v')
exprMapM f e@(APrim i t o args) = do
  me <- f e
  case me of
    Just e' -> return e'
    Nothing -> do args' <- mapM (exprMapM f) args
                  return $ APrim i t o args'
exprMapM f e@(AMethCall t i m args) = do
  me <- f e
  case me of
    Just e' -> return e'
    Nothing -> do args' <- mapM (exprMapM f) args
                  return $ AMethCall t i m args'
exprMapM f e@(ATuple t elems) = do
  me <- f e
  case me of
    Just e' -> return e'
    Nothing -> do elems' <- mapM (exprMapM f) elems
                  return $ ATuple t elems'
exprMapM f e@(ATupleSel t expr n) = do
  me <- f e
  case me of
    Just e' -> return e'
    Nothing -> do expr' <- exprMapM f expr
                  return $ ATupleSel t expr' n
exprMapM f e@(ANoInlineFunCall t i fun args) = do
  me <- f e
  case me of
    Just e' -> return e'
    Nothing -> do args' <- mapM (exprMapM f) args
                  return $ ANoInlineFunCall t i fun args'
exprMapM f e@(AFunCall t i fun isC args) = do
  me <- f e
  case me of
    Just e' -> return e'
    Nothing -> do args' <- mapM (exprMapM f) args
                  return $ AFunCall t i fun isC args'
exprMapM f e = do
  me <- f e
  return $ fromMaybe e me

-- ---------------
-- folding over an expression

exprFold :: (AExpr -> a -> a) -> a -> AExpr -> a
exprFold f v e@(APrim i t o args) =
  let v' = foldr (flip (exprFold f)) v args
  in f e v'
exprFold f v e@(AMethCall t i m args) =
  let v' = foldr (flip (exprFold f)) v args
  in f e v'
exprFold f v e@(ATuple t elems) =
  let v' = foldr (flip (exprFold f)) v elems
  in f e v'
exprFold f v e@(ATupleSel t expr n) =
  let v' = exprFold f v expr
  in f e v'
exprFold f v e@(ANoInlineFunCall t i fun args) =
  let v' = foldr (flip (exprFold f)) v args
  in f e v'
exprFold f v e@(AFunCall t i fun isC args) =
  let v' = foldr (flip (exprFold f)) v args
  in f e v'
exprFold f v e = f e v

-- ---------------

-- action to action transform instead of expression to expression
class AActions a where
    mapAActions :: (AAction -> AAction) -> a -> a

instance (AActions a, AActions b) => AActions (a, b) where
    mapAActions f (a, b) = (mapAActions f a, mapAActions f b)

instance (AActions b) => AActions [b] where
    mapAActions f l = map (mapAActions f) l

instance AActions AAction where
    mapAActions f = f

instance AActions ARule where
    mapAActions f (ARule rid rps d wp p as asmps splitorig) = ARule rid rps d wp p (mapAActions f as) (mapAActions f asmps) splitorig

instance AActions AAssumption where
    mapAActions f asmp@(AAssumption { assump_actions = as }) = asmp { assump_actions = mapAActions f as }

instance AActions AIFace where
    mapAActions f d@(AIDef mid is wp p def fi asmps) = d { aif_assumps = mapAActions f asmps }
    mapAActions f (AIAction is wp p id rs fi) = AIAction is wp p id (mapAActions f rs) fi
    mapAActions f (AIActionValue is wp p id rs def fi) = AIActionValue is wp p id (mapAActions f rs) def fi
    mapAActions f c@(AIClock { }) = c
    mapAActions f r@(AIReset { }) = r
    mapAActions f r@(AIInout { }) = r

instance AActions APackage where
    mapAActions f pack = pack {
        apkg_interface = mapAActions f (apkg_interface pack),
        apkg_rules     = mapAActions f (apkg_rules pack)
    }


-- ---------------

-- rule to rule transform instead of expression to expression
class ARules a where
    mapARules :: (ARule -> ARule) -> a -> a

instance (ARules a, ARules b) => ARules (a, b) where
    mapARules f (a, b) = (mapARules f a, mapARules f b)

instance (ARules b) => ARules [b] where
    mapARules f l = map (mapARules f) l

instance ARules ARule where
    mapARules f = f

instance ARules AIFace where
    mapARules f d@(AIDef {}) = d
    mapARules f (AIAction is wp p id rs fi) = AIAction is wp p id (mapARules f rs) fi
    mapARules f (AIActionValue is wp p id rs def fi) = AIActionValue is wp p id (mapARules f rs) def fi
    mapARules f c@(AIClock { }) = c
    mapARules f r@(AIReset { }) = r
    mapARules f r@(AIInout { }) = r

instance ARules APackage where
    mapARules f pack = pack {
        apkg_interface = mapARules f (apkg_interface pack),
        apkg_rules     = mapARules f (apkg_rules pack)
    }


-- ---------------

-- lift an AId mapping function to an AExpr mapping function
-- XXX why does this not map over method Ids, for instance?
aIdFnToAExprFn :: (AId -> AId) -> (AExpr -> AExpr)
aIdFnToAExprFn fn (APrim aid ty op args) =
    APrim (fn aid) ty op (mapAExprs (aIdFnToAExprFn fn) args)
aIdFnToAExprFn fn (AMethCall ty aid mid args) =
    AMethCall ty (fn aid) mid (mapAExprs (aIdFnToAExprFn fn) args)
aIdFnToAExprFn fn (AMethValue ty aid mid) =
    AMethValue ty (fn aid) mid
aIdFnToAExprFn fn (ATuple ty exprs) =
    ATuple ty (mapAExprs (aIdFnToAExprFn fn) exprs)
aIdFnToAExprFn fn (ATupleSel ty expr n) =
    ATupleSel ty (aIdFnToAExprFn fn expr) n
aIdFnToAExprFn fn (ANoInlineFunCall ty aid fun args) =
    ANoInlineFunCall ty (fn aid) fun (mapAExprs (aIdFnToAExprFn fn) args)
aIdFnToAExprFn fn (AFunCall ty aid fun isC args) =
    AFunCall ty (fn aid) fun isC (mapAExprs (aIdFnToAExprFn fn) args)
aIdFnToAExprFn fn (ATaskValue ty aid fun isC cookie) =
    ATaskValue ty (fn aid) fun isC cookie
aIdFnToAExprFn fn (ASPort ty aid) = ASPort ty (fn aid)
aIdFnToAExprFn fn (ASParam ty aid) = ASParam ty (fn aid)
aIdFnToAExprFn fn (ASDef ty aid) = ASDef ty (fn aid)
aIdFnToAExprFn fn (ASInt aid ty v) = ASInt (fn aid) ty v
aIdFnToAExprFn fn (ASReal aid ty v) = ASReal (fn aid) ty v
aIdFnToAExprFn fn (ASStr aid ty s) = ASStr (fn aid) ty s
aIdFnToAExprFn fn (ASAny ty (Just e)) = ASAny ty (Just ((aIdFnToAExprFn fn) e))
aIdFnToAExprFn fn (AMGate ty aid cid) = AMGate ty (fn aid) cid
aIdFnToAExprFn _ expr = expr -- identity function for everything without AIds

-- lift an AId mapping function to an AAction mapping function
aIdFnToAActionFn :: (AId -> AId) -> (AAction -> AAction)
aIdFnToAActionFn fn (ACall aid mid args) =
    ACall (fn aid) mid (mapAExprs (aIdFnToAExprFn fn) args)
aIdFnToAActionFn fn (AFCall aid fun isC args isA) =
    AFCall (fn aid) fun isC (mapAExprs (aIdFnToAExprFn fn) args) isA
aIdFnToAActionFn fn (ATaskAction aid fun isC cookie args temp ty isA) =
    let args' = mapAExprs (aIdFnToAExprFn fn) args
        temp' = (liftM fn) temp
    in ATaskAction (fn aid) fun isC cookie args' temp' ty isA

-- ---------------

-- topological sorting of ADefs
tsortADefs :: [ADef] -> [ADef]
tsortADefs ds =
--    trace ("tsortADefs enter " ++ show (length ds)) $
    -- ds_ids are the AIds from the input ADefs
    -- s is a OrdSet of AId from the input ADefs
    let
        ds_ids = (map adef_objid ds)
        s = S.fromList ds_ids
    -- g is a list of (AId, [AIds used by that ADef which are in 's'
    --   drop all other AIds (mostly AVars)
--        g = [(i, filter (`S.member` s) (aVars e)) | ADef i _ e <- ds ]
        g = zip ds_ids (map ((filter (`S.member` s)) . aVars . adef_expr) ds)
    -- tsort returns Left if there is a loop, Right if sorted
    in  case tsort g of
        Left is -> internalError ("tsortADefs: cyclic " ++ ppReadable is ++ ppReadable ds)
        Right is -> --trace ("tsortADefs exit " ++ show (length is)) $
    -- m is OrdMap of (AId of ADef, ADef) from input ADefs
            let m = M.fromList (zip ds_ids ds)
    -- get i is OrdMap lookup giving ADef in m from AId
                get i = case M.lookup i m of Just d -> d; Nothing -> internalError "tsortADefs: get"
    -- return ADefs in tsort-ed order removing AIds.
            in  map get is

-- ---------------

aBoolVar :: Id -> AExpr
aBoolVar i = ASDef aTBool i

aBoolPort :: Id -> AExpr
aBoolPort i = ASPort aTBool i

aNot :: AExpr -> AExpr
aNot = aNotLabel defaultAId

aAnd :: AExpr -> AExpr -> AExpr
aAnd = aAndLabel defaultAId

aOr :: AExpr -> AExpr -> AExpr
aOr = aOrLabel defaultAId

aNotLabel :: AId -> AExpr -> AExpr
aNotLabel _ (APrim aid t PrimBNot [e]) | t == aTBool = e
aNotLabel _ x                          | isTrue x    = aFalse
aNotLabel _ x                          | isFalse x   = aTrue
aNotLabel aid x                                      = APrim aid aTBool PrimBNot [x]

aAndLabel :: AId -> AExpr -> AExpr -> AExpr
aAndLabel _ x y                         | isTrue x                   = y
aAndLabel _ x y                         | isTrue y                   = x
aAndLabel _ x y                         | isFalse y || isFalse x     = aFalse
aAndLabel _ x y                         | x == y                     = x
aAndLabel aid (APrim _ t1 PrimBAnd es) (APrim _ t2 PrimBAnd fs)
                                        | t1 == aTBool, t2 == aTBool = APrim aid t1 PrimBAnd (es++fs)
aAndLabel aid x (APrim _ t PrimBAnd es) | t == aTBool                = APrim aid t PrimBAnd (x:es)
aAndLabel aid (APrim _ t PrimBAnd es) x | t == aTBool                = APrim aid t PrimBAnd (x:es)
aAndLabel aid x y                                                    = APrim aid aTBool PrimBAnd [x, y]

aAnds :: [AExpr] -> AExpr
aAnds = aAndsLabel defaultAId

aAndsLabel :: AId -> [AExpr] -> AExpr
aAndsLabel _ [] = internalError "ASyntaxUtil::aAnds null list"
aAndsLabel _ [e] = e
aAndsLabel aid es = if any isFalse es then aFalse else aAnds' (nub (filter (not . isTrue) es))
  where aAnds' []  = aTrue
        aAnds' [e] = e
        aAnds' es  = APrim aid aTBool PrimBAnd es


aOrLabel :: AId -> AExpr -> AExpr -> AExpr
aOrLabel _ x y                        | isFalse x                  = x
aOrLabel _ x y                        | isFalse y                  = y
aOrLabel _  x y                       | isTrue y || isTrue x       = aTrue
aOrLabel _  x y                       | x == y                     = x
aOrLabel aid (APrim _ t1 PrimBOr es) (APrim _ t2 PrimBOr fs)
                                      | t1 == aTBool, t2 == aTBool = APrim aid t1 PrimBOr (es++fs)
aOrLabel aid x (APrim _ t PrimBOr es) | t == aTBool                = APrim aid t  PrimBOr (x:es)
aOrLabel aid (APrim _ t PrimBOr es) x | t == aTBool                = APrim aid t  PrimBOr (x:es)
aOrLabel aid x y                                                   = APrim aid aTBool PrimBOr [x, y]


aOrs :: [AExpr] -> AExpr
aOrs = aOrsLabel defaultAId

aOrsLabel :: AId -> [AExpr] -> AExpr
aOrsLabel _ [] = internalError "ASyntaxUtil::aOrs null list"
aOrsLabel _ [e] = e
aOrsLabel aid es = if any isTrue es then aTrue else aOrs' (nub (filter (not . isFalse) es))
  where aOrs' []  = aFalse
        aOrs' [e] = e
        aOrs' es  = APrim aid aTBool PrimBOr es

-- ==============================
-- Generate-for block helpers (PR 6)

-- Input wire IDs driven by the surrounding module into an AGenStateArray.
genStateInputIds :: AGenBlock -> [AId]
genStateInputIds (AGenStateArray { ags_d_in = di, ags_lane_en = le, ags_en = en }) =
    [di, le, en]
genStateInputIds _ = []

-- Synthetic ADef summarizing the expression dependencies of AGenPack/AGenReduce
-- for dependency-walking passes (AUses, APaths). Wrapped in PrimConcat so
-- AUses.andUseCond never expands a generate-loop body into a rule UseCond.
genBlockSyntheticDefs :: AGenBlock -> [ADef]
genBlockSyntheticDefs (AGenPack { agp_out = o, agp_len = l, agp_elem_w = w,
                                  agp_body = b, agp_local_defs = lds }) =
    let ty = ATBit (normSizeExpr (l * w))
    in  lds ++ [ADef o ty (APrim o ty PrimConcat (b : map adef_expr lds)) []]
genBlockSyntheticDefs (AGenReduce { agr_out = o, agr_elem_w = w, agr_init = mIni,
                                    agr_body = b, agr_local_defs = lds }) =
    let ty = ATBit (normSizeExpr w)
    in  lds ++ [ADef o ty (APrim o ty PrimConcat (b : maybeToList mIni ++ map adef_expr lds)) []]
genBlockSyntheticDefs _ = []

-- Opaque terminal ADefs for AGenPack/AGenReduce outputs so SMT passes
-- (DisjointTest / optAndOrDefs) and lookup-based AOpt passes never fail on
-- missing defs or leak loop genvars into the SMT solver.
genBlockOpaqueDefs :: AGenBlock -> [ADef]
genBlockOpaqueDefs (AGenPack { agp_out = o, agp_len = l, agp_elem_w = w }) =
    let ty = ATBit (normSizeExpr (l * w))
    in  [ADef o ty (ASPort ty o) []]
genBlockOpaqueDefs (AGenReduce { agr_out = o, agr_elem_w = w }) =
    let ty = ATBit (normSizeExpr w)
    in  [ADef o ty (ASPort ty o) []]
genBlockOpaqueDefs _ = []

-- Construct the synthetic aggregate Reg-like AVInst representing an
-- AGenStateArray for AUses, ASchedule, APaths, AState, and ARenameIO:
--   read CF read, read SB write, write C write;
--   read  -> Q_OUT (Bit (n*w))
--   write -> D_IN (Bit (n*w)), LANE_EN (Bit n), EN (Bit 1).
genStateArrayVInst :: AGenBlock -> Maybe AVInst
genStateArrayVInst (AGenStateArray { ags_name = nm, ags_kind = kind,
                                     ags_len = len, ags_elem_w = ew,
                                     ags_clk = clk, ags_rst = mRst }) =
    let pos     = getIdPosition nm
        totSz   = normSizeExpr (len * ew)
        readId  = mkId pos (mkFString "read")
        writeId = mkId pos (mkFString "write")
        idCLK   = mkId noPosition (mkFString "_clk__1")
        idRST   = mkId noPosition (mkFString "RST")
        hasRst  = kind /= AGenRegUN
        vClk    = ClockInfo [(idCLK, Just (VName "CLK", Left False))] [] [] []
        vRst    = if hasRst
                  then ResetInfo [(idRST, (Just (VName "RST"), Just idCLK))] []
                  else ResetInfo [] []
        vargs   = ClockArg idCLK : [ ResetArg idRST | hasRst ]
        iargs   = clk : maybeToList mRst
        fRead   = Method { vf_name    = readId
                         , vf_clock   = Just idCLK
                         , vf_reset   = Nothing
                         , vf_mult    = 1
                         , vf_inputs  = []
                         , vf_outputs = [(VName "Q_OUT", [VPreg])]
                         , vf_enable  = Nothing }
        fWrite  = Method { vf_name    = writeId
                         , vf_clock   = Just idCLK
                         , vf_reset   = Nothing
                         , vf_mult    = 1
                         , vf_inputs  = [[(VName "D_IN", [VPreg])], [(VName "LANE_EN", [])]]
                         , vf_outputs = []
                         , vf_enable  = Just (VName "EN", []) }
        mci     = MethodConflictInfo { sCF  = [(readId, readId)]
                                     , sSB  = [(readId, writeId)]
                                     , sME  = []
                                     , sP   = []
                                     , sSBR = []
                                     , sC   = [(writeId, writeId)]
                                     , sEXT = [] }
        sched   = SchedInfo { methodConflictInfo   = mci
                            , rulesBetweenMethods  = []
                            , rulesBeforeMethods   = []
                            , clockCrossingMethods = [] }
        vmi     = mkVModInfo (VName (genRegKindAggModName kind))
                             vClk vRst vargs [fRead, fWrite] sched (VPathInfo [])
        mTypes  = [ ([], Nothing, [ATBit totSz])
                  , ([[ATBit totSz], [ATBit len]], Just aTBool, []) ]
    in  Just (AVInst { avi_vname       = nm
                     , avi_type        = ATAbstract idVReg []
                     , avi_user_import = False
                     , avi_meth_types  = mTypes
                     , avi_port_types  = M.empty
                     , avi_vmi         = vmi
                     , avi_iargs       = iargs
                     , avi_size_args   = []
                     , avi_iarray      = [] })
genStateArrayVInst _ = Nothing

-- Construct one concrete RegN/RegUN/RegA AVInst when unrolling an
-- AGenStateArray lane `k` in SimExpand.
mkConcreteRegVInst :: AId -> AGenRegKind -> Integer -> Integer
                   -> Maybe AExpr -> AExpr -> Maybe AExpr -> AVInst
mkConcreteRegVInst baseNm kind k w mInit clk mRst =
    let pos     = getIdPosition baseNm
        instNm  = mkId pos (mkFString (getIdBaseString baseNm ++ "_" ++ show k))
        readId  = mkId pos (mkFString "read")
        writeId = mkId pos (mkFString "write")
        idCLK   = mkId noPosition (mkFString "_clk__1")
        idRST   = mkId noPosition (mkFString "RST")
        hasRst  = kind /= AGenRegUN
        vClk    = ClockInfo [(idCLK, Just (VName "CLK", Left False))] [] [] []
        vRst    = if hasRst
                  then ResetInfo [(idRST, (Just (VName "RST"), Just idCLK))] []
                  else ResetInfo [] []
        initE   = fromMaybe (ASInt defaultAId (ATBit (SizeConst w)) (ilSizedDec w 0)) mInit
        (vargs, iargs) =
            if hasRst
            then ( [Param (VName "width"), Param (VName "init"), ClockArg idCLK, ResetArg idRST]
                 , [aNat w, initE, clk] ++ maybeToList mRst )
            else ( [Param (VName "width"), ClockArg idCLK]
                 , [aNat w, clk] )
        fRead   = Method { vf_name    = readId
                         , vf_clock   = Just idCLK
                         , vf_reset   = Nothing
                         , vf_mult    = 1
                         , vf_inputs  = []
                         , vf_outputs = [(VName "Q_OUT", [VPreg])]
                         , vf_enable  = Nothing }
        fWrite  = Method { vf_name    = writeId
                         , vf_clock   = Just idCLK
                         , vf_reset   = Nothing
                         , vf_mult    = 1
                         , vf_inputs  = [[(VName "D_IN", [VPreg])]]
                         , vf_outputs = []
                         , vf_enable  = Just (VName "EN", []) }
        mci     = MethodConflictInfo { sCF  = [(readId, readId)]
                                     , sSB  = [(readId, writeId)]
                                     , sME  = []
                                     , sP   = []
                                     , sSBR = [(writeId, writeId)]
                                     , sC   = []
                                     , sEXT = [] }
        sched   = SchedInfo { methodConflictInfo   = mci
                            , rulesBetweenMethods  = []
                            , rulesBeforeMethods   = []
                            , clockCrossingMethods = [] }
        vmi     = mkVModInfo (VName (genRegKindModName kind))
                             vClk vRst vargs [fRead, fWrite] sched (VPathInfo [])
        mTypes  = [ ([], Nothing, [ATBit (SizeConst w)])
                  , ([[ATBit (SizeConst w)]], Just aTBool, []) ]
    in  AVInst { avi_vname       = instNm
               , avi_type        = ATAbstract idVReg []
               , avi_user_import = False
               , avi_meth_types  = mTypes
               , avi_port_types  = M.empty
               , avi_vmi         = vmi
               , avi_iargs       = iargs
               , avi_size_args   = []
               , avi_iarray      = [] }
