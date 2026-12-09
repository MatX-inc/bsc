module ACheck(aMCheck, aSMCheck, aSignalCheck, aSMethCheck) where

import PPrint
import IntLit
import ErrorUtil(internalError)
import Prim
import ASyntax
import ASyntaxUtil
import DefProp(defPropsIsLocalParam)
import VModInfo(VArgInfo(..), VName(..), isParam)
import BackendNamingConventions(isRegInst)
import Params(isConstAExpr, isConstOp)
import SizeDomain(ReqDomain, mkReqDomain, reqSizeEq)
import Data.Maybe(isNothing)
import qualified Data.Map as M
import qualified Data.Set as S
import Data.List(genericLength)
import qualified Data.List as L
import PreIds(idInout_)
import Debug.Trace

-- Compare two ASizes modulo algebraic product expansion and the module's
-- requirement-derived equalities.
eqASize :: Maybe ReqDomain -> ASize -> ASize -> Bool
eqASize Nothing   s1 s2 = sizeAlgEq s1 s2
eqASize (Just rd) s1 s2 = sizeAlgEq s1 s2 || reqSizeEq rd s1 s2

eqAType :: Maybe ReqDomain -> AType -> AType -> Bool
eqAType mrd (ATBit s1) (ATBit s2) = eqASize mrd s1 s2
eqAType mrd (ATArray s1 t1) (ATArray s2 t2) = eqASize mrd s1 s2 && eqAType mrd t1 t2
eqAType mrd (ATTuple ts1) (ATTuple ts2) =
    length ts1 == length ts2 && and (zipWith (eqAType mrd) ts1 ts2)
eqAType mrd (ATAbstract i1 ss1) (ATAbstract i2 ss2) =
    i1 == i2 && length ss1 == length ss2 && and (zipWith (eqASize mrd) ss1 ss2)
eqAType _ t1 t2 = t1 == t2

allSameAType :: Maybe ReqDomain -> [AType] -> Bool
allSameAType _   []     = True
allSameAType mrd (t:ts) = all (eqAType mrd t) ts

-- type check the the state elements, definitions, rules and interface
aMCheck :: APackage -> Bool
aMCheck apkg =
        all (chkAVInst mrd defMap hasSizeParams) (apkg_state_instances apkg)
        && all (chkADef mrd) (apkg_local_defs apkg)
        && all (chkARule mrd) (apkg_rules apkg)
        && all (chkAIface mrd) (apkg_interface apkg)
        && all (chkAGenBlock mrd) (apkg_gen_blocks apkg)
  where
    sizeParams = apkg_size_params apkg
    hasSizeParams = not (null sizeParams)
    mrd = if hasSizeParams
          then Just (mkReqDomain sizeParams (apkg_size_reqs apkg))
          else Nothing
    defMap = M.fromList [ (i, d) | d@(ADef i _ _ _) <- apkg_local_defs apkg ]

        -- XXX when module parameters carry an expr for default value,
        -- XXX check that here

        -- XXX if we wanted, we could check that the port list and
        -- XXX the VArgInfo at the top-level agree on types
        -- XXX (e.g., clock to clock, reset to reset)


-- type check the state elements, definitions and foreign function calls
-- scheduled package
aSMCheck :: ASPackage -> Bool
aSMCheck asp =
        all (chkAVInst mrd defMap hasSizeParams) (aspkg_state_instances asp)
        && all (chkADef mrd) (aspkg_values asp)
        && all (chkADef mrd) (aspkg_inout_values asp)
        && all (chkAForeignBlock mrd) (aspkg_foreign_calls asp)
        && all (chkAGenBlock mrd) (aspkg_gen_blocks asp)
        && chkDupWires asp
        -- XXX when module parameters carry an expr for default value,
        -- XXX check that here
  where
    sizeParams = aspkgSizeParams asp
    hasSizeParams = not (null sizeParams)
    mrd = if hasSizeParams
          then Just (mkReqDomain sizeParams (aspkg_size_reqs asp))
          else Nothing
    defMap = M.fromList [ (i, d) | d@(ADef i _ _ _) <- aspkg_values asp ]

chkAGenBlock :: Maybe ReqDomain -> AGenBlock -> Bool
chkAGenBlock mrd gb =
    let chkE e = eqAType mrd (chkAExpr mrd e) (aType e)
    in  case gb of
          AGenPack { agp_body = b, agp_local_defs = lds } ->
              chkE b && all (chkADef mrd) lds
          AGenReduce { agr_init = mIni, agr_body = b, agr_local_defs = lds } ->
              maybe True chkE mIni && chkE b && all (chkADef mrd) lds
          AGenStateArray { ags_init = mIni, ags_local_defs = lds } ->
              maybe True chkE mIni && all (chkADef mrd) lds
          AGenRule { agrl_guard = g, agrl_val = v } ->
              chkE g && chkE v

-- make sure a wire is never defined twice in an ASPackage
chkDupWires :: ASPackage -> Bool
chkDupWires asp = tracePP "chkDupWires" dup_set (S.null dup_set)
  where (dup_set, _) = L.foldl' step_sets (S.empty, S.empty) all_names
        step_sets (dup_set, name_set) i | i `S.member` name_set = (S.insert i dup_set, name_set)
                                        | otherwise = (dup_set, S.insert i name_set)
        def_names  = [ i | ADef i _ _ _ <- aspkg_values asp ]
        state_outs = map fst (aspkg_state_outputs asp)
        params     = map fst (aspkg_parameters asp)
        inputs     = map fst (aspkg_inputs asp)
        inouts     = map fst (aspkg_inouts asp)
        all_names  = def_names ++ state_outs ++ params ++ inputs ++ inouts

-----

chkAVInst :: Maybe ReqDomain -> M.Map AId ADef -> Bool -> AVInst -> Bool
chkAVInst mrd defMap hasSizeParams aa =
  let
      -- Verify a parameter expression is constant, resolving DefP_LocalParam
      -- helpers (and, for inlined register init values in size-parameterized
      -- modules, wire helpers) cycle-safely against defMap.
      isConstViaDefs allowWireDef vis (ASDef _ i)
        | S.member i vis = False
        | otherwise =
            case M.lookup i defMap of
              Just (ADef _ _ rhs props)
                | defPropsIsLocalParam props || allowWireDef ->
                    isConstViaDefs allowWireDef (S.insert i vis) rhs
              _ -> False
      isConstViaDefs allowWireDef vis (APrim _ _ op es) =
          isConstOp op && all (isConstViaDefs allowWireDef vis) es
      isConstViaDefs allowWireDef vis (AFunCall _ _ fn False es) | fn == clog2FunName =
          all (isConstViaDefs allowWireDef vis) es
      isConstViaDefs _ _ e = isConstAExpr [] e

      hasLocalParamRef (ASDef _ i) =
          case M.lookup i defMap of
            Just (ADef _ _ _ props) -> defPropsIsLocalParam props
            Nothing                 -> False
      hasLocalParamRef (APrim _ _ _ es) = any hasLocalParamRef es
      hasLocalParamRef (AFunCall _ _ _ _ es) = any hasLocalParamRef es
      hasLocalParamRef _ = False

      chkParam (ai, e) =
          let t = chkAExpr mrd e
              allowWireDef = isRegInst aa && hasSizeParams && ai == Param (VName "init")
              ok | allowWireDef || hasLocalParamRef e = isConstViaDefs allowWireDef S.empty e
                 | otherwise                          = isConstAExpr [] e
          in  ok && (isBit t || isString t || isReal t)
      paramArgs = [ p | p@(ai, _) <- getInstArgs aa, isParam ai ]
  in
    (tracePP "chkAVInst Params" aa $ all chkParam paramArgs) &&
    (tracePP "chkAVInst Ports"  aa $ all (isBitOrInout_ . chkAExpr mrd) (getPorts aa)) &&
    (tracePP "chkAVInst Clocks" aa $ all (isClock . chkAExpr mrd) (getClocks aa)) &&
    (tracePP "chkAVInst Resets" aa $ all (isReset . chkAExpr mrd) (getResets aa)) &&
    (tracePP "chkAVInst Inouts" aa $ all (isInout_ . chkAExpr mrd) (getInouts aa))


chkADef :: Maybe ReqDomain -> ADef -> Bool
chkADef mrd aa@(ADef _ t e _) =
    let et = chkAExpr mrd e
    in if eqAType mrd t et
        then True
        else internalError ("chkADef "
                ++ ppReadable aa
                ++ ": (" ++ show aa ++ ") "
                ++ ppReadable t ++ " /= " ++ ppReadable et)

chkARule :: Maybe ReqDomain -> ARule -> Bool
chkARule mrd aa@(ARule _ _ _ _ p as asmps _) =
    tracePP "chkARule" aa $ chkAExpr mrd p == aTBool && all (chkAAction mrd) as && all (chkAAssumption mrd) asmps

chkAAssumption :: Maybe ReqDomain -> AAssumption -> Bool
chkAAssumption mrd aa@(AAssumption p as) =
    tracePP "chkAAssumption" aa $ chkAExpr mrd p == aTBool && all (chkAAction mrd) as

chkAIface :: Maybe ReqDomain -> AIFace -> Bool
chkAIface mrd aa@(AIDef { aif_value = d,
                      aif_assumps = asmps  }) =
    tracePP "chkAIface AIDef" aa $ chkADef mrd d && all (chkAAssumption mrd) asmps

chkAIface mrd aa@(AIAction { aif_body = rs }) =
    tracePP "chkAIface AIAction" aa $ all (chkARule mrd) rs

chkAIface mrd aa@(AIActionValue { aif_value = d, aif_body = rs }) =
    tracePP "chkAIface AIActionValue" aa $ (all (chkARule mrd) rs) && (chkADef mrd d)

chkAIface _ aa@(AIClock { aif_clock = c }) =
    tracePP "chkAIface AIClock" aa $ chkAClock c

chkAIface _ aa@(AIReset { aif_reset = r }) =
    tracePP "chkAIface AIReset" aa $ chkAReset r

chkAIface _ aa@(AIInout { aif_inout = r }) =
    tracePP "chkAIface AIInout" aa $ chkAInout r

chkCond :: AType -> Bool
chkCond = isBit1

-- A method argument must either be a Bit-typed expression (a single
-- hardware input port) or an ATuple of Bit-typed elements (one per
-- hardware input port, for SplitPorts arguments).
chkMethArg :: Maybe ReqDomain -> AExpr -> Bool
chkMethArg mrd e = case chkAExpr mrd e of
                     ATTuple ts -> all isBit ts
                     t          -> isBit t

chkAAction :: Maybe ReqDomain -> AAction -> Bool
chkAAction mrd aa@(ACall i m (c:es)) =
    tracePP "chkAAction ACall" aa $
        all (chkMethArg mrd) es && chkCond (chkAExpr mrd c)
chkAAction mrd afc@(AFCall { aact_objid = i, aact_args = (c:es) }) =
    tracePP "chkAAction AFCall" afc $
        chkCond (chkAExpr mrd c) && all (isForeignArg . chkAExpr mrd) es
chkAAction mrd ata@(ATaskAction { aact_args = (c:es) }) =
    tracePP "chkAAction ATaskAction" ata $
        chkCond (chkAExpr mrd c) && all (isForeignArg . chkAExpr mrd) es
chkAAction _ _ = False

chkAForeignBlock :: Maybe ReqDomain -> AForeignBlock -> Bool
chkAForeignBlock mrd (clks, fcalls) = all (chkAForeignCall mrd) fcalls

chkAForeignCall :: Maybe ReqDomain -> AForeignCall -> Bool
chkAForeignCall mrd afc@(AForeignCall id fun (c:es) _ _) =
    tracePP "chkAForeignCall" afc $ (chkCond (chkAExpr mrd c)) && all (isForeignArg . chkAExpr mrd) es
chkAForeignCall _ afc = False

chkAExpr :: Maybe ReqDomain -> AExpr -> AType
chkAExpr mrd e@(APrim _ t PrimMul es) =
        let ts = map (chkAExpr mrd) es
            -- getBit (ATBit n) = n
            -- getBit _ = internalError("ACheck checkAExpr.getBit" ++ (show e))
        -- multiplication can widen or narrow the result
        in  if all isBit ts && isBit t  -- && sum (map getBit ts) == getBit t
            then
                t
            else
                internalError ("chkAExpr * : " ++ ppReadable e)
chkAExpr mrd e@(APrim _ t PrimQuot es) =
        let ts = map (chkAExpr mrd) es
            getBit (ATBit n) = n
            getBit _ = internalError("ACheck checkAExpr.getBit" ++ (show e))
        in  if all isBit ts && isBit t && eqASize mrd (getBit t) (getBit (ts!!0))
            then
                t
            else
                internalError ("chkAExpr * : " ++ ppReadable e)
chkAExpr mrd e@(APrim _ t PrimRem es) =
        let ts = map (chkAExpr mrd) es
            getBit (ATBit n) = n
            getBit _ = internalError("ACheck checkAExpr.getBit" ++ (show e))
        in  if all isBit ts && isBit t && eqASize mrd (getBit t) (getBit (ts!!1))
            then
                t
            else
                internalError ("chkAExpr * : " ++ ppReadable e)
chkAExpr mrd e@(APrim _ t PrimConcat es) =
        let ts = map (chkAExpr mrd) es
            getBit (ATBit n) = normSizeExpr n
            getBit _ = internalError("ACheck checkAExpr.getBit" ++ (show e))
        in  if all isBit ts && isBit t && eqASize mrd (sum (map getBit ts)) (getBit t)
            then
                t
            else
                if not (isBit t) then internalError ("chkAExpr ++: result not bit type (" ++ ppString t ++ "): " ++ ppReadable e)
                else if not (all isBit ts) then internalError ("chkAExpr ++: some args not bit type (" ++ ppString ts ++ "): " ++ ppReadable e)
                else internalError ("chkAExpr ++: expression bitsize (" ++ ppString (getBit t) ++ ") does not match sum of args bitsizes (" ++ ppString (sum (map getBit ts)) ++ ") from (" ++ ppString ts ++ "): " ++ ppReadable e)
chkAExpr mrd e@(APrim _ t PrimRepeat [cnt, val]) =
        let tc = chkAExpr mrd cnt
            tv = chkAExpr mrd val
        in  if isBit tc && isBit tv && isBit t
            then t
            else internalError ("chkAExpr repeat: " ++ ppReadable (e, tc, tv, t))
chkAExpr mrd e@(APrim _ t op es) | isRelOp op =
        let ts = map (chkAExpr mrd) es
        in  if t == aTBool && all isBit ts && allSameAType mrd ts
                then t
                else internalError ("chkAExpr: relop " ++ ppReadable (e, t, ts))
chkAExpr mrd e@(APrim _ t op [v]) | op == PrimSignExt || op == PrimZeroExt =
        case (chkAExpr mrd v, t) of
        (ATBit n, ATBit m)
          | SizeConst d <- normSizeExpr (expandSizeMul m - expandSizeMul n) ->
              if d >= 0 then t else internalError ("chkAExpr: " ++ ppReadable (e, chkAExpr mrd v, t))
          | otherwise -> t
        _ -> internalError ("chkAExpr: " ++ ppReadable (e, chkAExpr mrd v, t))
chkAExpr mrd e@(APrim _ t PrimIf (c:es)) =
    if all ((compatTypesWthStr mrd t) . chkAExpr mrd) es && chkAExpr mrd c == aTBool
    then t
    else internalError ("chkAExpr: if " ++ ppReadable (e, t))
chkAExpr mrd e@(APrim _ t op es) | op == PrimPriMux || op == PrimMux =
        if f es
                then t
                else internalError ("chkAExpr: mux " ++ ppReadable t ++ ppReadable e)
  where f [] = True
        f (c:x:xs) = chkAExpr mrd c == aTBool && compatTypesWthStr mrd (chkAExpr mrd x)  t && f xs
        f _ = internalError "chkAExpr mux"
-- XXX could check a little more
chkAExpr mrd e@(APrim _ t PrimCase (x:v:ces)) =
        if compatTypesWthStr mrd (chkAExpr mrd v) t && chk ces
                then t
                else internalError ("chkAExpr: case " ++ ppReadable e)
  where chk [] = True
        chk (c:e:ces) = eqAType mrd (chkAExpr mrd c) te && compatTypesWthStr mrd (chkAExpr mrd e) t && chk ces
        chk _ = False
        te = chkAExpr mrd x


chkAExpr mrd e@(APrim _ t PrimExtract es) =
        if all (isBit . chkAExpr mrd) es
                then t
                else internalError ("chkAExpr: extract " ++ ppReadable e)
chkAExpr mrd e@(APrim _ t op [e1, e2]) | isShift op =
        if eqAType mrd (chkAExpr mrd e1) t {- XXX && chkAExpr e2 == aTNat-}
                then t
                else internalError ("chkAExpr: shift " ++ ppReadable e)

chkAExpr mrd e@(APrim _ arr_ty PrimBuildArray elem_es) =
    case arr_ty of
      ATArray sz elem_ty ->
          if not (eqASize mrd (genericLength elem_es) sz)
          then internalError ("chkAExpr: array size: " ++ ppReadable e)
          else if all ((compatTypesWthStr mrd elem_ty) . chkAExpr mrd) elem_es
               then arr_ty
               else internalError ("chkAExpr: array elems: " ++ ppReadable e ++
                                   ppReadable elem_ty ++
                                   ppReadable (map (chkAExpr mrd) elem_es))
      _ -> internalError ("chkAExpr: array type: " ++ ppReadable (arr_ty, e))
chkAExpr mrd e@(APrim _ ret_ty PrimArrayDynSelect es) =
  let err = internalError ("chkAExpr: array select: " ++ ppReadable e)
  in  case es of
        [arr_e, idx_e] ->
            case (chkAExpr mrd arr_e, chkAExpr mrd idx_e) of
              (ATArray _ elem_ty, ATBit idx_sz)
                | compatTypesWthStr mrd ret_ty elem_ty && isConcreteSize idx_sz -> ret_ty
                | compatTypesWthStr mrd ret_ty elem_ty ->
                    internalError ("chkAExpr: PrimArrayDynSelect requires concrete index width: " ++
                                   ppReadable e)
              _ -> err
        _ -> err
chkAExpr _ e@(APrim _ ret_ty PrimArrayDynUpdate es) =
  -- These should not exist after IExpand
  internalError ("chkAExpr: array update: " ++ ppReadable e)
{-
  let err = internalError ("chkAExpr: array update: " ++ ppReadable e)
  in  case es of
        [arr_e, idx_e, val_e] ->
            case (chkAExpr arr_e) of
              arr_ty@(ATArray sz elem_ty) ->
                  if ((compatTypesWthStr ret_ty arr_ty) &&
                      (compatTypesWthStr elem_ty (chkAExpr val_e)) &&
                      isBit (chkAExpr idx_e))
                  then ret_ty
                  else err
              _ -> err
        _ -> err
-}

chkAExpr mrd e@(APrim _ t PrimStringConcat es)
   | all isStringType (t : map (chkAExpr mrd) es) = t
   | otherwise = internalError ("chkAExpr: string prim " ++ ppReadable (e, t, map (chkAExpr mrd) es))

-- all other primitives
chkAExpr mrd e@(APrim _ t op es) =
        if all ((eqAType mrd t) . chkAExpr mrd) es
                then t
                else internalError ("chkAExpr: other " ++ ppReadable (e, t, map (chkAExpr mrd) es))

chkAExpr mrd e@(AMethCall t _ _ es) =
        if all (chkMethArg mrd) es
                then t
                else internalError ("chkAExpr: methcall " ++ ppReadable e)
chkAExpr mrd e@(AFunCall { ae_type = t, ae_args = es }) =
        if all (isForeignArg . chkAExpr mrd) es
                then t
                else internalError ("chkAExpr: funcall " ++ ppReadable e)

-- Symbolic two's-complement negative constant on a parameterized width
-- (emitted with 1-extension in Verilog and masked to 2^w in SimExpand):
chkAExpr _ (ASInt _ t@(ATBit sz) (IntLit _ _ i)) | i < 0 && not (isConcreteSize sz) = t
chkAExpr _ (ASInt _ _ (IntLit _ _ i)) | i < 0 =
        internalError ("chkAExpr: negative constant: " ++ show i)
chkAExpr _ (ASInt _ t@(ATBit (SizeConst sz)) (IntLit _ _ i)) =
        -- check that "log2(i+1) <= sz"
        -- or, in otherwords, "2^sz >  i"
        if (2^sz > i)
        then t
        else internalError ("chkAExpr: integer does not fit in size: " ++
                            ppReadable (i,sz))
chkAExpr _ (ASInt _ t@(ATBit _) (IntLit _ _ _)) = t
chkAExpr _ (ASInt _ t (IntLit _ _ i)) =
        internalError ("chkAExpr: non-bit integer: " ++ ppReadable (t,i))

chkAExpr _ e@(ASClock t c) =
         if chkAClock c
           then t
           else internalError ("chkAExpr: invalid clock: " ++ ppReadable e)

chkAExpr _ e@(ASReset t r) =
        if chkAReset r
           then t
           else internalError ("chkAExpr: invalid reset: " ++ ppReadable e)

chkAExpr _ e@(ASInout t r) =
        if chkAInout r
           then t
           else internalError ("chkAExpr: invalid inout: " ++ show e)

chkAExpr _ e@(AMGate t _ _) =
        if isBit1 t
        then t
        else internalError ("chkAExpr: invalid clock gate: " ++ ppReadable e)

chkAExpr _ e = aType e

chkAClock :: AClock -> Bool
chkAClock (AClock { aclock_osc = osc, aclock_gate = gate }) = isBit1 (aType osc) && isBit1 (aType gate)

chkAReset :: AReset -> Bool
chkAReset (AReset { areset_wire = wire }) = isBit1 (aType wire)

chkAInout :: AInout -> Bool
chkAInout (AInout { ainout_wire = wire }) = isInout_ (aType wire)

isBit :: AType -> Bool
isBit (ATBit _) = True
isBit _ = False

isBit1 :: AType -> Bool
isBit1 (ATBit sz) = (sz == 1)
isBit1 _ = False

isString :: AType -> Bool
isString (ATString _) = True
isString _ = False

isReal :: AType -> Bool
isReal (ATReal) = True
isReal _ = False

isClock :: AType -> Bool
isClock t = t == aTClock

isReset :: AType -> Bool
isReset t = t == aTReset

isInout_ :: AType -> Bool
isInout_ (ATAbstract i _) = i == idInout_
isInout_ _ = False

isForeignArg :: AType -> Bool
isForeignArg  e = isBit e || isString e || isReal e
--isBitOrString :: AType -> Bool
--isBitOrString e = isBit e || isString e
isBitOrInout_ :: AType -> Bool
isBitOrInout_ e = isBit e || isInout_ e

-- compare 2 types considering string sizes
compatTypesWthStr :: Maybe ReqDomain -> AType -> AType -> Bool
compatTypesWthStr _   (ATString ms1) (ATString ms2) = isNothing ms1 || isNothing ms2 || ms1 == ms2
compatTypesWthStr mrd (ATArray sz1 t1) (ATArray sz2 t2) = eqASize mrd sz1 sz2 && compatTypesWthStr mrd t1 t2
compatTypesWthStr mrd t1 t2                         = eqAType mrd t1 t2


isRelOp :: PrimOp -> Bool
isRelOp p = p `elem` [ PrimEQ, PrimULE, PrimULT, PrimSLE, PrimSLT, PrimEQ3 ]

isShift :: PrimOp -> Bool
isShift p = p `elem` [ PrimSL, PrimSRL, PrimSRA ]

tracePP :: Show a => String -> a -> Bool -> Bool
tracePP s x True = True
tracePP s x False = trace ("acheck:" ++ s ++ "\n" ++ show x) False

------
-- Check that the names used in expression are all defined.
--
-- Available names:
--   ps = instantiation parameters
--   is = module inputs (clk, rst, method arguments, imported interface port)
--   ds = defined signals
--   souts = signal names created to attach to submodule ports
-- Expressions:
--   insts = expressions to instantiation
--   ds = expressions defining signals
--   fs = foreign function calls
--
-- Returns any names that are used but not defined.
--
aSignalCheck :: ASPackage -> [AId]
aSignalCheck (ASPackage _ fmod ps _ _ is ios insts souts ds iods fs _ _ _ gbs) =
    let
        pnames = [ i | (i,_) <- ps ]
        inames = [ i | (i,_) <- is ]
        ionames= [ i | (i,_) <- ios ]
        dnames = [ i | ADef i _ _ _ <- ds ]
        snames = [ i | (i,_) <- souts ]
        gbDefs = concatMap genBlockOutIds gbs
        -- used in ASDef
        defs = dnames ++ gbDefs
        -- used in ASPort
        ports = inames ++ snames ++ ionames ++ gbDefs
        -- used in ASParam
        params = pnames

        -- XXX if parameters carried expressions for their default values,
        -- XXX we would check those uses here

        iexprs = concatMap avi_iargs insts
        dexprs = [ e | ADef i _ e _ <- ds ]
        iodexprs = [ e | ADef i _ e _ <- iods ]
        fexprs = concat [ clks ++ es ++ rsts | (clks, fcalls) <- fs,
                                               AForeignCall _ _ es _ rsts <- fcalls ]

        exprs = fexprs ++ iexprs ++ dexprs ++ iodexprs
        -- build set from the list
        defSet   = S.fromList defs
        portSet  = S.fromList ports
        paramSet = S.fromList params

        checkGenBlock gb =
            let gv = genBlockGenVar gb
                pSet' = S.insert gv paramSet
                (lDefs, gExprs) = case gb of
                  AGenPack { agp_body = b, agp_local_defs = lds } ->
                      (lds, b : [ e | ADef _ _ e _ <- lds ])
                  AGenReduce { agr_init = ini, agr_body = b, agr_local_defs = lds } ->
                      (lds, maybe [] (:[]) ini ++ b : [ e | ADef _ _ e _ <- lds ])
                  AGenStateArray { ags_init = ini, ags_clk = c, ags_rst = mr,
                                   ags_d_in = di, ags_lane_en = le, ags_en = en,
                                   ags_local_defs = lds } ->
                      (lds, maybe [] (:[]) ini ++ c : maybe [] (:[]) mr ++
                            [ASDef aTBool di, ASDef aTBool le, ASDef aTBool en] ++
                            [ e | ADef _ _ e _ <- lds ])
                  AGenRule { agrl_guard = g, agrl_val = v } ->
                      ([], [g, v])
                dSet' = S.union defSet (S.fromList [ i | ADef i _ _ _ <- lDefs ])
            in  checkUses dSet' portSet pSet' gExprs

    in
        checkUses defSet portSet paramSet exprs ++ concatMap checkGenBlock gbs


-- return The list of all names not referenced in the given environments
checkUses :: S.Set AId -> S.Set AId -> S.Set AId -> [AExpr] -> [AId]
checkUses ds is ps es = concatMap (checkUse ds is ps) es

checkUse :: S.Set AId -> S.Set AId -> S.Set AId -> AExpr -> [AId]
checkUse ds is ps (APrim _ _ _ es)     = checkUses ds is ps es
checkUse ds is ps (AMethCall _ i m es) = checkUses ds is ps es  -- XXX check i and m ?
checkUse ds is ps (AMethValue _ i m)   = [] -- XXX check i and m ?
checkUse ds is ps (ATuple _ es)        = checkUses ds is ps es
checkUse ds is ps (ATupleSel _ e _)    = checkUse ds is ps e
checkUse ds is ps (ANoInlineFunCall _ _ _ es) = checkUses ds is ps es
checkUse ds is ps (AFunCall { ae_args = es }) = checkUses ds is ps es
-- because all of the expressions used are used by the ATaskAction
checkUse ds is ps (ATaskValue { })     = []
checkUse ds is ps (ASPort _ i)         = if (S.member i is) then [] else [i]
checkUse ds is ps (ASParam _ i)        = if (S.member i ps) then [] else [i]
checkUse ds is ps (ASDef _ i)          = if (S.member i ds) then [] else [i]
checkUse ds is ps (ASInt _ _ _)        = []
checkUse ds is ps (ASReal _ _ _)       = []
checkUse ds is ps (ASStr _ _ _)        = []
checkUse ds is ps (ASAny _ Nothing)    = []
checkUse ds is ps (ASAny _ (Just e))   = internalError ("aSignalCheck surviving ASAny: " ++ ppReadable e)
checkUse ds is ps (ASClock _ (AClock { aclock_osc = osc, aclock_gate = gate})) =
                                       (checkUse ds is ps osc) ++ (checkUse ds is ps gate)
checkUse ds is ps (ASReset _ (AReset { areset_wire = wire })) =
                                       checkUse ds is ps wire
checkUse ds is ps (ASInout _ (AInout { ainout_wire = wire })) =
                                       checkUse ds is ps wire
checkUse ds is ps (AMGate _ i c) = []  -- XXX check i and c ?

------

-- After aState, method calls should all have been converted to port
-- connections to submodules.  AMethCall and AMethValue should not
-- exist in the ASPackage.  Task and foreign function calls can still
-- exist.

-- AMOsc, AMGate, AMReset should also have been converted to port
-- connections.

aSMethCheck :: ASPackage -> Bool
aSMethCheck (ASPackage _ _ _ _ _ _ _ ss _ ds iods fs _ _ _ gbs) =
    all chkMethAVInst ss  &&
    all chkMethADef ds    &&
    all chkMethADef iods  &&
    all chkMethAForeignBlock fs &&
    all chkMethAGenBlock gbs

chkMethAGenBlock :: AGenBlock -> Bool
chkMethAGenBlock gb = all chkMethAExpr (findAExprs (:[]) gb)


chkMethAExpr :: AExpr -> Bool
chkMethAExpr e@(AMethCall { }) =
    internalError ("chkMethAExpr: methcall " ++ ppReadable e)
chkMethAExpr e@(AMethValue { }) =
    internalError ("chkMethAExpr: methvalue " ++ ppReadable e)
chkMethAExpr e@(AMGate { }) =
    internalError ("chkMethAExpr: mgate " ++ ppReadable e)
chkMethAExpr (APrim _ _ _ es) = all chkMethAExpr es
chkMethAExpr (AFunCall { ae_args = es }) = all chkMethAExpr es
chkMethAExpr (ATaskValue { }) = True
-- Others don't have arguments to recurse
chkMethAExpr _ = True

-- Check the expressions in defs
chkMethADef :: ADef -> Bool
chkMethADef (ADef _ _ e _) = chkMethAExpr e

-- Check the expressions in instantiations
chkMethAVInst :: AVInst -> Bool
chkMethAVInst aa =
    all chkMethAExpr (getPorts aa) &&
    all chkMethAExpr (getInouts aa) &&
    all chkMethAExpr (getClocks aa) &&
    all chkMethAExpr (getResets aa)

-- Check the expressions in foreign blocks
chkMethAForeignBlock :: AForeignBlock -> Bool
chkMethAForeignBlock (clks, fcalls) = all chkMethAForeignCall fcalls

chkMethAForeignCall :: AForeignCall -> Bool
chkMethAForeignCall (AForeignCall _ _ es _ rsts) =
    all chkMethAExpr (es ++ rsts)
