module AVeriQuirks (aVeriQuirks) where

import Data.List( tails, partition)
import Data.Maybe(catMaybes, isJust)
import IntegerUtil(integerAnd, integerOr)
import Util(itos, makePairs)
import PPrint
import IntLit
import ErrorUtil(internalError)
import Position
import Flags(Flags, keepAddSize, removePrimModules, useNegate, readableMux)
import Id
import PreIds(idUnsigned)
import FStringCompat(mkFString)
import Control.Monad(when)
import Control.Monad.State(State, evalState, gets, get, put)
import qualified Data.Map as M
import qualified Data.Set as S
import Prim
import DefProp(DefProp(DefP_LocalParam), defPropsHasNoCSE, defPropsIsLocalParam)
import ASyntax
import ASyntaxUtil
import VModInfo(isParam, isSizeParam)
import BackendNamingConventions(isInlinedRegInst)
import ForeignFunctions(isAVId, fromAVId)
-- import AOpt(aOptBoolExpr)
import SignalNaming
import SizeDomain(ReqDomain, mkReqDomain, reqSizeEq)
import Debug.Trace(traceM)



-- =====
-- Naming conventions
aVeriQuirksPref :: String
aVeriQuirksPref = "__q"

debug :: Bool
--debug = True
debug = False

-- =====
-- State for the Monad

data QState = QState {
  -- flags
    qs_keepAddSize   :: Bool,
    qs_rmPrimModules :: Bool,
    qs_useNegate     :: Bool,
    qs_readableMux   :: Bool,
    qs_sizeParams    :: S.Set AId,
    qs_reqDomain     :: Maybe ReqDomain,
    qs_unsizedParams :: S.Set AId,
    qs_genVars       :: S.Set AId,
    -- True while legalizing a non-inlined submodule parameter expression:
    -- helper defs created via addExpr/mkDefS are tagged DefP_LocalParam so
    -- Verilog emits them as `localparam` before submodule instantiations.
    qs_inParam       :: Bool,
  -- state
    -- unique name generator
    uniqueId :: Integer,
    -- definitions processed so far
    -- at the end, these become the defs of the resulting module
    defs     :: [ADef],
    -- reverse lookup of defs processed or added so far,
    -- to avoid creating new ids for the exprs which already have ids
    -- (defs marked NoCSE are not added to this map).
    -- Keyed by localparam-ness so parameter helpers never reuse wire defs.
    rlookup  :: M.Map (AExpr,AType,Bool) AId,
    qs_localParams :: S.Set AId
  }

-- Monad type
type QQState a = State QState a

-- Monad Util
-- Adds a processed def
addDef :: ADef -> QQState ()
addDef newdef@(ADef i t e p) = do
           state <- get
           olddefs <- gets defs
           rlm <- gets rlookup
           let rlm1 = if (defPropsHasNoCSE p)
                      then rlm
                      else M.insert (e,t,defPropsIsLocalParam p) i rlm
               lps1 = if defPropsIsLocalParam p
                      then S.insert i (qs_localParams state)
                      else qs_localParams state
           when debug $ traceM("VeriQ adding: " ++ ppReadable newdef)
           put state{defs = (newdef:olddefs), rlookup = rlm1, qs_localParams = lps1 }


-- Generates a new Id from the Expression to give to it
genIdFromAExpr :: AExpr -> QQState AId
genIdFromAExpr expr = do
        state <- get
        oldId <- gets uniqueId
        put state{ uniqueId = oldId + 1 }
        return $ mkId
            noPosition -- XXX aexpr should have an instance of HasPosition
            (mkFString (signalNameFromAExpr expr ++
                        aVeriQuirksPref ++ itos oldId))

-- Add the expression -- really the definition to the monad
addExpr :: AType -> AExpr -> QQState AId
addExpr t e = do
    inP <- gets qs_inParam
    rlm <- gets rlookup
    case ( M.lookup (e,t,inP) rlm ) of
        Nothing ->
            do
              nid <- genIdFromAExpr e
              let props = if inP then [DefP_LocalParam] else []
              addDef (ADef nid t e props)
              return nid
        -- don't create a new id for an expression that already has an id
        Just fid -> return fid


-- Top Level  operations
-- Deal with various quirks in the Verilog syntax & semantics.
aVeriQuirks :: Flags -> ASPackage -> ASPackage
aVeriQuirks flags pkg =
        evalState action initState
  where
        sizeParamIds = aspkgSizeParams pkg
        initState =
            QState {
                qs_keepAddSize = keepAddSize flags,
                qs_rmPrimModules = removePrimModules flags,
                qs_useNegate = useNegate flags,
                qs_readableMux = readableMux flags,
                qs_sizeParams = S.fromList sizeParamIds,
                qs_reqDomain = if null sizeParamIds
                               then Nothing
                               else Just (mkReqDomain sizeParamIds (aspkg_size_reqs pkg)),
                qs_unsizedParams = S.fromList [ i | p@(i, ATAbstract _ _) <- aspkg_parameters pkg
                                                  , not (isSizeParamEntry p) ],
                qs_genVars = S.empty,
                qs_inParam = False,
                uniqueId = 1,
                defs = [],
                rlookup = M.empty,
                qs_localParams = S.empty
                   }

        action =
            do
                mapM_ aQDef (aspkg_values pkg)
                is' <- mapM (\ avi -> aQInst (isInlinedRegInst flags avi) avi)
                            (aspkg_state_instances pkg)
                fs' <- mapM aQForeignBlock (aspkg_foreign_calls pkg)
                gbs' <- mapM aQGenBlock (aspkg_gen_blocks pkg)
                ds' <- gets defs
                return (pkg { aspkg_values = (reverse ds'),
                              aspkg_state_instances = is',
                              aspkg_foreign_calls = fs',
                              aspkg_gen_blocks = gbs' })

-- Legalize Verilog quirks inside a generate-for block while keeping any
-- newly hoisted helper definitions (which may reference the loop genvar)
-- scoped to the block's `*_local_defs` instead of module-level `defs`.
aQGenBlock :: AGenBlock -> QQState AGenBlock
aQGenBlock gb = do
    let gv = genBlockGenVar gb
        runScoped inParam act = do
            st0 <- get
            put st0 { qs_sizeParams = S.insert gv (qs_sizeParams st0)
                    , qs_genVars    = S.insert gv (qs_genVars st0)
                    , qs_inParam    = inParam
                    , defs          = [] }
            res <- act
            st1 <- get
            let localDs = reverse (defs st1)
            put st1 { qs_sizeParams = qs_sizeParams st0
                    , qs_genVars    = qs_genVars st0
                    , qs_inParam    = qs_inParam st0
                    , defs          = defs st0
                    , rlookup       = rlookup st0 }
            return (res, localDs)
        runLocalDefs lds = do
            mapM_ aQDef lds
    case gb of
      AGenPack { agp_body = b, agp_local_defs = lds } -> do
          (b', newDs) <- runScoped False (runLocalDefs lds >> aQExp False b)
          return (gb { agp_body = b', agp_local_defs = newDs })
      AGenReduce { agr_init = mIni, agr_body = b, agr_local_defs = lds } -> do
          mIni' <- mapM (aQExp False) mIni
          (b', newDs) <- runScoped False (runLocalDefs lds >> aQExp False b)
          return (gb { agr_init = mIni', agr_body = b', agr_local_defs = newDs })
      AGenStateArray { ags_init = mIni, ags_clk = c, ags_rst = mRst, ags_local_defs = lds } -> do
          c' <- aQExp False c
          mRst' <- mapM (aQExp False) mRst
          (mIni', newDs) <- runScoped True (runLocalDefs lds >> mapM (aQExp False) mIni)
          return (gb { ags_init = mIni', ags_clk = c', ags_rst = mRst', ags_local_defs = newDs })


aQDef :: ADef -> QQState ()
-- Top level case does not need to be pulled out
aQDef (ADef i t e p) = do
    if defPropsIsLocalParam p
      then do
        prev <- gets qs_inParam
        st <- get
        put st { qs_inParam = True }
        e' <- aQExp True (aCaseMuxToIf e)
        st' <- get
        put st' { qs_inParam = prev }
        addDef (ADef i t e' p)
      else do
        e' <- aQExp True e
        addDef (ADef i t e' p)


-- The Bool says whether the instance is an inlined register (InlineReg),
-- whose parameters become expressions in the module body.
aQInst :: Bool -> AVInst -> QQState AVInst
aQInst inlinedReg avi = do
  lps <- gets qs_localParams
  let isParamConst (ASInt {})   = True
      isParamConst (ASReal {})  = True
      isParamConst (ASStr {})   = True
      isParamConst (ASAny {})   = True
      isParamConst (ASParam {}) = True
      isParamConst (ASDef _ i)  = S.member i lps
      isParamConst (AFunCall _ _ fn False es) | fn == clog2FunName = all isParamConst es
      isParamConst (APrim _ _ _ es) = all isParamConst es
      isParamConst _            = False
      aQArg (ai, e)
        | isSizeParam ai = return e
        | isParam ai && (not inlinedReg || isParamConst e) = do
            prev <- gets qs_inParam
            st <- get
            put st { qs_inParam = True }
            e' <- aQExp False e
            st' <- get
            put st' { qs_inParam = prev }
            return e'
        | otherwise = aQExp False e
  args' <- mapM aQArg (getInstArgs avi)
  return (avi { avi_iargs = args' })


aQForeignBlock :: AForeignBlock -> QQState AForeignBlock
aQForeignBlock (clks, fcalls) = do
  fcalls' <- mapM aQForeignCall fcalls
  fcalls'' <- mapM aQForeignCallAV (catMaybes fcalls')
  return (clks, fcalls'')


aQForeignCall :: AForeignCall -> QQState (Maybe AForeignCall)
aQForeignCall (AForeignCall _ _ (c:es) _ _) | isFalse c = return Nothing
aQForeignCall (AForeignCall id fun es ids resets) = do
  -- turn zero-bit expressions into one-bit expression to pacify Verilog simulators
  let fixupZeroBit e@(ASInt { ae_type = t }) | t == ATBit 0 = e { ae_type = ATBit 1 }
      -- preserve the $unsigned qualifier (and identifier of the underlying object)
      fixupZeroBit e@(AFunCall { ae_type = t, ae_objid = i, ae_args = [arg] })
         | (t == ATBit 0) && (i == (idUnsigned noPosition)) = e { ae_type = ATBit 1, ae_args = [fixupZeroBit arg] }
      -- make all other 0 bits stuff 0
      fixupZeroBit e@(ASAny { ae_type = t }) | t == ATBit 0 = ASInt dummy_id (ATBit 1) (ilSizedBin 1 0)
      fixupZeroBit e | ae_type e == ATBit 0 = ASInt (ae_objid e) (ATBit 1) (ilSizedBin 1 0)
      fixupZeroBit e = e
  es' <- mapM (aQExp False) (map fixupZeroBit es)
  return (Just (AForeignCall id fun es' ids resets))

aQForeignCallAV :: AForeignCall -> QQState AForeignCall
aQForeignCallAV (AForeignCall id fun (cond:es) [d_id] resets) | isAVId id = do
   let id_new  = fromAVId id
       fun_new = getIdBaseString id_new
       aexpr   = ASPort (ATBit 1) d_id -- size is likely wrong but it doesn't affect Verilog
       out     = (AForeignCall id_new fun_new (cond:aexpr:es) [] resets)
   return out
aQForeignCallAV x = return x

-- top argument states if argument is the top expression on the rhs of
-- a ADef and other things as well.
aQExp :: Bool -> AExpr -> QQState AExpr
-- PrimExtract: exact part-selects and 1-bit selects stay as PrimExtract;
-- non-exact extracts with concrete constant bounds lower via exact slice +
-- zero-extension (avoiding 0'd0 shifts on 1-bit sources); remaining dynamic
-- extracts lower to shift-and-mask.
aQExp top (APrim aid t@(ATBit n) PrimExtract [e, h, l]) = do
    spset <- gets qs_sizeParams
    if (h == l && n == SizeConst 1) || isExactPartSelectIn spset t h l
      then do
        ee' <- mkDefS e
        let aQIdx idx
              | isJust (aExprToSizeExprIn spset idx) = return idx
              | otherwise                            = aQExp False idx
        h' <- aQIdx h
        l' <- aQIdx l
        return (aExtract spset aid t ee' h' l')
      else do
        let te = aType e
            m = case te of
                  (ATBit sz) -> sz
                  _ -> internalError "AVeriQuirks.aQExp PrimExtract: unexpected expr type"
            ht = aType h
            constBoundsResult =
                case (h, l) of
                  (ASInt _ _ (IntLit _ _ vhi), ASInt _ _ (IntLit _ _ vlo)) ->
                    case m of
                      SizeConst mc
                        | vlo < 0 || vhi < vlo || vlo >= mc -> Just (aSInt t 0)
                        | otherwise ->
                            let vhi' = min vhi (mc - 1)
                                sliceW = vhi' - vlo + 1
                                sliceE = APrim aid (ATBit (SizeConst sliceW))
                                               PrimExtract [e, aSInt ht vhi', aSInt ht vlo]
                            in  Just $ case n of
                                  SizeConst 0 -> aSInt t 0
                                  SizeConst nc ->
                                    case compare sliceW nc of
                                      EQ -> sliceE
                                      LT -> APrim aid t PrimZeroExt [sliceE]
                                      GT -> APrim aid t PrimExtract [e, aSInt ht (vlo + nc - 1), aSInt ht vlo]
                                  _ ->
                                    case compareSize (SizeConst sliceW) n of
                                      SizeEQ -> sliceE
                                      SizeLT -> APrim aid t PrimZeroExt [sliceE]
                                      SizeGT -> APrim aid t PrimExtract [e, sizeToAExpr (SizeConst vlo + n - 1), aSInt ht vlo]
                                      SizeUnknown ->
                                        let wide = APrim aid (ATBit (SizeConst sliceW + n)) PrimZeroExt [sliceE]
                                        in  APrim aid t PrimExtract [wide, sizeToAExpr (n - 1), aSInt ht 0]
                      _ | vlo < 0 || vhi < vlo -> Just (aSInt t 0)
                        | otherwise ->
                            let sliceW = vhi - vlo + 1
                                sliceE = APrim aid (ATBit (SizeConst sliceW)) PrimExtract [e, h, l]
                            in  case compareSize (SizeConst sliceW) n of
                                  SizeEQ -> Just sliceE
                                  SizeLT -> Just (APrim aid t PrimZeroExt [sliceE])
                                  _      -> Nothing
                  _ -> Nothing
        case constBoundsResult of
          Just e' -> aQExp top e'
          Nothing ->
            let -- (e & ~(('1 << 1) << h))
                e1 = APrim aid te PrimAnd [e, mask]
                mask = APrim aid te PrimInv [(APrim aid te PrimSL [maskbase, h])]
                maskbase = case m of
                             SizeConst mc -> ASInt aid te (ilHex (2^mc - 2)) -- ('1 << 1)
                             _ -> APrim aid te PrimSL [ASInt aid te (ilDec (-1)), aSNat 1]
                -- e1 >> l
                e2 = APrim aid te PrimSRL [e1, l]
                -- extend/truncate e2
                e3 = case (m, n) of
                       (SizeConst mc, SizeConst nc) ->
                         case compare mc nc of
                           GT -> APrim aid t PrimExtract [e2, aSInt ht (nc-1), aSInt ht 0]
                           LT -> APrim aid t PrimZeroExt [e2]
                           EQ -> e2
                       _ ->
                         case compareSize m n of
                           SizeEQ -> e2
                           SizeGT -> APrim aid t PrimExtract [e2, sizeToAExpr (n - 1), aSInt ht 0]
                           SizeLT -> APrim aid t PrimZeroExt [e2]
                           SizeUnknown ->
                             let wide = APrim aid (ATBit (m + n)) PrimZeroExt [e2]
                             in  APrim aid t PrimExtract [wide, sizeToAExpr (n - 1), aSInt ht 0]
            in  aQExp top e3

-- probably redundant with IConv
-- e << n && e is 1 bit,  --> n==0 && e ;
aQExp top eee@(APrim aid t@(ATBit 1) op [e1, n]) | op `elem` [PrimSL, PrimSRL] =
    let cond = APrim aid t PrimEQ [n, ASInt aid (ae_type n) (ilDec 0)]
    in aQExp top (APrim aid t PrimBAnd [cond, e1])

-- e << n && e is signed 1 bit,  --> e
aQExp top eee@(APrim aid t@(ATBit 1) PrimSRA [e1, n]) = aQExp top e1

-- Arithmetic (Signed) shift right by constants
aQExp top eee@(APrim aid t@(ATBit (SizeConst n)) PrimSRA [e1, ASInt _ _ (IntLit _ _ k)]) =
    let sfted = if (k < n) then
                    APrim aid (ATBit (fromInteger (n-k))) PrimExtract [e1, aSNat (n-1), aSNat k]
                else APrim aid (ATBit 1) PrimExtract [e1, aSNat (n-1), aSNat (n-1)]
    in aQExp top (APrim aid t PrimSignExt [sfted])


-- arithmetic right shift replicates MSB  Need do some shifting and masking
aQExp top (APrim aid t@(ATBit n) PrimSRA [e1,e2]) = do
        let sl = APrim aid (ATBit n) PrimSRL [e1, e2]
            mask = case n of
                     SizeConst nc -> ASInt aid (ATBit n) (ilHex (2^nc - 1))
                     _            -> ASInt aid (ATBit n) (ilDec (-1))
            maskshift = APrim aid (ATBit n) PrimInv [(APrim aid (ATBit n) PrimSRL [mask, e2])]
            msb_idx = sizeToAExpr (n - 1)
            msb = APrim aid (ATBit 1) PrimExtract [e1, msb_idx, msb_idx]
            msbs = APrim aid (ATBit n) PrimSignExt [msb]
            msbmask = APrim aid (ATBit n) PrimAnd [maskshift, msbs]
            sel = APrim aid t PrimOr [sl, msbmask]
        aQExp top sel

-- empty sign extends should just be dropped
aQExp top (APrim aid t PrimSignExt [e]) | aSize e == aSize t =
  aQExp top e

-- PrimSignExtend may need its argument in a variable
aQExp top (APrim aid t PrimSignExt [ee]) | aSize ee /= 1 = do
    ee' <- mkDefS ee
    return (APrim aid t PrimSignExt [ee'])

-- some primops need to be at the top of a definition
-- e.g.  case, mux,
aQExp False x@(APrim aid t op es) | topOp op = do
    inP <- gets qs_inParam
    if inP
      then aQExp False (aCaseMuxToIf x)
      else do
        when debug $ traceM("aQExp topOp True:" ++ ppReadable x)
        es' <- mapM (aQExp False) es
        e <- aQExp True (APrim aid t op es')
        i <- addExpr t e
        return (ASDef t i)

-- noinline functions (that are module instantiations) need to be at the top
aQExp False x@(ANoInlineFunCall t i f es) = do
    es' <- mapM (aQExp False) es
    i <- addExpr t (ANoInlineFunCall t i f es')
    return (ASDef t i)

-- ULT, ULE and EQ can be logically flipped downstream so they do not
-- need additional quirk handling
aQExp top (APrim aid t PrimBNot [e@(APrim _ _ p _)]) | (isSafe p) = do
    e' <- aQExp False e
    return (APrim aid t PrimBNot [e'])
    where isSafe PrimULT = True
          isSafe PrimEQ  = True
          isSafe PrimULE = True
          isSafe PrimEQ3 = True
          isSafe _       = False

aQExp top (APrim aid t PrimNeg es)  = do
    es' <- mapM (aQExp False) es
    un <- gets qs_useNegate
    return (if un then APrim aid t PrimNeg es' else APrim aid t PrimSub (aSInt t 0 : es'))

-- + and - should not have their arguments zero extended
aQExp top (APrim aid t p es) | p == PrimAdd || p == PrimSub = do
    es' <- mapM (aQExp False) es
    keepAddSize <- gets qs_keepAddSize
    let es'' = if keepAddSize then
                let dropzext (APrim aid _ PrimZeroExt [e]) = e
                    dropzext (APrim aid _ PrimConcat [ASInt _ _ (IntLit _ _ 0), e]) = e
                    dropzext e = e
                in  --(if (map dropzext es' /= es') then trace (ppReadable es') else id) $
                    map dropzext es'
               else
                es'
    return (APrim aid t p es'')

-- All multipliers should already be assigned directly to a
-- def, and they should all have output size equal to the
-- sum of the input sizes.  We check those properties here.
-- The arguments must be in named defs (via mkDefS) so that Verilog
-- evaluates their width-sensitive subexpressions (e.g. negation in
-- sign-magnitude arithmetic) in the correct narrow context rather than
-- the wider result context.
aQExp top x@(APrim aid t p es) | p == PrimMul = do
    mrd <- gets qs_reqDomain
    let eqSz s1 s2 = case mrd of
                       Nothing -> s1 == s2
                       Just rd -> reqSizeEq rd s1 s2
    if all (eqSz (aSize t) . aSize) es
      then do
          spset <- gets qs_sizeParams
          es' <- if all (isConstOrSizeParamExpr spset) es
                 then mapM (aQExp False) es
                 else mapM mkDefS es
          return (APrim aid t p es')
      else if top
      then if eqSz (aSize t) (sum (map aSize es))
           then do es' <- mapM mkDefS es
                   return (APrim aid t p es')
           else internalError ("aQExp: PrimMul result size is ill-typed: " ++ (show x))
      else do
          if eqSz (aSize t) (sum (map aSize es))
            then do es' <- mapM mkDefS es
                    i <- addExpr t (APrim aid t p es')
                    return (ASDef t i)
            else internalError ("aQExp: PrimMul result size is ill-typed: " ++ (show x))

-- PrimQuot and PrimRem have the same width-context issue as PrimMul:
-- when arguments are complex expressions (e.g. sign-magnitude negations),
-- Verilog evaluates them in the result width rather than the operand width.
-- Forcing arguments into named defs gives each the correct narrow context.
aQExp top x@(APrim aid t p es) | p == PrimQuot || p == PrimRem = do
    spset <- gets qs_sizeParams
    if all (isConstOrSizeParamExpr spset) es && all ((== aSize t) . aSize) es
      then do es' <- mapM (aQExp False) es
              return (APrim aid t p es')
      else do es' <- mapM mkDefS es
              return (APrim aid t p es')

-- For PrimMux and PrimPriMux operators,
aQExp top x@(APrim aid t p es) | p == PrimMux || p == PrimPriMux = do
    when debug $ traceM("aQExp PrimMux PrimPriMux: " ++ ppReadable x)
    es'           <- mapM (aQExp False) es
    rmPrimModules <- gets qs_rmPrimModules
    readableMux   <- gets qs_readableMux
    case ( rmPrimModules,  readableMux ) of
      (True, False) ->         aQMux aid t p es' -- build AndOr Muxes
      (_, _ )       ->  return (APrim aid t p es')

-- In Verilog concatenations {e1, ..., en}, each element's width is
-- self-determined. Unsized module parameters (ASParam) and $clog2 calls
-- have a 32-bit self-determined width in Verilog even when their ASyntax
-- type is narrower or wider than 32 bits. Extract such elements into
-- sized intermediate wires so the concatenation has the exact width.
aQExp top (APrim aid t PrimZeroExt [e]) = do
    gvs <- gets qs_genVars
    e' <- aQExp False e
    e'' <- if not (S.null gvs) && hasUnsizedParamOrClog2 gvs e'
             then do
               let te = aType e'
               i <- addExpr te e'
               return (ASDef te i)
             else return e'
    return (APrim aid t PrimZeroExt [e''])

aQExp top (APrim aid t PrimConcat es) = do
    ups <- gets qs_unsizedParams
    gvs <- gets qs_genVars
    spset <- gets qs_sizeParams
    let mkConcatElem e = do
            e' <- aQExp False e
            let needBind =
                    hasUnsizedParamOrClog2 gvs e' ||
                    (aSize e' /= SizeConst 32 && hasUnsizedParamOrClog2 ups e') ||
                    (aSize e' /= SizeConst 64 && hasSizeParamExpr spset e')
            if needBind
              then do
                let te = aType e'
                i <- addExpr te e'
                return (ASDef te i)
              else return e'
    es' <- mapM mkConcatElem es
    return (APrim aid t PrimConcat es')

aQExp top (APrim aid t PrimRepeat [cnt, ee]) = do
    ups <- gets qs_unsizedParams
    gvs <- gets qs_genVars
    spset <- gets qs_sizeParams
    ee' <- aQExp False ee
    let needBind =
            case ee' of
              ASDef {} -> False
              ASPort {} -> False
              ASInt {} -> False
              ASAny {} -> False
              _ -> True
            || hasUnsizedParamOrClog2 gvs ee'
            || (aSize ee' /= SizeConst 32 && hasUnsizedParamOrClog2 ups ee')
            || (aSize ee' /= SizeConst 64 && hasSizeParamExpr spset ee')
    ee'' <- if needBind
              then do
                let te = aType ee'
                i <- addExpr te ee'
                return (ASDef te i)
              else return ee'
    return (APrim aid t PrimRepeat [cnt, ee''])

aQExp top (APrim aid t p es)       = mapM (aQExp False) es >>= return . APrim aid t p
aQExp top (AMethCall t i m es)     = mapM (aQExp False) es >>= return . AMethCall t i m
aQExp top (ANoInlineFunCall t i f es)      = mapM (aQExp False) es >>= return . ANoInlineFunCall t i f
aQExp top (AFunCall t i f isC es)
    | not isC && f == clog2FunName = do
        prev <- gets qs_inParam
        st <- get
        put st { qs_inParam = True }
        es' <- mapM (aQExp False) es
        st' <- get
        put st' { qs_inParam = prev }
        return (AFunCall t i f isC es')
    | otherwise = mapM (aQExp False) es >>= return . AFunCall t i f isC
aQExp top (ATuple t es)            = do
    es' <- mapM (aQExp False) es
    return (ATuple t es')
aQExp top (ATupleSel t e n)       = do
    e' <- aQExp False e
    return (ATupleSel t e' n)
aQExp top e@(AMethValue {})        = return e
aQExp top e@(ASInt _ _ _)          = return e
aQExp top e@(ASReal _ _ _)         = return e
aQExp top e@(ASStr _ _ _)          = return e
aQExp top e@(ASPort _ _)           = return e
aQExp top e@(ASParam _ _)          = return e
aQExp top e@(ASDef _ _)            = return e
aQExp top e@(ASAny _ _)            = return e
aQExp True  e@(ATaskValue _ _ _ _ _) = return e
aQExp False e@(ATaskValue _ _ _ _ _) = internalError("AVerilog.aQExp: ATaskValue must not be inlined - " ++ ppReadable e)
aQExp _ (ASClock { })              = internalError("AVerilog.aQExp: unexpected clock")
aQExp _ (ASReset { })              = internalError("AVerilog.aQExp: unexpected reset")
aQExp _ (ASInout { })              = internalError("AVerilog.aQExp: unexpected inout")
aQExp _ (AMGate { })               = internalError("AVerilog.aQExp: unexpected gate")

-- these are operations which cannot be nested, since the generated verilog pushed
-- them into a separate always block.
topOp :: PrimOp -> Bool
topOp PrimCase   = True
topOp PrimMux    = True
topOp PrimPriMux = True
topOp _          = False

-- Convert from a Prim{Pri}Mux to a  mux built out of and or logic
-- XXX We should consider optimizing the pred expressions since they can be redundant.
aQMux :: AId -> AType -> PrimOp -> [AExpr] -> QQState AExpr
aQMux aid t@(ATBit n) p as = do
    let (ps, es) = if ( isASAny $ last as)
                   then unzip (makePairs $ init as)
                   else unzip (makePairs as)
        priEnc = map pri . tail . reverse . tails . reverse
        --
        pri :: [AExpr] -> AExpr
        pri [x] = x
        pri (x:xs) = APrim aid aTBool PrimBAnd (x : map aNot xs)
        pri [] = internalError ("AVerilog::aQMux::pri")
        --
        -- bnot x = APrim aid aTBool PrimBNot [x]
    ps'  <- mapM mkDefS ps
    ps'' <- if p == PrimMux then return ps' else {- mapM mkDefS -}  return (priEnc ps')
    let sext e = if n == 1 then e else APrim aid t PrimSignExt [e]
        e = aBitOr aid t [ aBitAnd aid t [sext p, e] | (p, e) <- zip ps'' es ]
    return e
aQMux _ _ _ _  = internalError ("AVerilog::aQMux")


aBitOr :: AId -> AType -> [AExpr] -> AExpr
aBitOr aid t@(ATBit (SizeConst n)) es =
    let (cs, xs) = partition isConst es
        one = 2^n-1
        c = foldr (integerOr . getConst one) 0 cs
        aOr' [] = aInt t 0
        aOr' [e] = e
        aOr' es = APrim aid t PrimOr es
    in  if c == one then
            aInt t one
        else if c == 0 then
            aOr' xs
        else
            aOr' (xs ++ [aSInt t c])
aBitOr aid t@(ATBit _) [] = aInt t 0
aBitOr aid t@(ATBit _) [e] = e
aBitOr aid t@(ATBit _) es = APrim aid t PrimOr es
aBitOr _ _ _ = internalError ("AVerilog::aOr")

aBitAnd :: AId -> AType -> [AExpr] -> AExpr
aBitAnd aid t@(ATBit (SizeConst n)) es =
    let (cs, xs) = partition isConst es
        one = 2^n-1
        c = foldr (integerAnd . getConst 0) one cs
        aAnd' [] = aInt t one
        aAnd' [e] = e
        aAnd' es = APrim aid t PrimAnd es
    in  if c == 0 then
            aInt t 0
        else if c == one then
            aAnd' xs
        else
            aAnd' (xs ++ [aSInt t c])
aBitAnd aid t@(ATBit _) [] = ASInt defaultAId t (ilDec (-1))
aBitAnd aid t@(ATBit _) [e] = e
aBitAnd aid t@(ATBit _) es = APrim aid t PrimAnd es
aBitAnd _ _ _ = internalError ("AVerilog::aAnd")

aInt :: AType -> Integer -> AExpr
aInt t i = aSInt t i
aSInt :: AType -> Integer -> AExpr
aSInt t i = ASInt defaultAId t (ilHex i)

-- mkDefS must return a variable/wire reference
-- even for constants  since Verilog does not allow 7'd8[3:2]
mkDefS :: AExpr -> QQState AExpr
mkDefS e@(AMethCall _ o m []) = return e  -- XXX shouldn't exist
mkDefS e@(AMethValue _ o m)   = return e  -- XXX shouldn't exist
mkDefS e@(ATupleSel _ _ _)  = return e  -- XXX shouldn't exist
mkDefS e@(ASDef {})           = return e
mkDefS e@(ASPort {})          = return e
mkDefS e@(ASParam t i) = do
    gvs <- gets qs_genVars
    if S.member i gvs
      then do
        nid <- addExpr t e
        return (ASDef t nid)
      else return e
mkDefS e@(_)                  = do
    e' <- aQExp True e
    let t = aType e
    i <- addExpr t e'           -- add the new def to the monad
    return (ASDef t i)

-- v[n-1:0] of an n-bit v is v. h may be a size expression (sizeToAExpr),
-- but must provably be the top bit; any other h keeps the extract.
aExtract :: S.Set AId -> AId -> AType -> AExpr -> AExpr -> AExpr -> AExpr
aExtract spset _ t v h (ASInt _ _ (IntLit _ _ 0))
    | Just hs <- aExprToSizeExprIn spset h
    , compareSize (hs + 1) (aSize v) == SizeEQ
    , compareSize (aSize v) (aSize t) == SizeEQ = v
aExtract _ aid t v h l = APrim aid t PrimExtract [v,h,l]

hasUnsizedParamOrClog2 :: S.Set AId -> AExpr -> Bool
hasUnsizedParamOrClog2 ups (ASParam _ i) = S.member i ups
hasUnsizedParamOrClog2 _ (AFunCall _ _ fn False _) | fn == clog2FunName = True
hasUnsizedParamOrClog2 _ (APrim _ _ PrimExtract _) = False
hasUnsizedParamOrClog2 ups (APrim _ _ _ args) = any (hasUnsizedParamOrClog2 ups) args
hasUnsizedParamOrClog2 _ _ = False

aSNat :: Integer -> AExpr
aSNat n = ASInt defaultAId aTNat (ilDec n)

-- utility function to produce a constant
-- turns _ into its first argument
getConst :: Integer -> AExpr -> Integer
getConst d (ASInt _ _ (IntLit _ _ i)) = i
getConst d (ASAny _ _) = d
getConst _ _ = internalError "AVerilog.getConst"
