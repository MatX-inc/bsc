module Deriving(derive, derivedInstances, addDerivedInstanceNote) where

import Data.List(intercalate, find)
import Util(log2, checkEither, headOrErr, lastOrErr, unconsOrErr, fromJustOrErr)
import Error(internalError, EMsg, ErrMsg(..), ErrorHandle, bsError)
import Flags(Flags)
import Position
import Id
import PreIds(
              -- identifiers
              tmpTyVarIds, tmpVarXIdsAt, tmpVarYIdsAt, id_xAt, id_yAt, idPolyWrapFieldAt,
              -- internal type constructors
              idId, idPrimPairAt, idArrow, idFmt,
              -- internal type fields
              idPrimFstAt, idPrimSndAt,
              -- type constructors
              idBit, idAdd, idMax,
              idConc, idConcPrim, idConcPoly, idMeta,
              idConcAt, idConcPrimAt, idConcPolyAt, idMetaAt,
              idMetaData, idStarArg, idNumArg, idStrArg, idStarConArg, idNumConArg, idOtherConArg,
              idMetaConsNamed, idMetaConsAnon, idMetaField,
              -- classes that the compiler can derive
              idEq, idBits, idFShow, idBounded, idDefaultValue,
              -- classes that are auto-derived
              autoderivedClasses,
              idGeneric,
              -- internal classes defined in terms of Generic but still occasionally auto-derived
              idClsUninitialized, idUndefined,
              -- class members
              idPack, idUnpack, idPackAt, idUnpackAt,
              idEqual, idNotEqual, idEqualAt,
              idfshow, idfshowAt,
              idMaxBound, idMinBound, idMaxBoundAt, idMinBoundAt,
              id_defaultValue, id_defaultValueAt,
              idFrom, idTo,
              -- internal class members
              idPrimMakeUninitialized, idPrimUninitializedAt,
              idMakeUndef, idBuildUndefAt,
              -- functions
              idPrimUnitAt,
              idFalseAt, idTrueAt, idNotAt, idAndAt,
              idPrimOrdAt, idPrimChrAt,
              idPrimSplitAt, idPrimConcatAt, idPrimTruncAt,
              idFormatAt,
              )
import CSyntax
import CSyntaxUtil
import CSyntaxTypes
import Type(fn, tBool, tBit)
-- never make a type without a kind in Deriving
-- kind inference has already happened, so don't waste work
import CType hiding (cTVar, cTCon)
import Pred
import Data.Maybe
import PFPrint
import SymTab
import TIMonad
import TCMisc
import FStringCompat

import qualified Data.Set as S

-- import Debug.Trace

-- | Derive instances for all types with deriving (...) in a package, and
-- return the package agumented with the instance definitions.
derive :: ErrorHandle -> Flags -> SymTab -> CPackage -> IO CPackage
derive errh flags r (CPackage i exps imps impsigs fixs ds includes) =
    let all_ds = ds ++ concat [ cs | (CImpSign _ _ (CSignature _ _ _ cs)) <- impsigs ]
        -- Create an environment, that maps IDs to definitions for *all*
        -- top-level definitions (eg value defns, type decls, tyepeclass decls,
        -- instance defns etc). NB we only need the typeclass decls
        env = [ (unQualId i, d) | d <- all_ds, (Right i) <- [getName d] ]
    in  case checkEither (concatMap (doDer flags r i env) ds) of
          -- If deriving succeeded, return the updated CPackage with the extra
          -- declarations.
          Right dss'  -> return (CPackage i exps imps impsigs fixs (concat dss') includes)
          Left msgs@(msg:rest) -> bsError errh msgs
          Left [] -> internalError "Deriving.derive: doDer failed with empty error list!]"

-- my guesses at the arguments:
--  packageid  =  id of the package
--  xs =  available bindings
--  d  =  single definition potentially requiring deriving
doDer :: Flags -> SymTab -> Id -> [(Id, CDefn)] -> CDefn ->
         [Either EMsg [CDefn]]
doDer flags r packageid xs data_decl@(Cdata {}) =
    let unqual_name = iKName (cd_name data_decl)
        qual_name = qualId packageid unqual_name
        kind = case findType r qual_name of
                 Just (TypeInfo _ k _ _ _) -> k
                 _ -> internalError "Deriving.doDer Cdata: findType"
        ty_var_names = cd_type_vars data_decl
        ty_var_kinds = getArgKinds kind
        ty_vars = zipWith cTVarKind ty_var_names ty_var_kinds
        orig_sums = cd_original_summands data_decl
        int_sums = cd_internal_summands data_decl
        derivs = cd_derivings data_decl
        stockDerivs = addAutoDerivs flags r qual_name ty_vars (getStockDerivs derivs)
    in Right [data_decl]
       : map (doDataDer r packageid xs qual_name ty_vars orig_sums int_sums) stockDerivs
       ++ map (doVia xs qual_name ty_vars) (getViaDerivs derivs)
doDer flags r packageid xs struct_decl@(Cstruct _ s i ty_var_names fields derivs) =
    let unqual_name = iKName i
        qual_name = qualId packageid unqual_name
        kind = case findType r qual_name of
                 Just (TypeInfo _ k _ _ _) -> k
                 _ -> internalError "Deriving.doDer Cstruct: findType"
        ty_var_kinds = getArgKinds kind
        ty_vars = zipWith cTVarKind ty_var_names ty_var_kinds
        stockDerivs = addAutoDerivs flags r qual_name ty_vars (getStockDerivs derivs)
    in Right [struct_decl]
       : map (doStructDer r packageid xs qual_name ty_vars fields) stockDerivs
       ++ map (doVia xs qual_name ty_vars) (getViaDerivs derivs)
doDer flags r packageid xs prim_decl@(CprimType (IdKind i kind))
    -- "special" typeclasses only need to be derived for ordinary types
    | res_kind /= KStar = [Right [prim_decl]]
    -- Id__ a will pick up typeclass instances from the type a
    | qual_name == idId = [Right [prim_decl]]
    | null derivs = [Right [prim_decl]]
    | otherwise = Right [prim_decl] :
                     map (doPrimTypeDer qual_name ty_vars) derivs
  where qual_name = qualId packageid i
        res_kind = getResKind kind
        ty_var_kinds = getArgKinds kind
        ty_vars = zipWith cTVarKind tmpTyVarIds ty_var_kinds
        derivs = addAutoDerivs flags r qual_name ty_vars []
doDer flags r packageid xs (CprimType idk) =
    internalError ("CprimType no kind: " ++ ppReadable idk)
doDer flags r packageid xs d = [Right [d]]

doPrimTypeDer :: Id -> [Type] -> CTypeclass -> Either EMsg [CDefn]
doPrimTypeDer i vs (CTypeclass di)
    | qualEq di idGeneric          = Right [doPrimTypeGeneric (getPosition di) i vs]
    | otherwise =  internalError ("attempt to derive " ++ ppReadable di
                        ++ " for primitive type: " ++
                        (ppReadable (cTApplys (cTCon i) vs)))

doPrimTypeGeneric :: Position -> Id -> [CType] -> CDefn
doPrimTypeGeneric dpos i vs = Cinstance (CQType [] (TAp (TAp (cTCon idGeneric) ty) rep)) [from, to]
  where ty  = cTApplys (cTCon i) vs
        rep = TAp (cTCon idConcPrim) ty
        from = CLValue (idFromNQ dpos) [CClause [] [] $ CCon (idConcPrimAt dpos) []] []
        var = mkId dpos $ mkFString $ "a"
        to = CLValue (idToNQ dpos) [CClause [CPCon (idConcPrimAt dpos) $ [CPVar var]] [] $ CVar var] []

-- | Derive an instance of a typeclass that the compiler knows about (eg Eq
-- or FShow) for a given data (sum type), and return the instance definitions.
-- my guesses at the arguments:
--  r   =  the current symbol table
--  packageid = id name of the package
--  xs  =  available bindings
--  i   =  qualified id of the data type
--  vs  =  argument type variables of the data type
--  ocs =  original summands of the data type
--         (an id and a list of types of its arguments)
--  cs  =  internal summands of the data type
--         (an id and one type -- the list became a struct)
--  di  =  the class to be derived
doDataDer :: SymTab -> Id -> [(Id, CDefn)] -> Id -> [Type] -> COSummands -> CSummands ->
             CTypeclass -> Either EMsg [CDefn]
doDataDer _ _ _ i vs ocs cs (CTypeclass di) | qualEq di idEq =
  Right [doDEq (getPosition di) i vs ocs cs]
doDataDer _ _ _ i vs ocs cs (CTypeclass di) | qualEq di idBits =
  doDBits (getPosition di) i vs ocs cs
doDataDer _ _ _ i vs ocs cs (CTypeclass di) | qualEq di idBounded =
  Right [doDBounded (getPosition di) i vs ocs cs]
doDataDer _ _ _ i vs ocs cs (CTypeclass di) | qualEq di idDefaultValue =
  Right [doDDefaultValue (getPosition di) i vs ocs cs]
doDataDer _ _ _ i vs ocs cs (CTypeclass di) | qualEq di idFShow =
  Right [doDFShow (getPosition di) i vs ocs cs]
doDataDer r packageid xs i vs ocs cs (CTypeclass di) | qualEq di idGeneric =
  doDGeneric r packageid (getPosition di) i vs ocs
-- If the deriving class is successfully looked up and if it isomorphic to
-- another type, that is it has only one disjunct taking only one argument,
-- then inherit the instance from that type.
doDataDer _ _ xs i vs [cos@(COriginalSummand { cos_arg_types = [CQType _ ty]})] cs di
  | fieldSet `S.isSubsetOf` tvset
  , Just (Cclass _ _ _ [v] _ _ fs) <- lookup (typeclassId di) xs
  = let
        ity = foldl TAp (cTCon i) vs
        inst = Cinstance (CQType [CPred di [ty]] (TAp (cTCon $ typeclassId di) ity)) (map conv fs)
        conv (CField { cf_name = f, cf_type = CQType _ t }) =
            CLValue (unQualId f)
                        [CClause [] []
                         (mkConv con coCon (tmpVarXIdsAt dpos) tv t (CVar f))] []
          where kind = fromJustOrErr "Deriving.doDataDer isomorphic: getTypeKind" $
                         getTypeKind t
                tv = cTVarKind v kind
        dpos = getPosition di
        y = id_yAt dpos
        cn = getCOSName cos
        con e = CCon cn [e]
        coCon e = Ccase dpos
                        e
                        [CCaseArm { cca_pattern = CPCon cn [CPVar y],
                                    cca_filters = [],
                                    cca_consequent = CVar y }]
    in
        Right [inst]
  where tvset = S.fromList (concatMap tv vs)
        fieldType = cos_arg_types cos
        fieldSet = S.fromList (tv fieldType)
doDataDer _ _ _ i vs ocs cs (CTypeclass di) =
  Left (getPosition di, ECannotDerive (pfpString di))

-- | Derive an instance of a typeclass that the compiler knows about (eg Eq or
-- FShow) for a given struct (prod type), and return the instance definitions.
doStructDer :: SymTab -> Id -> [(Id, CDefn)] -> Id -> [Type] -> CFields -> CTypeclass
            -> Either EMsg [CDefn]
doStructDer _ _ _ i vs cs (CTypeclass di) | qualEq di idEq =
  Right [doSEq (getPosition di) i vs cs]
doStructDer _ _ _ i vs cs (CTypeclass di) | qualEq di idBits =
  Right [doSBits (getPosition di) i vs cs]
doStructDer _ _ _ i vs cs (CTypeclass di) | qualEq di idBounded =
  Right [doSBounded (getPosition di) i vs cs]
doStructDer _ _ _ i vs cs (CTypeclass di) | qualEq di idDefaultValue =
  Right [doSDefaultValue (getPosition di) i vs cs]
doStructDer _ _ _ i vs cs (CTypeclass di) | qualEq di idFShow =
  Right [doSFShow (getPosition di) i vs cs]
doStructDer r packageid _ i vs cs (CTypeclass di) | qualEq di idGeneric =
  doSGeneric r packageid (getPosition di) i vs cs
-- If the struct is isomorphic to another type (that is, it as only one
-- field, of that other type), then inherit the instance from that type.
doStructDer _ _ xs i vs [field] di
  | fieldSet `S.isSubsetOf` tvset
  , Just (Cclass _ _ _ [v] _ _ fs) <- lookup (typeclassId di) xs
  = let
        ity = foldl TAp (cTCon i) vs
        CQType _ type_no_qual = fieldType
        inst = Cinstance (CQType [CPred di [type_no_qual]]
                          (TAp (cTCon $ typeclassId di) ity)) (map conv fs)
        conv (CField { cf_name = f, cf_type = CQType _ t }) =
                CLValue (unQualId f) [CClause [] [] (mkConv con coCon (tmpVarXIdsAt (getPosition di)) tv t (CVar f))] []
          where kind = fromJustOrErr "Deriving.doStructDer isomorphic: getTypeKind" $
                         getTypeKind t
                tv = cTVarKind v kind
        con e = CStruct (Just True) i [(cf_name field, e)]
        coCon e = CSelectTT i e (cf_name field)
    in
        Right [inst]
  where tvset = S.fromList (concatMap tv vs)
        fieldType = cf_type field
        fieldSet = S.fromList (tv fieldType)
doStructDer _ _ _ i vs cs (CTypeclass di) | isTCId i =
  -- ignore bad deriving, it should be handled in the data case
  Right []
doStructDer _ _ _ i vs cs (CTypeclass di) =
  Left (getPosition di, ECannotDerive (pfpString di))

-- -------------------------

-- | Derive an instance of a typeclass using Deriving via mechanism
-- for a given data (sum type), and return the instance definitions.
--  packageid = id name of the package
--  xs  =  available bindings
--  i   =  qualified id of the data type
--  vs  =  argument type variables of the data type
--  di  =  the class to be derived
--  tgt =  data type via which to derive
-- The via delegation wraps arguments with (CCon tgt [x]) and unwraps
-- results with a single-arm case on (CPCon tgt [y]), so the target must
-- be a data type with exactly one constructor, named like the type,
-- taking exactly one argument.  Anything else would generate a partial
-- case whose fall-through is an unspecified value in the generated
-- hardware, with no diagnostic anywhere downstream.
viaTargetShapeOK :: [(Id, CDefn)] -> Id -> Bool
viaTargetShapeOK xs tgt =
    let -- an explicitly qualified target must match the qualifier of
        -- the definition itself, not just the first unqualified hit:
        -- a local type may shadow the imported one the user named,
        -- and judging the wrong definition's shape would let a
        -- multi-constructor target through (or reject a good one)
        sameQual d = case getName d of
                       Right n -> getIdQualString n == getIdQualString tgt
                       Left _  -> False
        candidates = [ d | (i, d) <- xs, i == unQualId tgt,
                           getIdQualString tgt == "" || sameQual d ]
    in case candidates of
         (Cdata { cd_original_summands = [summand] } : _) ->
             length (cos_arg_types summand) == 1 &&
             any (qualEq tgt) (cos_names summand)
         _ -> False

doVia :: [(Id, CDefn)] -> Id -> [Type] ->
             (CTypeclass, Id) -> Either EMsg [CDefn]
doVia xs _ _ (di, tgt)
  | Just (Cclass {}) <- lookup (typeclassId di) xs
  , not (viaTargetShapeOK xs tgt)
  = Left (getPosition di,
          ECannotDerive (pfpString di ++ " via " ++ pfpString tgt ++
                         ": the via target must be a data type whose single" ++
                         " constructor is named " ++ pfpString tgt ++
                         " and takes a single argument"))
doVia xs i vs (di, tgt)
  | Just (Cclass _ _ ident (dv : args) _ _ fs) <- lookup (typeclassId di) xs
  = let
      dpos = getPosition di
      -- Use tmpVar so the data type variables ids are different than typeclass ones
      appliedData = cTApplys (cTCon i) (map cTVar $ take (length vs) (tmpVarYIdsAt dpos))
      appliedClass = cTApplys (cTCon $ iKName ident) $ appliedData : map cTVar args
      ctx = [CPred di (TAp (cTCon tgt) appliedData : map cTVar args)]
      subst' :: CType -> CType
      subst' t'
        | Just t <- isTyVar t'
        , t == dv
        = appliedData
      subst' t = t
      subst :: CType -> (CType, [CType])
      subst ty = let (a, rs) = splitTAp ty
                 in (subst' a, map subst' rs)
      mkCDef :: CField -> CDef
      mkCDef f =
        let
          CQType preds ty = cf_type f
          tys = subst ty
          (args', ret) = getCQArrows $ cf_type f
          vars = zip args' (tmpVarXIdsAt dpos)
          cvar :: (CQType, Id) -> CExpr
          cvar (t, id)
            | Just v <- isCTyVar t
            , v == dv
            = CCon tgt $ [cVar id]
          cvar (_, id) = cVar id
          fun_name = unQualId $ cf_name f
          call = CApply (cVar fun_name) $ map cvar vars
          y = id_yAt dpos
          body = case isCTyVar ret of
            Just v | v == dv -> Ccase dpos call [CCaseArm (CPCon tgt [CPVar y]) [] (cVar y)]
            _ -> call
        in CDef fun_name (CQType preds $ uncurry cTApplys tys) [CClause (map (CPVar . snd) vars) [] body]
      mkFun :: CField -> CDefl
      mkFun f = CLValueSign (mkCDef f) []
    in Right $ pure $ Cinstance (CQType ctx appliedClass) (map mkFun fs)

doVia _ _ _ (di, tgt) =
  Left (getPosition di, ECannotDerive (pfpString di ++ " via " ++ pfpString tgt))

-- -------------------------

-- | Derive Eq for a struct (product type), and return the instance definition.
-- Two struct values are equal if all their fields are equal.
doSEq :: Position -> Id -> [Type] -> CFields -> CDefn
doSEq dpos ti vs fs = Cinstance (CQType ctx (TAp (cTCon idEq) ty)) [eq, ne]
  where ctx = map (\ (CField { cf_type = CQType _ t }) -> CPred (CTypeclass idEq) [t]) fs
        ty = cTApplys (cTCon ti) vs
        qt = CQType [] (ty `fn` ty `fn` tBool)
        eq = CLValueSign (CDef (idEqualNQ dpos) qt [eqc]) []
        ne = CLValueSign (CDef (idNotEqualNQ dpos) qt [nec]) []
        eqc = CClause [CPVar x, CPVar y] [] eqb
        nec = CClause [CPVar x, CPVar y] [] (eNot dpos (cVApply (idEqualAt dpos) [vx, vy]))
        x = id_xAt dpos
        y = id_yAt dpos
        vx = CVar x
        vy = CVar y
        eqb =
                case fs of
                [] -> eTrue dpos
                fs -> foldr1 (eAnd dpos)
                      [cVApply (idEqualAt dpos) [CSelectTT ti vx (cf_name field),
                                                 CSelectTT ti vy (cf_name field)]
                       | field <- fs ]

-- | Derive Eq for a data (sum type), and return the instance definition
-- Two sum type values are equal if they have the same constructor and the
-- constructor args are equal. Enums are handled similarly (but with slight
-- simplification.)
doDEq :: Position -> Id -> [Type] -> COSummands -> CSummands -> CDefn
doDEq dpos i vs ocs cs = Cinstance (CQType ctx (TAp (cTCon idEq) ty)) [eq, ne]
  where ctx | isEnum ocs = []
            | otherwise = concat [(CPred (CTypeclass idEq) [t] : ps) | oc <- ocs, CQType ps t <- cos_arg_types oc  ]
        ty = cTApplys (cTCon i) vs
        qt = CQType [] (ty `fn` ty `fn` tBool)
        eq = CLValueSign (CDef (idEqualNQ dpos) qt [eqc]) []
        ne = CLValueSign (CDef (idNotEqualNQ dpos) qt [nec]) []
        eqc = CClause [CPVar x, CPVar y] [] eqb
        nec = CClause [CPVar x, CPVar y] [] (eNot dpos (cVApply (idEqualAt dpos) [vx, vy]))
        x = id_xAt dpos
        y = id_yAt dpos
        vx = CVar x
        vy = CVar y
        eqb | isEnum ocs = cVApply (idEqualAt dpos)
                                   [hasSz (cVApply (idPrimOrdAt dpos) [vx]) sz,
                                    cVApply (idPrimOrdAt dpos) [vy]]
            | otherwise =
                Ccase dpos
                      vx
                      (map gen ocs ++
                       [CCaseArm { cca_pattern = CPAny dpos,
                                   cca_filters = [],
                                   cca_consequent = eFalse dpos }])
        -- max tag: the highest tag encoding
        max_tag | null cs = 0
                | otherwise = foldr1 max $ map cis_tag_encoding cs
        sz = cTNum (log2 $ max_tag + 1) tpos
        gen :: COriginalSummand -> CCaseArm
        gen cos =
            CCaseArm { cca_pattern = CPCon1 i cn (CPVar id_x1),
                       cca_filters = [CQGen noType
                                      (CPCon1 i cn (CPVar id_y1)) vy],
                       cca_consequent = cmp }
                where ts = cos_arg_types cos
                      cn = getCOSName cos
                      n = length ts
                      id_x1 = head (tmpVarXIdsAt dpos)
                      id_y1 = head (tmpVarYIdsAt dpos)
                      cmp = if n == 0 then eTrue dpos
                            else cVApply (idEqualAt dpos) [CVar id_x1, CVar id_y1]
        tpos = getIdPosition i


-- -------------------------

-- | Derive Bits for a struct (product type), and return the instance defn.
-- Recursively pack/unpack each field, and concatenate/split the results.
doSBits :: Position -> Id -> [Type] -> CFields -> CDefn
doSBits dpos ti vs fields = Cinstance (CQType ctx (cTApplys (cTCon idBits) [aty, sz])) [pk, un]
  where tiPos = getPosition ti
        ctx = bCtx ++ aCtx ++ cCtx
        cCtx = concatMap (\ (CField { cf_type = CQType q _}) -> q) fields
        bCtx = zipWith (\ (CField { cf_type = cqt@(CQType _ t) }) sv ->
                        CPred (CTypeclass idBits)
                                  [t, cTVarKind
                                      (setIdPosition (getPosition cqt) sv)
                                      KNum]) fields bvs
        aCtx = let f _ [] _ = []
                   f a (s:ss) (n:nn) =
                       CPred (CTypeclass idAdd)
                                 [cTVarKind s KNum, cTVarKind a KNum,
                                  cTVarKind n KNum] : f n ss nn
                   f _ _ _ = internalError "Deriving.doSBits.f: _ (_:_) []"
                   (b, bs) = unconsOrErr "Deriving.doSBits: null bvs" $
                               reverse bvs
                in if null fields then [] else f b bs avs
        avs = take (n-1) (everyThird tmpTyVarIds)
        bvs = take n (everyThird (tail tmpTyVarIds))
        sz = case fields of
                [] -> cTNum 0 tiPos
                [_] -> cTVarKind (setIdPosition tiPos (headOrErr "doSBits" bvs)) KNum
                _   -> cTVarKind (setIdPosition tiPos (lastOrErr "doSBits" avs)) KNum
        aty = cTApplys (cTCon ti) vs
        bty = TAp (cTCon idBit) sz
        n = length fields

        pk = CLValueSign (CDef (idPackNQ dpos) (CQType [] (aty `fn` bty)) [pkc]) []
        pkc = CClause [CPVar x] [] pkb
        x = id_xAt dpos
        vx = CVar x
        pkb = case fields of
                [] -> anyExprAt tiPos
                _  -> foldr1 (eConcat dpos)
                      [cVApply (idPackAt dpos) [CSelectTT ti vx (cf_name field)]
                       | field <- fields]

        un = CLValueSign (CDef (idUnpackNQ dpos) (CQType [] (bty `fn` aty)) [unc]) []
        unc = CClause [CPVar x] [] ukb
        ukb = case fields of
                [] -> CStruct (Just True) ti []
                [field] -> CStruct (Just True) ti [(cf_name field, cVApply (idUnpackAt dpos) [vx])]
                _  -> let xs = take (n-1) (tmpVarXIdsAt dpos)
                          bind = mkBind vx xs
                          mkBind o [] = id
                          mkBind o (x:xs) =
                                monoDef x (cVApply (idPrimSplitAt dpos) [o]) .
                                mkBind (CSelectTT (idPrimPairAt dpos) (CVar x) (idPrimSndAt dpos)) xs
                          mkExp [field] y _ =
                              [(cf_name field, cVApply (idUnpackAt dpos)
                                [CSelectTT (idPrimPairAt dpos) (CVar y) (idPrimSndAt dpos)])]
                          mkExp (field:fields) y (x:xs) =
                              (cf_name field, cVApply (idUnpackAt dpos)
                               [CSelectTT (idPrimPairAt dpos) (CVar x) (idPrimFstAt dpos)]) :
                              mkExp fields x xs
                          mkExp _ _ _ = internalError "Deriving.doSBits.ukb.mkExp: [] _ _ or _ _ []"
                          err = internalError "Deriving.doSBits.ukb.mkExp: no var"
                      in  bind (CStruct (Just True) ti (mkExp fields err xs))


-- | Derive Bits instance for a data (sum) type, with the pack and unpack
-- functions. The packing for a data type consists of a tag and a body. The tag
-- size is log2(n) bits when there are n constructors, and the constructors are
-- numbered from 0 in order of appearance). The body is the packing of each of
-- a constructor's fields concatenated from left to right. When the constructor
-- bodies are not all the same length, they are left padded to the length of
-- the longest body.
-- An enum is like a degenerate form of data type where none of the constructors
-- have a body, and with the added flexibility that the user can specify the
-- tag for a given value.
-- Data tags aren't dense (i.e. don't cover all possible bit encodings) unless
-- there are 2^n constructors, and additionally enum tags may be sparse if
-- the user specifies gaps in the tags.
doDBits :: Position -> Id -> [Type] -> COSummands -> CSummands ->
           Either EMsg [CDefn]
doDBits dpos type_name type_vars original_tags tags
    | not (null (duplicate_tag_encoding_errors type_name tags)) =
        Left (head (duplicate_tag_encoding_errors type_name tags))
doDBits dpos enum_name type_vars original_tags tags
    | isEnum original_tags =
    -- simple case where the fields are just tags, so the number of bits
    -- required to represent the data type is known statically, so
    -- no provisos are required and encoding does not recurse
    let -- unpacked_ctype: original enum type
        unpacked_ctype = cTApplys (cTCon enum_name) type_vars
        -- highest tag encoding
        max_tag | null tags = 0
                | otherwise = foldr1 max [cis_tag_encoding tag | tag <- tags]
        -- # of bits required to represent the tag (i.e., the enum type)
        num_bits_ctype = cTNum (log2 (max_tag + 1)) (getPosition enum_name)
        -- packed_ctype: Bit n (n bits required to represent the enum)
        packed_ctype = TAp (cTCon idBit) num_bits_ctype
        pack_function =
            CDef (idPackNQ dpos) (CQType [] (unpacked_ctype `fn` packed_ctype))
            pack_body
        pack_body = [CClause [] [] (cVar (idPrimOrdAt dpos))]
        unpack_function =
            CDef (idUnpackNQ dpos) (CQType [] (packed_ctype `fn` unpacked_ctype))
                 unpack_body
        -- unpack optimized for [0, 1, ..] (better hardware)
        unpack_body = [CClause [] [] (cVar (idPrimChrAt dpos))]
    in  -- instance Bits unpacked_ctype num_bits_ctype where ...
        Right $
        [Cinstance
         (CQType [] (cTApplys (cTCon idBits) [unpacked_ctype, num_bits_ctype]))
         [CLValueSign pack_function [], CLValueSign unpack_function []]]
doDBits dpos type_name type_vars original_tags tags =
    -- default case where fields contain data in addition to tags: provisos
    -- are required to compute the final bit size
    let -- decl_position: where the original type was declared
        decl_position = getPosition type_name
        -- fix_position: point an id at the type for which we're deriving
        fix_position = setIdPosition decl_position
        -- make_num_vars: turn a list of ids into usable numeric types
        -- fix their position and mark them as KNum
        make_num_vars n l = map (cTVarNum . fix_position) $ take n l
        -- type_ctype: the csyntax type for which we're deriving
        unpacked_ctype = cTApplys (cTCon type_name) type_vars
        -- num_tags: number of tags in the tagged union
        num_tags = length tags
        -- max tag: the highest tag encoding
        max_tag | null tags = 0
                | otherwise = foldr1 max [cis_tag_encoding tag | tag <- tags]
        -- num_tag_bits_ctype: the number of bits required to represent the tag
        num_tag_bits_ctype = cTNum (log2 (max_tag + 1)) decl_position
        -- provisos constraining the final bit size
        provisos = fields_provisos_bits ++ max_field_size_add_provisos ++
                   max_field_size_max_provisos ++ final_bit_size_provisos
        -- make sure all subfields can be turned into bits
        fields_provisos_bits =
            zipWith (\ field sv -> CPred (CTypeclass idBits) [cis_arg_type field, sv])
                    tags field_bit_sizes
        -- max_field_size_provisos constrain max_num_field_bits to an
        --   upper bound of all subfield sizes by context:
        --       add freshvar sizeof(field) max_num_field_bits
        max_field_size_add_provisos
             | num_tags <= 1 = []
             | otherwise =
               zipWith ( \ x sv ->
                         CPred (CTypeclass idAdd)
                                   [x, sv, max_num_field_bits])
                       field_bit_size_paddings field_bit_sizes
        -- max_field_size_max_provisos constrain max_num_field_bits to
        --   the least upper bound of all subfield sizes by constraining
        --   lastvar to be the largest
        max_field_size_max_provisos
             | null tags = []
             | otherwise =
                 let f _ [] _ = []
                     f a (s:ss) (n:nn) =
                         CPred (CTypeclass idMax) [s, a, n] : f n ss nn
                     f _ _ _ = internalError "Deriving.doDBits.f: _ (_:_) []"
                     (b, bs) = unconsOrErr "Deriving.doDBits: null field_bit_sizes" $
                                 reverse field_bit_sizes
                 in  f b bs max_field_size_sofar_vars
        (num_rep_bits_var, max_field_size_sofar_vars) =
          unconsOrErr "Deriving.doDBits: tmpTyVarIds" $
            make_num_vars num_tags (everyThird tmpTyVarIds)
        -- max_num_field_bits: # bits required to represent all fields w/o tags
        max_num_field_bits = last max_field_size_sofar_vars
        -- field_bit_sizes: the bit sizes of the fields (as CTypes)
        field_bit_sizes = make_num_vars num_tags (everyThird (tail tmpTyVarIds))
        -- field_bit_size_paddings: padding between individual field size
        --   and the maximum field size; used only once, as dummy variables
        field_bit_size_paddings = make_num_vars num_tags (everyThird (tail (tail tmpTyVarIds)))
        -- final_bit_size_provisos constrain the final bit size of the
        --   tagged union: tag size + max(field sizes) = final size
        -- num_rep_bits_ctype: the final bit size of the tagged union
        (final_bit_size_provisos, num_rep_bits_ctype) =
                case original_tags of
                []  -> ([], cTNum 0 decl_position)
                [_] -> ([], headOrErr "doDBits" field_bit_sizes)
                _   -> ([CPred (CTypeclass idAdd)
                                   [num_tag_bits_ctype,
                                    max_num_field_bits,
                                    num_rep_bits_var]],
                        num_rep_bits_var)
        packed_ctype = TAp (cTCon idBit) num_rep_bits_ctype
        pack_function =
            CDef (idPackNQ dpos) (CQType [] (unpacked_ctype `fn` packed_ctype))
                 pack_clauses
        pack_clauses
            | num_tags == 1 =
                [CClause [CPCon1 type_name
                          (getCISName (headOrErr "doDBits" tags)) (CPVar x)] []
                 (cVApply (idPackAt dpos) [vx])]
            | otherwise = [CClause [CPVar x] [] (cVApply (idPrimConcatAt dpos) [tag_expr, body_expr])]

        tag_expr = hasSz (cVApply (idPrimOrdAt dpos) [vx]) num_tag_bits_ctype
        body_expr = Ccase decl_position vx $ zipWith mkArm tags field_bit_sizes

        mkArm tag field_sz = CCaseArm { cca_pattern = CPCon1 type_name (getCISName tag) (CPVar x)
                                      , cca_filters = []
                                      , cca_consequent = pkBody field_sz
                                      }

        pkBody sz = cVApply (idPrimConcatAt dpos) [anyExprAt decl_position,
                                                   hasSz (cVApply (idPackAt dpos) [vx]) sz ]

        unpack_function = CDef (idUnpackNQ dpos) unpack_type unpack_clauses
        unpack_type = CQType [] (packed_ctype `fn` unpacked_ctype)
        unpack_clauses
            -- if there's only one, unpack the contents
            | num_tags == 1 = [CClause [CPVar x] [] (CCon1 type_name (getCISName (headOrErr "doDBits" tags))
                                                  (cVApply (idUnpackAt dpos) [vx]))]
             | otherwise = [CClause [CPVar x] []
                            (monoDef y (cVApply (idPrimSplitAt dpos) [vx]) $
                             Ccase dpos
                                   (hasSz (CSelectTT (idPrimPairAt dpos) vy (idPrimFstAt dpos))
                                    num_tag_bits_ctype)
                                   (map mkUn tags))]
        mkUn tag =
            CCaseArm { cca_pattern = CPLit (num_to_cliteral_at decl_position
                                            (cis_tag_encoding tag)),
                       cca_filters = [],
                       cca_consequent = (CCon1 type_name (getCISName tag)
                                         unBody) }
        unBody = cVApply (idUnpackAt dpos) [cVApply (idPrimTruncAt dpos)
                                            [CSelectTT (idPrimPairAt dpos) vy (idPrimSndAt dpos)]]
        x = id_xAt dpos
        y = id_yAt dpos
        vx = CVar x
        vy = CVar y
    in  Right $
        [Cinstance (CQType provisos
                    (cTApplys (cTCon idBits) [unpacked_ctype,
                                              num_rep_bits_ctype]))
         [CLValueSign pack_function [], CLValueSign unpack_function []]]

hasSz :: CExpr -> Type -> CExpr
hasSz e s = CHasType e (CQType [] (TAp tBit s))


-- -------------------------

-- | Derive FShow for a struct (product type), and return the instance defn.
-- FShow is the name of each field followed by show of its value, all wrapped
-- in braces.
doSFShow :: Position -> Id -> [Type] -> CFields -> CDefn
doSFShow dpos ti vs fields =
    Cinstance (CQType ctx (cTApplys (cTCon idFShow) [aty])) [fshow_function]
  where
        ctx = bCtx ++ cCtx
        cCtx = concatMap (\ (CField { cf_type = CQType q _}) -> q) fields
        bCtx = map (\ (CField { cf_type = cqt@(CQType _ t) }) ->
                        CPred (CTypeclass idFShow) [t])
                   fields

        aty = cTApplys (cTCon ti) vs
        fty = cTCon idFmt

        fshow_function =
            CLValueSign
                (CDef (idfshowNQ dpos)
                      (CQType [] (aty `fn` fty))
                      [fshow_clause])
                []
        fshow_clause = CClause [CPVar x] [] fshow_body

        x = id_xAt dpos
        vx = CVar x
        fshow_body =
            let sid = getIdBaseString ti
            in  CTaskApply (CVar (idFormatAt dpos)) $
                    [ stringLiteralAt dpos (sid ++ " { ") ] ++
                    field_fmts ++
                    [ stringLiteralAt dpos
                          (case fields of
                             [] -> "}"
                             _ -> " }") ]

        field_fmts =
            let mkFieldFmt field =
                    let fid = cf_name field
                        fstr = getIdBaseString fid
                    in
                        [ stringLiteralAt dpos (fstr ++ ": "),
                          cVApply (idfshowAt dpos) [CSelectTT ti vx (cf_name field)] ]
                sepstr = stringLiteralAt dpos ", "
            in  intercalate [sepstr] $ map mkFieldFmt fields


-- | Derive FShow for a data (sum type), and return the instance definition.
-- FShow is the constructor name followed by show of each constructor arg
-- in braces.
doDFShow :: Position -> Id -> [Type] -> COSummands -> CSummands -> CDefn
doDFShow dpos enum_name type_vars original_tags tags
    | isEnum original_tags =
    let
        enum_ctype = cTApplys (cTCon enum_name) type_vars
        fmt_ctype = cTCon idFmt

        fshow_function =
            CLValueSign
                (CDef (idfshowNQ dpos)
                      (CQType [] (enum_ctype `fn` fmt_ctype))
                      fshow_body)
                []

        fshow_body = [ mk_fshow_clause tag | tag <- tags]
        mk_fshow_clause tag =
            let tag_id = getCISName tag
                tag_str = getIdBaseString tag_id
                enum_pattern =
                    [CPCon1 enum_name tag_id
                     (CPstruct (Just True) (idPrimUnitAt dpos) [])]
                fmt_expr =
                    CTaskApply (CVar (idFormatAt dpos)) [ stringLiteralAt dpos tag_str ]
            in  CClause enum_pattern [] fmt_expr
    in
        Cinstance
            (CQType [] (cTApplys (cTCon idFShow) [enum_ctype]))
            [fshow_function]
doDFShow dpos union_name type_vars original_tags tags =
    let
        union_ctype = cTApplys (cTCon union_name) type_vars
        fmt_ctype = cTCon idFmt

        provisos =
            let mkProviso f = CPred (CTypeclass idFShow) [cis_arg_type f]
            in  map mkProviso tags

        fshow_function =
            CLValueSign
                (CDef (idfshowNQ dpos)
                      (CQType [] (union_ctype `fn` fmt_ctype))
                      fshow_body)
                []

        fshow_body = [ mk_fshow_clause tag | tag <- tags]
        mk_fshow_clause tag =
            let tag_id = getCISName tag
                tag_str = getIdBaseString tag_id
                x = id_xAt dpos
                union_pattern =
                    [CPCon1 union_name tag_id (CPVar x)]
                -- XXX if the associated value is void/unit then don't display?
                fmt_expr =
                    CTaskApply (CVar (idFormatAt dpos))
                        [ stringLiteralAt dpos ("tagged " ++ tag_str ++ " "),
                          cVApply (idfshowAt dpos) [CVar x] ]
            in  CClause union_pattern [] fmt_expr
    in
        Cinstance
            (CQType provisos (cTApplys (cTCon idFShow) [union_ctype]))
            [fshow_function]


-- -------------------------

-- | Derive the Bounded instance for a data (sum type), and return the instance
-- definition. The min/max is the first/last constructor, with the min/max of
-- each constructor arg, if present.
doDBounded :: Position -> Id -> [Type] -> COSummands -> CSummands -> CDefn
doDBounded dpos i vs ocs cs =
    --if not (all (null . snd) ocs)
    --then compileError ("Cannot derive Bounded for " ++ show i)
    --else
        Cinstance (CQType ctx (TAp (cTCon idBounded) aty)) [maxB, minB]
  where -- this is more restrictive than it needs to be (insisting on Bounded for each term, not just the first and last
        -- this is motivated by what Bounded "should" mean rather than the current requirements of the Bounded class
        ctx | isEnum ocs = []
            | otherwise = [CPred (CTypeclass idBounded) [cis_arg_type field] | field <- cs]
        aty = cTApplys (cTCon i) vs

        -- need to special-case if the constructor takes no arguments
        firstEmpty = (null . cos_arg_types) (headOrErr "doDBounded" ocs)
        lastEmpty = (null . cos_arg_types) (lastOrErr "doDBounded" ocs)
        minBVal = if firstEmpty
                  then (CCon (getCISName (headOrErr "doDBounded" cs)) [])
                  else (CCon1 i (getCISName (headOrErr "doDBounded" cs)) (CVar (idMinBoundAt dpos)))
        maxBVal = if lastEmpty
                  then (CCon (getCISName (lastOrErr "doDBounded" cs)) [])
                  else (CCon1 i (getCISName (lastOrErr "doDBounded" cs)) (CVar (idMaxBoundAt dpos)))
        minB = CLValueSign (CDef (idMinBoundNQ dpos) (CQType [] aty) [CClause [] [] minBVal]) []
        maxB = CLValueSign (CDef (idMaxBoundNQ dpos) (CQType [] aty) [CClause [] [] maxBVal]) []

doDDefaultValue :: Position -> Id -> [Type] -> COSummands -> CSummands -> CDefn
doDDefaultValue dpos i vs ocs (cs : _) = Cinstance (CQType ctx (TAp (cTCon idDefaultValue) ty)) [def]
  where ctx   = [ CPred (CTypeclass idDefaultValue) [getRes (cis_arg_type cs)] ]
        ty    = cTApplys (cTCon i) vs
        body  = CCon1 i (getCISName cs) (CVar (id_defaultValueAt dpos))
        def   = CLValueSign (CDef (id_defaultValueNQ dpos) (CQType [] ty) [CClause [] [] body]) []
doDDefaultValue dpos i vs ocs [] = internalError ("Data type has no constructors: " ++ ppReadable (dpos, i, vs))

doDGeneric :: SymTab -> Id -> Position -> Id -> [Type] -> COSummands -> Either EMsg [CDefn]
doDGeneric r packageid dpos i vs ocs = mkGenericInstance r packageid dpos i vs True
  [(cn, mfns, ftys) | COriginalSummand {cos_names=cn:_, cos_arg_types=ftys, cos_field_names=mfns} <- ocs]

-- -------------------------

-- | Derive Bounded for a struct (product type), and return the definition of
-- the instance.
-- The min/max for a struct is the min/max for each of its fields.
doSBounded :: Position -> Id -> [Type] -> CFields -> CDefn
doSBounded dpos i vs fs = Cinstance (CQType ctx (TAp (cTCon idBounded) aty)) [maxB, minB]
  where aty = cTApplys (cTCon i) vs
        ctx = map (\ (CField {cf_type = CQType _ t}) -> CPred (CTypeclass idBounded) [t]) fs
        minB = mmDef (idMinBoundNQ dpos) (idMinBoundAt dpos)
        maxB = mmDef (idMaxBoundNQ dpos) (idMaxBoundAt dpos)
        mmDef md mv =
            let mfs = [ (cf_name f, CVar mv) | f <- fs ]
                str = CStruct (Just True) i mfs
            in        CLValueSign (CDef md (CQType [] aty) [CClause [] [] str]) []

doSDefaultValue :: Position -> Id -> [Type] -> CFields -> CDefn
doSDefaultValue dpos i vs fs = Cinstance (CQType ctx (TAp (cTCon idDefaultValue) ty)) [def]
  where ctx = map (\ (CField {cf_type = CQType _ t}) -> CPred (CTypeclass idDefaultValue) [t]) fs
        ty  = cTApplys (cTCon i) vs
        str = CStruct (Just True) i [ (cf_name f, CVar (id_defaultValueAt dpos)) | f <- fs ]
        def = CLValueSign (CDef (id_defaultValueNQ dpos) (CQType [] ty) [CClause [] [] str]) []

doSGeneric :: SymTab -> Id -> Position -> Id -> [Type] -> CFields -> Either EMsg [CDefn]
doSGeneric r packageid dpos i vs fs = mkGenericInstance r packageid dpos i vs False
  [(i, Just [fn | CField {cf_name=fn} <- fs], [fty | CField {cf_type=fty} <- fs])]

-- Build an instance of Generic for a struct / data declaration,
-- along with any needed poly field wrapper structs and instances
-- Arguments:
--   r == the symbol table
--   packageid == the name of the package
--   dpos == the position of the struct / data declaration
--   i == the name of the struct / data type
--   vs == the type parameters to which the type is applied
--   isData == is the type a data declaration (vs. struct)
--   summands == a list of tuples (constructor name, field names if constructor has named fields, field types)
mkGenericInstance :: SymTab -> Id -> Position -> Id -> [Type] -> Bool -> [(Id, Maybe [Id], [CQType])] ->
                     Either EMsg [CDefn]
mkGenericInstance r packageid dpos i vs isData summands =
  fmap concat $ sequence $ wrapDcls ++ [Right [inst]]
  where ty  = cTApplys (cTCon i) vs
        tvset = S.fromList (tv ty)

        fieldHigherRank :: CQType -> Bool
        fieldHigherRank fty = not $ S.fromList (tv fty) `S.isSubsetOf` tvset

        preds = concat [ps | (_, _, ftys) <- summands, fty@(CQType ps _) <- ftys,
                        not $ fieldHigherRank fty]

        fieldNames (Just fns) dpos = fns
        fieldNames Nothing dpos = [mk_dangling_id ("_" ++ show (k :: Int)) dpos
                                  | k <- [1..]]  -- Infinite stream, but OK since this is always zipped with a list of field types

        wrapDcls = concat [mkGenericRepWrap r dpos i isData cn fn vs fty
                          | (cn, mfns, ftys) <- summands,
                            (fn, fty@(CQType ps _)) <- zip (fieldNames mfns dpos) ftys,
                            fieldHigherRank fty]
        rep = cTApplys (cTCon idMeta)
          [cTApplys (cTCon idMetaData)
           [cTStr (getIdBase i) dpos,
            cTStr (getIdBase packageid) dpos,
            tMkTuple dpos
             [case getTypeKind v of
                Just KStar -> cTApplys (cTCon idStarArg) [v]
                Just KNum -> cTApplys (cTCon idNumArg) [v]
                Just KStr -> cTApplys (cTCon idStrArg) [v]
                Just (Kfun KStar KStar) -> cTApplys (cTCon idStarConArg) [v]
                Just (Kfun KNum KStar) -> cTApplys (cTCon idNumConArg) [v]
                _ -> cTCon idOtherConArg
             | v <- vs],
            cTNum (toInteger $ length summands) dpos],
           tMkEitherTree dpos
            [cTApplys (cTCon idMeta)
              [cTApplys (cTCon $ case mfns of
                            Just _ -> idMetaConsNamed
                            Nothing -> idMetaConsAnon)
                [cTStr (getIdBase cn) dpos,
                  cTNum k dpos,
                  cTNum (toInteger $ length ftys) dpos],
                tMkTuple dpos
                [cTApplys (cTCon idMeta)
                  [cTApplys (cTCon idMetaField)
                    [cTStr (getIdBase fn) dpos, cTNum j dpos],
                    (if fieldHigherRank fty
                     then TAp (cTCon idConcPoly) $
                      cTApplys (cTCon $ genericRepWrapName dpos i isData cn fn) vs
                     else TAp (cTCon idConc) ty)]
                | (j, fn, fty@(CQType _ ty)) <- zip3 [0..] (fieldNames mfns dpos) ftys]]
            | (k, (cn, mfns, ftys)) <- zip [0..] summands]]
        x = id_xAt dpos
        meta = idMetaAt dpos
        conc = idConcAt dpos
        concPoly = idConcPolyAt dpos
        from = CLValue (idFromNQ dpos)
          [CClause [if isData
                    then CPCon1 i cn (CPVar x)
                    else CPVar x] [] $
           CCon meta
            [mkEitherTree dpos k (length summands) $
             CCon meta
              [mkTuple dpos
               [CCon meta
                [if fieldHigherRank fty
                 then CCon concPoly
                  [CStruct (Just True)
                    (genericRepWrapName dpos i isData cn fn)
                    [(idPolyWrapFieldAt dpos, CSelect (CVar x) fn)]]
                 else CCon conc [if isJust mfns || length ftys > 1
                                 then CSelect (CVar x) fn
                                 else CVar x]]
               | (fn, fty) <- zip (fieldNames mfns dpos) ftys]]]
          | (k, (cn, mfns, ftys)) <- zip [0..] summands] []
        to = CLValue (idToNQ dpos)
          [CClause
           [CPCon meta
            [pMkEitherTree dpos k (length summands) $
             CPCon meta
              [pMkTuple dpos
               [CPCon meta
                [CPCon (if fieldHigherRank fty then concPoly else conc)
                 [CPVar $ mkId dpos $ mkFString $ "a" ++ show (j :: Int)]]
               | (j, fty) <- zip [1..] ftys]]]] [] $
            let args = [
                  if fieldHigherRank fty
                  then CSelect (CVar $ mkId dpos $ mkFString $ "a" ++ show j) (idPolyWrapFieldAt dpos)
                  else CVar $ mkId dpos $ mkFString $ "a" ++ show (j :: Int)
                  | (j, fty) <- zip [1..] ftys]
            in case mfns of
              Nothing -> CCon cn args
              Just fns -> CStruct (Just (not isData)) cn $ zip fns args
          | (k, (cn, mfns, ftys)) <- zip [0..] summands] []
        inst = Cinstance (CQType preds (TAp (TAp (cTCon idGeneric) ty) rep)) [from, to]

-- Build a wrapper struct for generic representation of a polymorphic field.
-- Otherwise it isn't possible to handle such fields genericly, as the
-- representation type would contain free polymorphic type variables.
-- Arguments:
--   r == the symbol table
--   pos == the position of the struct / data declaration
--   tid == the name of the struct / data type containing the wrapped field
--   isData == is the type a data declaration (vs. struct)
--   cid == the name of the constructor containing the wrapped field
--   fid == the name of the wrapped field
--   ty_vars == the non-polymorphic type variables in the wrapped type
--   fty == the type of the wrapped field
mkGenericRepWrap :: SymTab -> Position -> Id -> Bool -> Id -> Id -> [Type] -> CQType ->
                    [Either EMsg [CDefn]]
mkGenericRepWrap r pos tid isData cid fid ty_vars fty =
  [Right [Cstruct True
          (SPolyWrap tid (if isData then Just cid else Nothing) fid)
          (IdK $ addIdProp i IdPInternal) vs fields []],
   -- Need to generate instances of PrimMakeUninitialized, PrimMakeUndefined and PrimDeepSeqCond
   -- for the wrapper, since the ConcPoly instances call to these through the evaluator primitives
   Right [
      Cinstance (CQType [] (TAp (cTCon idClsUninitialized) (cTApplys (cTCon i) ty_vars)))
        [CLValue (idMakeUninitializedNQ pos)
          [CClause [CPVar x, CPVar y] []
            (CStruct (Just True) i [(idPolyWrapFieldAt pos, CApply (CVar (idPrimUninitializedAt pos)) [CVar x, CVar y])])] []],
      Cinstance (CQType [] (TAp (cTCon idUndefined) (cTApplys (cTCon i) ty_vars)))
        [CLValue (idMakeUndefinedNQ pos)
          [CClause [CPVar x, CPVar y] []
            (CStruct (Just True) i [(idPolyWrapFieldAt pos, CApply (CVar (idBuildUndefAt pos)) [CVar x, CVar y])])] []]]]
  where i = genericRepWrapName pos tid isData cid fid
        x = id_xAt pos
        y = id_yAt pos
        vs = map (getTyVarId . head . tv) ty_vars
        fields =
          [CField {cf_name = idPolyWrapFieldAt pos,
                   cf_pragmas = Nothing,
                   cf_type = fty,
                   cf_default = [],
                   cf_orig_type = Nothing}]

-- Get the name of the generated wrapper struct
genericRepWrapName :: Position -> Id -> Bool -> Id -> Id -> Id
genericRepWrapName pos tid isData cid fid = mkId pos $ concatFString $
  [getIdBase tid, mkFString "_"] ++
  (if isData then [getIdBase cid, mkFString "_"] else []) ++
  [getIdBase fid]

-- -------------------------

isTyVar :: CType -> Maybe Id
isTyVar (TVar tvar) = Just $ tv_name tvar
isTyVar _ = Nothing

isCTyVar :: CQType -> Maybe Id
isCTyVar (CQType _ t) = isTyVar t

-- -------------------------

eNot :: Position -> CExpr -> CExpr
eNot pos e = cVApply (idNotAt pos) [e]
eAnd :: Position -> CExpr -> CExpr -> CExpr
eAnd pos e1 e2 = cVApply (idAndAt pos) [e1, e2]
eConcat :: Position -> CExpr -> CExpr -> CExpr
eConcat pos e1 e2 = cVApply (idPrimConcatAt pos) [e1, e2]

eTrue, eFalse :: Position -> CExpr
eTrue pos = CCon (idTrueAt pos) []
eFalse pos = CCon (idFalseAt pos) []

monoDef :: Id -> CExpr -> CExpr -> CExpr
monoDef v b e = CApply (CLam (Right v) e) [b]

everyThird :: [Id] -> [Id]
everyThird (x:_:_:xs) = x : everyThird xs
everyThird [] = internalError "Deriving.everyThird: []"
everyThird [_] = internalError "Deriving.everyThird: [_]"
everyThird [_,_] = internalError "Deriving.everyThird: [_,_]"

-- these identifiers are explicitly unqualified because we do not know
-- what packages instances for struct or union components are found
idEqualNQ :: Position -> Id
idEqualNQ pos = setIdPosition pos (unQualId idEqual)
idNotEqualNQ :: Position -> Id
idNotEqualNQ pos = setIdPosition pos (unQualId idNotEqual)
idPackNQ :: Position -> Id
idPackNQ pos = setIdPosition pos (unQualId idPack)
idUnpackNQ :: Position -> Id
idUnpackNQ pos = setIdPosition pos (unQualId idUnpack)
idfshowNQ :: Position -> Id
idfshowNQ pos = setIdPosition pos (unQualId idfshow)
idMaxBoundNQ :: Position -> Id
idMaxBoundNQ pos = setIdPosition pos (unQualId idMaxBound)
idMinBoundNQ :: Position -> Id
idMinBoundNQ pos = setIdPosition pos (unQualId idMinBound)
id_defaultValueNQ :: Position -> Id
id_defaultValueNQ pos = setIdPosition pos (unQualId id_defaultValue)
idMakeUndefinedNQ :: Position -> Id
idMakeUndefinedNQ pos = setIdPosition pos (unQualId idMakeUndef)
idMakeUninitializedNQ :: Position -> Id
idMakeUninitializedNQ pos = setIdPosition pos (unQualId idPrimMakeUninitialized)
idFromNQ :: Position -> Id
idFromNQ pos = setIdPosition pos (unQualId idFrom)
idToNQ :: Position -> Id
idToNQ pos = setIdPosition pos (unQualId idTo)

----

mkConv :: (CExpr -> CExpr) -> (CExpr -> CExpr) -> [Id] -> CType -> CType -> (CExpr -> CExpr)
mkConv con coCon _ v v' | v == v' = con
mkConv con coCon (x:xs) v (TAp (TAp (TCon (TyCon arr _ _)) a) r) | arr == idArrow noPosition =
        \ e -> CLam (Right x)
                 (mkConv con coCon xs v r
                    (CApply e [mkConv coCon con xs v a (CVar x)]))
mkConv _ _ _ v t = \ e -> e

-- generate errors for duplicate tag encodings
duplicate_tag_encoding_errors :: Id -> [CInternalSummand] -> [EMsg]
duplicate_tag_encoding_errors type_name [] = []
duplicate_tag_encoding_errors type_name (tag:rest_tags) =
    duplicate_tag_encoding_error type_name tag rest_tags ++
    duplicate_tag_encoding_errors type_name rest_tags

-- generate errors for encodings conflicting with that of the current tag
duplicate_tag_encoding_error :: Id -> CInternalSummand -> [CInternalSummand]
                             -> [EMsg]
duplicate_tag_encoding_error type_name tag rest_tags
    | null duplicate_tags = []
    | otherwise = [(getPosition tag,
                    EOverlappingTagEncoding (getIdBaseString type_name)
                    (cis_tag_encoding tag) (first_tag:duplicate_tags))]
    where first_tag = (getPosition tag, pfpString (getCISName tag))
          duplicate_tags =
              [(getPosition next_tag, pfpString (getCISName next_tag))
               | next_tag <- rest_tags,
                 cis_tag_encoding next_tag == cis_tag_encoding tag]

addAutoDeriv :: Flags -> SymTab -> Id -> [CType] -> Id -> [CTypeclass]
                 -> [CTypeclass]
addAutoDeriv flags r i tvs clsId derivs
                         -- incoherent matches are resolved *after* reducePred
    | Right True <- tiResult (runTI flags False r check) = derivs
  where check = do
          let (kind, sort) =
                  -- trace ("check undef: " ++ show clsId) $
                  case findType r i of
                    Just (TypeInfo _ k _ s _) -> (k, s)
                    _ -> internalError "Deriving.addAutoDeriv: findType"
          let t = cTApplys (TCon (TyCon i (Just kind) sort)) tvs
          cls <- findCls (CTypeclass clsId)
          -- Look for an instance where the first parameter is the specified type
          -- and any remaining parameters are filled in with variables.
          -- This is needed for Generic.
          vp <- mkVPredFromPred [] (IsIn cls $ t : (map TVar $ tail $ csig cls))
          -- if there is an existing undefined instance, the predicate will reduce
          mreduce <- reducePred [] Nothing vp
          -- trace (show clsId ++ ": " ++ ppReadable mreduce) $
          return (isJust mreduce)

addAutoDeriv flags r i tvs clsId derivs =
  -- trace ("auto-derive: " ++ ppReadable (clsId, i))
  (CTypeclass clsId) : derivs

-- All types are automatically given instances for the typeclasses in
-- autoderivedClasses if an explicit instance isn't provided by the user.
-- Implement this by adding the classes to the derive list for each type.
addAutoDerivs :: Flags -> SymTab -> Id -> [CType] -> [CTypeclass]
                  -> [CTypeclass]
addAutoDerivs flags r i tvs derivs =
  -- trace ("autoderivedClasses for " ++ show i ++ ": " ++ ppReadable autoderivedClasses) $
  foldr (f . setPos) derivs autoderivedClasses
   where pos    = getIdPosition i
         setPos clsId = setIdPosition pos (unQualId clsId)
         f = addAutoDeriv flags r i tvs

getStockTC :: CDeriving -> [CTypeclass]
getStockTC (CStock tcs) = tcs
getStockTC _ = []

getStockDerivs :: [CDeriving] -> [CTypeclass]
getStockDerivs = concatMap getStockTC

getViaTC :: CDeriving -> Maybe (CTypeclass, Id)
getViaTC (CVia tc id) = Just (tc, id)
getViaTC _ = Nothing

getViaDerivs :: [CDeriving] -> [(CTypeclass, Id)]
getViaDerivs = mapMaybe getViaTC

-- -------------------------

-- | The instances that the deriving clauses in a package ask for, as
-- (qualified class, qualified type name, position of the class in the
-- clause).  A stock class is the one 'derive' makes an instance of.
-- Classes added by 'addAutoDerivs' are not included.
derivedInstances :: SymTab -> Id -> [CDefn] -> [(Id, Id, Position)]
derivedInstances r packageid ds =
    [ (cls, qualId packageid (iKName ik), getPosition ci)
    | (ik, derivs) <- mapMaybe declDerivs ds
    , (ci, cls) <- [ (ci, cls) | CTypeclass ci <- getStockDerivs derivs
                               , Just cls <- [find (qualEq ci) stockClasses] ] ++
                   [ (ci, qualClassId r ci) | (CTypeclass ci, _) <- getViaDerivs derivs ] ]
  where declDerivs d@(Cdata {}) = Just (cd_name d, cd_derivings d)
        declDerivs (Cstruct _ _ ik _ _ derivs) = Just (ik, derivs)
        declDerivs _ = Nothing
        stockClasses = [idEq, idBits, idBounded, idDefaultValue, idFShow, idGeneric]

qualClassId :: SymTab -> Id -> Id
qualClassId r i = case findSClass r (CTypeclass i) of
                    Just c -> typeclassId (name c)
                    Nothing -> i

qualTypeId :: SymTab -> Id -> Id
qualTypeId r i = case findType r i of
                   Just (TypeInfo { ti_qual_id = Just qi }) -> qi
                   _ -> i

-- | If the instance with this head was created by a deriving clause
-- (see 'derivedInstances'), add a note to each error saying so, which
-- points at the class in that clause (unless the error is already
-- reported at that position).  The generated code has no source
-- positions of its own, so without the note an error in it can show up
-- with an unknown position and no hint of where it came from.
addDerivedInstanceNote :: SymTab -> [(Id, Id, Position)] -> CType -> [EMsg] -> [EMsg]
addDerivedInstanceNote r derived inst_head emsgs = fromMaybe emsgs $ do
    (TCon (TyCon cls _ _), arg : _) <- Just (splitTAp inst_head)
    (TCon (TyCon ty _ _), _) <- Just (splitTAp arg)
    let cls' = qualClassId r cls
        ty' = qualTypeId r ty
    (_, _, pos) <- find (\ (c, t, _) -> c == cls' && t == ty') derived
    let mpos p = if p == pos then Nothing else Just pos
    return [ (p, EInDerivedInstance (pfpString cls) (pfpString ty) (mpos p) e)
           | (p, e) <- emsgs ]

-- -------------------------
