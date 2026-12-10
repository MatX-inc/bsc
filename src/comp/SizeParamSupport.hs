module SizeParamSupport (
    SizePolyReason(..),
    sizePolyReasonText,
    sizePolyUnsupported,
    sizeParamSkipped,
    chkSizeParamSupport
) where

import qualified Data.List as L
import qualified Data.Set as S

import ASyntax
import ASyntaxUtil (findAExprs, aType)
import Backend (Backend(..))
import Classic (isClassic)
import Error (EMsg, WMsg, ErrMsg(..))
import Flags (Flags, backend, useDPI, synthesize)
import FStringCompat (getFString)
import Id (Id, getIdBaseString)
import Position (Position(..), getPosition)
import Pragma (PProp(..))

-- Enumerates every compiler construct or mode that is currently unsupported
-- on modules with synthesized numeric size parameters.
data SizePolyReason
    = SPRDynIndexSymLen
    | SPRSymVecPack
    | SPRSymIdxReq
    | SPRSymIdxCmpWidth
    | SPRSymVecImpCond
    | SPRSymIdxStaticCheck
    | SPRSymVecState
    | SPRSymVecFold
    | SPRSymVecGenRule
    | SPRForeignVerilogFn
    | SPRDPIImport
    | SPRBitBlast
    | SPRSynthesizePass
    | SPRBluesimTop
    | SPRDumpLambdaCalc
    | SPRDumpSAL
    deriving (Eq, Ord, Show, Enum, Bounded)

sizePolyReasonText :: SizePolyReason -> (String, String)
sizePolyReasonText reason =
    let attrWord = if isClassic() then "the `{-# verilog #-}' pragma" else "the synthesize attribute"
    in  case reason of
          SPRDynIndexSymLen ->
              ( "Dynamic indexing into a Vector whose length depends on a synthesized size parameter"
              , "A Vector of symbolic length can be stored and passed whole, or remove " ++
                attrWord ++ " so the module is specialized per call site." )
          SPRSymVecPack ->
              ( "Packing a transformed symbolic-length Vector into a flat bit vector"
              , "Select elements from the Vector directly, pass an unpacked Vector through unchanged, or remove " ++
                attrWord ++ " so the module is specialized per call site." )
          SPRSymIdxReq ->
              ( "A numeric obligation over a symbolic Vector index that cannot be projected to module size parameters"
              , "Simplify the index arithmetic so its bounds are linear or piecewise-monotone in the index, or remove " ++
                attrWord ++ " so the module is specialized per call site." )
          SPRSymIdxCmpWidth ->
              ( "An Integer comparison over a symbolic Vector index whose operand width exceeds 256 bits"
              , "Reduce the constant magnitudes in the comparison, or remove " ++
                attrWord ++ " so the module is specialized per call site." )
          SPRSymVecImpCond ->
              ( "An implicit condition of a symbolic-length Vector that depends on the element index"
              , "Use a uniform element guard across lanes, select a single element before inspecting its condition, or remove " ++
                attrWord ++ " so the module is specialized per call site." )
          SPRSymIdxStaticCheck ->
              ( "Inspecting `isStaticInteger' on a symbolic Vector generator index"
              , "Avoid branching on `isStaticInteger' of a generator index (branch on `valueOf(n)' instead), or remove " ++
                attrWord ++ " so the module is specialized per call site." )
          SPRSymVecState ->
              ( "Instantiating non-register modules in a symbolic-length Vector state array"
              , "Symbolic-length state arrays currently support register primitives (mkReg, mkRegU, mkRegA), or remove " ++
                attrWord ++ " so the module is specialized per call site." )
          SPRSymVecFold ->
              ( "Folding a symbolic-length Vector with an unsupported reduction operator"
              , "Symbolic-length folds currently support associative additive/bitwise reductions ((+), (|), (&), (^), (||), (&&)), or remove " ++
                attrWord ++ " so the module is specialized per call site." )
          SPRSymVecGenRule ->
              ( "Joining actions or rules over a symbolic-length Vector with unsupported or non-lane-local effects"
              , "Symbolic-length joinActions/joinRules currently require lane-local writes to symbolic register arrays (and no cross-lane reads or scheduling pragmas in joinRules), or remove " ++
                attrWord ++ " so the module is specialized per call site." )
          SPRForeignVerilogFn ->
              ( "Classic `foreign' Verilog function with a port list applied at a symbolic bit width"
              , "Use a fixed-width foreign Verilog function, import the module via `import \"BVI\"', or remove " ++
                attrWord ++ " so the module is specialized per call site." )
          SPRDPIImport ->
              ( "Polymorphic `import \"BDPI\"' function called at a symbolic width with `-use-dpi'"
              , "Omit `-use-dpi' (VPI supports arbitrary widths at run time), call a fixed-width BDPI import, or remove " ++
                attrWord ++ " so the module is specialized per call site." )
          SPRBitBlast ->
              ( "The `bit_blast' attribute on a module"
              , "Remove `bit_blast', or remove " ++ attrWord ++
                " so the module is specialized to concrete port widths." )
          SPRSynthesizePass ->
              ( "The `-synthesize' backend pass on a module"
              , "Omit `-synthesize', or remove " ++ attrWord ++
                " so the module is specialized to concrete widths." )
          SPRBluesimTop ->
              ( "Linking a size-parameterized module directly as the Bluesim top-level module"
              , "Instantiate the module at concrete numeric type arguments inside a non-parameterized wrapper module and link that wrapper as the Bluesim top level." )
          SPRDumpLambdaCalc ->
              ( "`-ddumpLambdaCalculus'", "" )
          SPRDumpSAL ->
              ( "`-ddumpSAL'", "" )

sizePolyUnsupported :: Position -> SizePolyReason -> [Id] -> EMsg
sizePolyUnsupported pos reason ps =
    let (what, hint) = sizePolyReasonText reason
    in  (pos, ESizePolyUnsupported what (map getIdBaseString ps) hint)

sizeParamSkipped :: Position -> SizePolyReason -> [Id] -> WMsg
sizeParamSkipped pos reason ps =
    let (what, _) = sizePolyReasonText reason
    in  (pos, WSizeParamSkipped what (map getIdBaseString ps))

-- Pre-scheduling validation of APackage constructs that cannot be lowered
-- when the module carries synthesized numeric size parameters.
chkSizeParamSupport :: Flags -> [PProp] -> APackage -> [EMsg]
chkSizeParamSupport flags pps apkg
    | null ps   = []
    | otherwise = dedupAndSort (dpiErrs ++ bitBlastErrs ++ synthErrs)
  where
    ps = apkg_size_params apkg
    modPos = getPosition (apkg_name apkg)

    isSymType t = any (not . isConcreteSize) (aTypeSizes t)

    -- Under -verilog -use-dpi, polymorphic BDPI imports are monomorphized per
    -- concrete call-site width, which is impossible when an argument or return
    -- width is symbolic.
    dpiErrs
      | useDPI flags && backend flags == Just Verilog =
          let exprCalls =
                [ getPosition fid
                | e@(AFunCall { ae_objid = fid, ae_isC = True, ae_args = args }) <-
                    findAExprs collectCCalls apkg
                , isSymType (ae_type e) || any (isSymType . aType) args ]
              allActs =
                concatMap arule_actions (apkg_rules apkg) ++
                concatMap ifcActions (apkg_interface apkg)
              actCalls =
                [ getPosition fid
                | act <- allActs
                , Just fid <- [symCActionId act] ]
          in  [ (pos, SPRDPIImport) | pos <- exprCalls ++ actCalls ]
      | otherwise = []

    collectCCalls e@(AFunCall { ae_isC = True }) = [e]
    collectCCalls _                              = []

    ifcActions (AIAction { aif_body = rs })      = concatMap arule_actions rs
    ifcActions (AIActionValue { aif_body = rs }) = concatMap arule_actions rs
    ifcActions _                                 = []

    symCActionId (AFCall { aact_objid = fid, afcall_isC = True, aact_args = args })
        | any (isSymType . aType) (drop 1 args) = Just fid
    symCActionId (ATaskAction { aact_objid = fid, ataskact_isC = True,
                                aact_args = args, ataskact_value_type = vty })
        | isSymType vty || any (isSymType . aType) (drop 1 args) = Just fid
    symCActionId _ = Nothing

    bitBlastErrs = [ (modPos, SPRBitBlast)       | PPbitBlast `elem` pps ]
    synthErrs    = [ (modPos, SPRSynthesizePass) | synthesize flags ]

    -- Deduplicate identical (position, reason) pairs and sort deterministically.
    posKey p = (getFString (pos_file p), pos_line p, pos_column p)
    dedupAndSort items =
        let sorted = L.sortBy (\a b -> compare (posKey (fst a), snd a) (posKey (fst b), snd b)) items
            go _    [] = []
            go seen (item@(pos, rsn):rest)
              | S.member key seen = go seen rest
              | otherwise         = sizePolyUnsupported pos rsn ps : go (S.insert key seen) rest
              where key = (posKey pos, rsn)
        in  go S.empty sorted
