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
import Error (EMsg, WMsg, ErrMsg(..))
import Flags (Flags, backend, useDPI, synthesize)
import Id (Id, getIdBaseString)
import Position (Position, getPosition)
import Pragma (PProp(..))

-- Enumerates every compiler construct or mode that is currently unsupported
-- on modules with synthesized numeric size parameters.
data SizePolyReason
    = SPRDynIndexSymWidth
    | SPRForeignVerilogFn
    | SPRDPIImport
    | SPRBitBlast
    | SPRSynthesizePass
    | SPRBluesimTop
    | SPRDumpLambdaCalc
    | SPRDumpSAL
    deriving (Eq, Ord, Show, Enum, Bounded)

sizePolyReasonText :: SizePolyReason -> (String, String)
sizePolyReasonText SPRDynIndexSymWidth =
    ( "Dynamic array indexing with a symbolic index width"
    , "Convert the index to a fixed-width type (for example Bit#(TLog#(n)) when the Vector length is fixed), or remove the synthesize attribute so the module is specialized per call site." )
sizePolyReasonText SPRForeignVerilogFn =
    ( "Classic `foreign' Verilog function applied at a symbolic bit width"
    , "Use a fixed-width foreign Verilog function, import the module via `import \"BVI\"', or remove the synthesize attribute so the module is specialized per call site." )
sizePolyReasonText SPRDPIImport =
    ( "Polymorphic `import \"BDPI\"' function called at a symbolic width with `-use-dpi'"
    , "Omit `-use-dpi' (VPI supports arbitrary widths at run time), call a fixed-width BDPI import, or remove the synthesize attribute so the module is specialized per call site." )
sizePolyReasonText SPRBitBlast =
    ( "The `bit_blast' attribute on a module"
    , "Remove `bit_blast', or remove the synthesize attribute so the module is specialized to concrete port widths." )
sizePolyReasonText SPRSynthesizePass =
    ( "The `-synthesize' backend pass on a module"
    , "Omit `-synthesize', or remove the synthesize attribute so the module is specialized to concrete widths." )
sizePolyReasonText SPRBluesimTop =
    ( "Linking a size-parameterized module directly as the Bluesim top-level module"
    , "Instantiate the module at concrete numeric type arguments inside a non-parameterized wrapper module and link that wrapper as the Bluesim top level." )
sizePolyReasonText SPRDumpLambdaCalc =
    ( "`-ddumpLambdaCalculus'"
    , "" )
sizePolyReasonText SPRDumpSAL =
    ( "`-ddumpSAL'"
    , "" )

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
chkSizeParamSupport :: Flags -> [PProp] -> APackage -> ([EMsg], [WMsg])
chkSizeParamSupport flags pps apkg
    | null ps   = ([], [])
    | otherwise = (dedupByPos (dpiErrs ++ bitBlastErrs ++ synthErrs), [])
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
          in  [ sizePolyUnsupported pos SPRDPIImport ps
              | pos <- exprCalls ++ actCalls ]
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

    bitBlastErrs =
        [ sizePolyUnsupported modPos SPRBitBlast ps
        | PPbitBlast `elem` pps ]

    synthErrs =
        [ sizePolyUnsupported modPos SPRSynthesizePass ps
        | synthesize flags ]

    -- Deduplicate identical (position, reason) errors and sort deterministically.
    dedupByPos msgs =
        let go _    [] = []
            go seen (m@(pos, _):rest)
              | S.member pos seen = go seen rest
              | otherwise         = m : go (S.insert pos seen) rest
        in  go S.empty (L.sortBy (\a b -> compare (fst a) (fst b)) msgs)
