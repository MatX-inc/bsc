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
    = SPRDynIndexSymWidth
    | SPRDynIndexSymLen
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
        bitEx    = if isClassic() then "Bit k" else "Bit#(k)"
    in  case reason of
          SPRDynIndexSymWidth ->
              ( "Dynamic array indexing with a symbolic index width"
              , "Convert the index to a fixed-width type (for example a concrete " ++ bitEx ++
                " when the Vector length is fixed), or remove " ++ attrWord ++
                " so the module is specialized per call site." )
          SPRDynIndexSymLen ->
              ( "Dynamic indexing into a Vector whose length depends on a synthesized size parameter"
              , "A Vector of symbolic length can be stored and passed whole, or remove " ++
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
