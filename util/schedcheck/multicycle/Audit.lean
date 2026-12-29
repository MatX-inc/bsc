import Lean
import Lean.Util.CollectAxioms

open Lean Elab Command

/-- Check the transitive axioms of each proof, including imported proofs. -/
private def checkProof (name : Name) : CommandElabM Unit := do
  for ax in ← collectAxioms name do
    unless [`propext,`Classical.choice,`Quot.sound].contains ax do
      throwError "{name} depends on unapproved axiom {ax}"

elab "#audit_schedcheck_extension" : command => do
  let env ← getEnv
  let mut count : Nat := 0
  for (name, ci) in env.constants.toList do
    if Name.isPrefixOf `Schedcheck.Multicycle name then
      if let .thmInfo _ := ci then
        checkProof name
        count := count + 1
  if count == 0 then throwError "No schedcheck extension theorems"
  logInfo m!"Audited {count} declarations under Schedcheck.Multicycle"

elab "#audit_claim " claim:ident : command => do
  let name := claim.getId
  let some (.thmInfo _) := (← getEnv).find? name
    | throwError "{name} is not a theorem"
  checkProof name
  logInfo m!"Audited claim {name}"

/-- A client cannot substitute a similarly named imported theorem. -/
elab "#audit_client " claim:ident " in " source:ident : command => do
  let env ← getEnv
  let name := claim.getId
  let some (.thmInfo _) := env.find? name
    | throwError "{name} is not a theorem"
  let some idx := env.getModuleIdxFor? name
    | throwError "No defining module for {name}"
  unless env.header.moduleNames[idx.toNat]! == source.getId do
    throwError "{name} is not defined by {source.getId}"
  checkProof name
  logInfo m!"Audited client theorem {name}"
