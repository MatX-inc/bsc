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

/-- Follow bodies in the extension, including private helpers and
definitions carrying correctness proofs. Imports and declaration types
alone do not count as a use. -/
private partial def usesTheorem (env : Environment) (target name : Name) :
    StateM NameSet Bool := do
  if (← get).contains name then return false
  modify (·.insert name)
  let some info := env.checked.get.find? name | return false
  let some body := info.value? true | return false
  for dep in body.getUsedConstants do
    if dep == target then return true
    let user := privateToUserName dep
    if Name.isPrefixOf `Multicycle user || Name.isPrefixOf `Schedcheck.Multicycle user then
      if ← usesTheorem env target dep then return true
  return false

elab "#audit_uses " claim:ident " => " target:ident : command => do
  let env ← getEnv
  for name in [claim.getId, target.getId] do
    let some (.thmInfo _) := env.find? name | throwError "{name} is not a theorem"
  let (found, _) := (usesTheorem env target.getId claim.getId).run {}
  unless found do
    throwError "{claim.getId} does not depend on {target.getId}"
  logInfo m!"Audited dependency {claim.getId} => {target.getId}"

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
