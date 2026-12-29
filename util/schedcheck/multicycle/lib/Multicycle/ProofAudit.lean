import Lean
import Lean.Util.CollectAxioms

open Lean Elab Command

/-- Check the transitive axioms of every theorem exposed under the library namespace. -/
elab "#audit_multicycle" : command => do
  let env ← getEnv
  let mut count : Nat := 0
  let permitted := [`propext,`Classical.choice,`Quot.sound]
  for (name, info) in env.constants.toList do
    if Name.isPrefixOf `Multicycle name then
      if let .thmInfo _ := info then
        let axioms ← collectAxioms name
        for ax in axioms do
          unless permitted.contains ax do
            throwError "{name} depends on unapproved axiom {ax}"
        count := count + 1
  if count == 0 then throwError "No Multicycle theorems found"
  logInfo m!"Audited {count} theorem declarations under Multicycle"
