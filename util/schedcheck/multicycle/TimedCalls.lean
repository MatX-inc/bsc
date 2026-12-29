import PhaseRealization

/-!
Check a finite prefix of a selected schedule against a child interface.
The client uses public method/phase rows. The proof relates its verdict to
the actual calls at every tick, preserving each caller's grouping.
-/

open Multicycle.SparseSchedule

namespace Schedcheck.Multicycle

variable {M A V : Type} {span : Nat} {X : Modular.Iface}

/-- The supplier retains the body. Completeness prevents a missing method
or phase from silently inheriting conflict freedom. -/
structure PhaseSchedule (X : Modular.Iface) (M A V : Type) (span : Nat) where
  body : M → List (TimedSite X.M A V span)
  methods : List X.M
  mandatory : ∀ m, X.ann.alwaysEn m = true → m ∈ methods
  keys : List (M × Fin span)
  full : ∀ k, k ∈ keys

abbrev Launches (M A : Type) := List (List (Launch M A))

/-- Only the clocks in [0, horizon) are claimed, including idle clocks.
One group per owner is preserved, even when a group contributes no calls. -/
def checkTimedCalls [DecidableEq M] (rows : Rows (M × Fin span) A)
    (owners : Launches M A) (horizon : Nat) : Bool :=
  (List.range horizon).all fun t =>
    rows.check (owners.map (fun group => group.filterMap (presented span t)))

namespace PhaseSchedule

variable (s : PhaseSchedule X M A V span)

def groupsAt (owners : Launches M A) (clock : Nat) : List (List (X.M × V)) :=
  owners.map (fun owner => owner.flatMap (actual clock s.body))

def rows [DecidableEq M] [DecidableEq V] : Rows (M × Fin span) A :=
  ((fromNative (V := V) X.ann s.methods).lift (phaseBody s.body)).export s.keys

theorem check_exact [DecidableEq M] [DecidableEq V] (owners : Launches M A) (horizon : Nat) :
    checkTimedCalls s.rows owners horizon = true ↔
      ∀ t < horizon, Modular.Legal X.ann (s.groupsAt owners t) := by
  simp only [checkTimedCalls, List.all_eq_true, List.mem_range]
  exact forall_congr' fun t => forall_congr' fun _ =>
    phased_native_exact X.ann s.methods s.mandatory span s.body s.keys s.full owners t

/-- Evidence from the physical run. Adjacent clocks share a state and
the outputs used for readiness are the same outputs as the hardware step.
Call legality is derived separately from the exported rows. -/
structure Run (s : PhaseSchedule X M A V span) (child : Modular.ModuleU V X)
    (owners : Launches M A) (horizon : Nat) where
  state : Fin (horizon + 1) → child.S
  wires : Fin horizon → Modular.Wires X.M V
  outputs : Fin horizon → Modular.Outs X.M V
  signals : Fin horizon → child.Sig
  clean : ∀ t : Fin horizon, child.clean (state t.castSucc) = state t.castSucc
  drives : ∀ t, Modular.Drives X.ann (wires t) (s.groupsAt owners t.val)
  step : ∀ t, child.hw (state t.castSucc) (wires t) (outputs t) (state t.succ) (signals t)
  ok : ∀ t, child.ok (signals t)
  ready : ∀ t : Fin horizon, ∀ c ∈ (s.groupsAt owners t.val).flatten,
    X.ann.alwaysRdy c.1 = false → (outputs t).rdy c.1 = true

/-- Each tick may have its own serial order. It must work for every
assignment of skipped values on that tick and reproduce the child logs.
This is a per-clock result. Publication of the enclosing owner is a
separate obligation. -/
theorem built_serial [DecidableEq M] [DecidableEq V] {child : Modular.ModuleU V X}
    (built : Modular.Built X child) {owners : Launches M A} {horizon : Nat}
    (run : s.Run child owners horizon) (checked : checkTimedCalls s.rows owners horizon = true) :
    ∃ order : Fin horizon → List (List (X.M × V) ⊕ child.R),
      ∀ t, Modular.groups (order t) = s.groupsAt owners t.val ∧
        ∀ omitted : child.U, ∃ final : child.S,
          Modular.Exec (child.at omitted) (run.outputs t) (run.state t.castSucc) (order t) final ∧
          run.state t.succ = child.clean final ∧
          ∀ log, child.trc (run.signals t) log = child.log final log := by
  have one := fun t : Fin horizon => built.realizes _ _ _ _ _ _ (run.clean t)
    ((s.check_exact owners horizon).mp checked t.val t.isLt)
    (run.drives t) (run.step t) (run.ok t) (run.ready t)
  exact ⟨fun t => Classical.choose (one t), fun t => Classical.choose_spec (one t)⟩

end PhaseSchedule
end Schedcheck.Multicycle
