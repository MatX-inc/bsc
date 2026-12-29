import Boundary
import Refinement

/-!
Re-export a component under a requested public traffic contract.
The selected timing, specification and realization remain unchanged.
A new controller uses the new gate, so behavior on offers outside the
advertised language can differ. A failure means that the supplied
support contract cannot justify this export. It need not imply that a
stronger supplier proof or another realization is impossible.
-/
namespace Multicycle.ValueFlow.Composition
open Delay
variable {A B S : Type} {f : Spec A B S}

/-- Also usable when inclusion is proved symbolically without enumeration. -/
def Certified.restrictGate (c : Certified f) (advertised : Gate A)
    (included : ∀ xs, Legal advertised xs → Legal c.ann.gate xs) : Certified f where
  ann := ⟨advertised, c.ann.time⟩
  hw := c.hw
  valid := c.valid
  safe xs ok := c.safe xs (included xs ok)
  correct xs ok := c.correct xs (included xs ok)

variable (c : Certified f) (advertised : Gate A) (values : List A)
         (complete : ∀ x, x ∈ values)

/-- One search yields either a concrete violating offer stream or a
    reusable component. Enumeration completeness is proof information. -/
def reexport (complete : ∀ x, x ∈ values) :
    Except (Refinement.Witness A) (Certified f) :=
  match found : Refinement.counterexample advertised c.ann.gate values with
  | some w => .error w
  | none => .ok (c.restrictGate advertised
      ((Refinement.check_iff advertised c.ann.gate values complete).mp
        (by rw [Refinement.check, found]; rfl)))

theorem reexport_iff :
    (∃ d, reexport c advertised values complete = .ok d) ↔
      ∀ xs, Legal advertised xs → Legal c.ann.gate xs := by
  rw [← Refinement.check_iff advertised c.ann.gate values complete]
  unfold reexport
  split <;> rename_i h <;> simp [Refinement.check, h]

theorem reexport_ok (d : Certified f) (ok : reexport c advertised values complete = .ok d) :
    d.ann = ⟨advertised, c.ann.time⟩ ∧ d.hw = c.hw := by
  unfold reexport at ok
  split at ok
  · contradiction
  · cases ok
    exact ⟨rfl, rfl⟩

theorem reexport_error (w : Refinement.Witness A)
    (err : reexport c advertised values complete = .error w) :
    Legal advertised w.stream ∧ ¬ Legal c.ann.gate w.stream := by
  unfold reexport at err
  split at err
  · rename_i v hit
    cases err
    exact Refinement.witness_sound _ _ _ _ hit
  · contradiction

/-- A successful export preserves every promised offer, all constituent
    obligations, and the complete trace of the original implementation. -/
theorem reexport_preserves (d : Certified f)
    (ok : reexport c advertised values complete = .ok d)
    (xs : Stream A) (legal : Legal advertised xs) :
    grant d.ann.gate xs = xs ∧ c.hw.obligations xs ∧
    (controller d).run xs = trace c.ann.time xs (f.run xs) ∧
    (controller d).run xs = (controller c).run xs := by
  have allowed := (reexport_iff c advertised values complete).mp ⟨d, ok⟩ xs legal
  have ann := (reexport_ok c advertised values complete d ok).1
  have accepted : Legal d.ann.gate xs := by rw [ann]; exact legal
  refine ⟨grant_identity _ xs accepted, c.safe xs allowed, ?_, ?_⟩
  · rw [preserves d xs accepted, ann]
  · rw [preserves d xs accepted, preserves c xs allowed, ann]

/-- The installed support controller really refuses an offer on this
    trace. This conclusion uses the controller's exact fixed-point law. -/
theorem reexport_refusal (w : Refinement.Witness A)
    (err : reexport c advertised values complete = .error w) :
    ∃ t x, w.stream t = some x ∧ ((controller c).run w.stream t).accepted = false := by
  have bad := (reexport_error c advertised values complete w err).2
  rw [(execute c w.stream).2.2]
  apply Classical.byContradiction
  intro no
  apply bad
  apply (grant_fixed_iff _ _).mp
  funext t
  cases hit : grant c.ann.gate w.stream t with
  | some x => exact (grant_fidelity _ _ _ _ hit).symm
  | none =>
    cases offered : w.stream t with
    | none => rfl
    | some x =>
      exact False.elim (no ⟨t, x, offered, by simp [trace, hit]⟩)

namespace ExportExample

/-- A two-cycle value path with a supplier that forbids adjacent grants.
    Both candidate annotations use the very same timing. -/
def echo : Spec Unit Unit Unit := ⟨(), fun s x => (x,s)⟩

def base := registers echo ⟨2,2⟩ 0 (by decide) (by unfold Timing.Valid; decide)

def spaced : Gate Unit := ⟨fun _ => true, 1, fun _ _ _ => true⟩

def protectedBody := base.restrictGate spaced (fun xs _ => free_legal xs)

def supplier : Certified echo where
  ann := protectedBody.ann
  hw := ⟨controller protectedBody, Legal spaced⟩
  valid := protectedBody.valid
  safe _ ok := ok
  correct xs ok := preserves protectedBody xs ok

def adjacent : Refinement.Witness Unit := .pair () () 1 (by decide)

theorem timing_alone_fails :
    supplier.ann.time = base.ann.time ∧
    reexport supplier Gate.free [()] (by simp) = .error adjacent ∧
    (supplier.hw.machine.run adjacent.stream 0).accepted = true ∧
    (supplier.hw.machine.run adjacent.stream 1).accepted = false := by
  refine ⟨rfl, rfl, ?_⟩
  change ((controller protectedBody).run adjacent.stream 0).accepted = true ∧
    ((controller protectedBody).run adjacent.stream 1).accepted = false
  rw [(execute protectedBody adjacent.stream).2.2]
  exact ⟨rfl, rfl⟩

end ExportExample
end Multicycle.ValueFlow.Composition
#audit_multicycle
