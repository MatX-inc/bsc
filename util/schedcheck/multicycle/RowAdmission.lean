import SchedcheckMulticycle
import Contract_Pipe

/-! A causal admission policy for the public Pipe rows. Each clock
offers at most one method, with one owner per clock and chronological
owner order. The policy never queues a refused offer. This file deals
only with admission, independently of payloads and the data path. -/

open Multicycle.ValueFlow Multicycle.ValueFlow.Composition Multicycle.Annotations
namespace Schedcheck.Multicycle.RowAdmission
open Contract_Pipe (Method)

private def solve := RowGate.infer Contract_Pipe.contract.rows (fun _ => false)

def gate : Gate Method := solve.get (by decide)

abbrev passes := RowGate.passes Contract_Pipe.contract.rows (fun _ => false) .m_step

theorem inferred : RowGate.infer Contract_Pipe.contract.rows (fun _ => false) = some gate ∧
    gate.depth = 4 := by
  exact ⟨(Option.some_get _).symm, rfl⟩

theorem legal_iff (xs : Delay.Stream Method) :
    Legal gate xs ↔ ∀ len, passes xs len = true :=
  (RowGate.infer_sound Contract_Pipe.contract.rows (fun _ => false) .m_step (g := gate) inferred.1).1 xs

/-- The pair step@0, clear@4 requires the fourth history slot, even
though each method by itself is always allowed. -/
theorem depth_minimal (other : Gate Method)
    (exactRows : ∀ xs, Legal other xs ↔ ∀ len, passes xs len = true) :
    4 ≤ other.depth := by
  rw [← inferred.2]
  exact (RowGate.infer_sound Contract_Pipe.contract.rows (fun _ => false) .m_step
    (g := gate) inferred.1).2 other exactRows

private theorem block (d : Nat) (a b : Method) (pos : 0 < d) (recent : d ≤ gate.depth) :
    gate.block d a b = decide (a = .m_step ∧ b = .m_clear) := by
  rw [inferred.2] at recent
  have casesAge : d = 1 ∨ d = 2 ∨ d = 3 ∨ d = 4 := by omega
  rcases casesAge with rfl | rfl | rfl | rfl <;> cases a <;> cases b <;> decide

def policy := Circuit.selector gate

theorem grants (xs : Delay.Stream Method) :
    let ys := policy.run xs
    (∀ n, passes ys n = true) ∧
    (ys = xs ↔ ∀ n, passes xs n = true) ∧
    (∀ t, ys t = some .m_step ↔ xs t = some .m_step) ∧
    ∀ t, ys t = some .m_clear ↔ xs t = some .m_clear ∧
      ∀ i, i < t → ys i = some .m_step → i + 5 ≤ t := by
  rw [policy, Circuit.run_selector]
  refine ⟨(legal_iff _).mp (grant_legal _ _), (grant_fixed_iff _ _).trans (legal_iff _), ?_, ?_⟩
  · intro t
    rw [grant_iff]
    refine ⟨And.left, fun offered => ⟨offered, rfl, ?_⟩⟩
    intro i a lt _ recent
    rw [block _ _ _ (by omega) recent]
    simp
  · intro t; rw [grant_iff]
    constructor
    · rintro ⟨offered, _, allowed⟩
      refine ⟨offered, fun i lt step => ?_⟩
      apply Classical.byContradiction
      intro h
      have recent : t-i ≤ gate.depth := by rw [inferred.2]; omega
      have bad := allowed i _ lt step recent
      rw [block _ _ _ (by omega) recent] at bad
      contradiction
    · rintro ⟨offered, safe⟩
      refine ⟨offered, rfl, ?_⟩
      intro i a lt got recent
      rw [block _ _ _ (by omega) recent]
      rw [inferred.2] at recent
      cases a
      · have := safe i lt got; omega
      · rfl

end Schedcheck.Multicycle.RowAdmission
