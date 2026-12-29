import MethodBridge

/-! The clocks on a use have distinct meanings. Publication is an
    observation cut, latency is the response channel delay, and II is
    a guarantee on a single-method stream, including any bubbles. -/

open Multicycle.Annotations Multicycle.ProtectedCut Multicycle.ValueFlow
open Multicycle.ValueFlow.Composition

namespace Schedcheck.Multicycle.MethodBody

variable {M K V : Type}

def Only (xs : Delay.Stream M) (m : M) : Prop :=
  ∀ i, (xs i).isSome = true → xs i = some m

def Spaced (xs : Delay.Stream M) (d : Nat) : Prop :=
  ∀ i j, i < j → (xs i).isSome = true → (xs j).isSome = true → i + d ≤ j

def Service (g : Gate M) (m : M) (d : Nat) : Prop :=
  0 < d ∧ ∀ xs, Only xs m → Spaced xs d → grant g xs = xs

/-- Offer the method at clocks zero and d, with no other traffic. -/
def twoOffers (m : M) (d : Nat) : Delay.Stream M :=
  fun t => if t = 0 ∨ t = d then some m else none

theorem twoOffers_workload (m : M) (d : Nat) :
    Only (twoOffers m d) m ∧ Spaced (twoOffers m d) d := by
  constructor
  · intro t; unfold twoOffers; split <;> simp
  · intro i j lt a e
    simp [twoOffers] at a e
    omega

namespace Contract

variable (c : Contract M K) [DecidableEq K] [DecidableEq M] {g : Gate M}
  (b : c.Bodies V) (arg : Nat → V) (due : c.Due) (found : c.gate = some g)

/-- Give a candidate scheduler the entire input stream. Even an offline
    scheduler must obey every prefix and pass the promised workload. -/
def CanServe (m : M) (d : Nat) : Prop :=
  0 < d ∧ ∃ schedule : Delay.Stream M → Delay.Stream M,
    (∀ xs n, RowGate.passes c.rows (fun _ => false) c.idle (schedule xs) n = true) ∧
    ∀ xs, Only xs m → Spaced xs d → schedule xs = xs

/-- A single failed row check disproves service independently of any
    other clock pins or choice of controller. -/
theorem refute_pair (m : M) (d : Nat)
    (bad : RowGate.passes c.rows (fun _ => false) c.idle (twoOffers m d) (d+1) = false) :
    ¬ c.CanServe m d := by
  rintro ⟨_,schedule,legal,serve⟩
  obtain ⟨only,spaced⟩ := twoOffers_workload m d
  have ok := legal (twoOffers m d) (d+1)
  rw [serve _ only spaced, bad] at ok
  contradiction

include b arg due found in
theorem grants_iff (m : M) (xs : Delay.Stream M) (only : Only xs m) :
    grant g xs = xs ↔ Spaced xs (c.pattern.minII m) := by
  rw [(c.selected xs found).2.2]
  have per (n : Nat) :
      RowGate.passes c.rows (fun _ => false) c.idle xs n = true ↔
        ∀ i j, (c.sample xs n).live i = true → (c.sample xs n).live j = true →
          Before i j (List.range n) → i + c.pattern.minII m ≤ j := by
    have covered : ∀ i, (c.sample xs n).live i = true → i ∈ List.range n := by
      exact fun _ h => List.mem_range.mpr (of_decide_eq_true (Bool.and_eq_true_iff.mp h).1)
    have same : ∀ i, (c.sample xs n).live i = true → (c.sample xs n).method i = m := by
      intro i hi
      change (xs i).getD c.idle = m
      rw [only i (Bool.and_eq_true_iff.mp hi).2]; rfl
    have inc : ∀ i j, (c.sample xs n).live i = true → (c.sample xs n).live j = true →
        Before i j (List.range n) → i < j :=
      fun _ _ _ _ ij => pairwise_at _ List.pairwise_lt_range ij
    have ok := c.pattern.check_minII_iff (ids := List.range n) m c.full
      (Horizon.Pattern.bounded_depth c.full) (c.describes b arg xs n due)
      List.nodup_range covered same inc
    exact ok
  constructor
  · intro ok i j lt a d
    have hi := Nat.lt_succ_of_lt lt
    have ij : Before i j (List.range (j+1)) :=
      (before_total (Nat.ne_of_lt lt) (List.mem_range.mpr hi)
        (List.mem_range.mpr (Nat.lt_succ_self j))).resolve_right
        (fun rev => Nat.lt_asymm lt (pairwise_at _ List.pairwise_lt_range rev))
    have order := (per _).mp (ok (j+1)) i j
      (Bool.and_eq_true_iff.mpr ⟨decide_eq_true hi, a⟩)
      (Bool.and_eq_true_iff.mpr ⟨decide_eq_true (Nat.lt_succ_self j), d⟩) ij
    omega
  · intro spaced n
    apply (per n).mpr
    intro i j a d ij
    have order := spaced i j (pairwise_at _ List.pairwise_lt_range ij)
      (Bool.and_eq_true_iff.mp a).2 (Bool.and_eq_true_iff.mp d).2
    omega

include b arg due found in
theorem service_iff (m : M) (d : Nat) :
    Service g m d ↔ c.pattern.minII m ≤ d := by
  constructor
  · rintro ⟨pos,all⟩
    obtain ⟨only,spaced⟩ := twoOffers_workload m d
    have order := (c.grants_iff b arg due found m _ only).mp (all _ only spaced)
      0 d pos (by simp [twoOffers]) (by simp [twoOffers])
    simpa using order
  · intro ok
    refine ⟨Nat.lt_of_lt_of_le (c.pattern.minII_pos m) ok, fun xs only spaced =>
      (c.grants_iff b arg due found m xs only).mpr ?_⟩
    exact fun i j lt a d' => Nat.le_trans (Nat.add_le_add_left ok i) (spaced i j lt a d')

include b arg due found in
/-- On isolated traffic the inferred gate achieves every interval
    attainable by any scheduler that respects the generated rows. -/
theorem canServe_iff (m : M) (d : Nat) : c.CanServe m d ↔ c.pattern.minII m ≤ d := by
  rw [← c.service_iff b arg due found]
  constructor
  · rintro ⟨pos,schedule,legal,serve⟩
    refine ⟨pos,fun xs only spaced => (c.selected xs found).2.2.mpr ?_⟩
    have ok := legal xs
    rwa [serve xs only spaced] at ok
  · rintro ⟨pos,serve⟩
    exact ⟨pos,grant g,fun xs => (c.selected xs found).2.1,serve⟩

end Contract
end Schedcheck.Multicycle.MethodBody
