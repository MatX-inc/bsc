import MethodTable

/-! Totality of ready inference. A direct implementation may remember
    the whole event horizon. The gate compiled from the row table is
    exact and needs no more history than that witness. -/

open Multicycle.Annotations Multicycle.ProtectedCut Multicycle.ValueFlow
open Multicycle.ValueFlow.Composition

namespace Schedcheck.Multicycle.MethodBody.Contract

variable {M K V : Type} (c : Contract M K) [DecidableEq K] [DecidableEq M]
  (b : c.Bodies V) (arg : Nat → V) (onTime : c.Due)

def horizonGate : Gate M where
  accept _ := true
  depth := c.pattern.depth c.names
  block d x y := !c.pattern.test x y (Horizon.bin (c.pattern.depth c.names) d) .forward

include b arg onTime in
private theorem pair (xs : Delay.Stream M) (n i j : Nat) (x y : M)
    (lt : i < j) (last : j < n) (a : xs i = some x) (d : xs j = some y) :
    (¬ Forbids (c.sample xs n) c.rows i j .forward) ↔
      c.horizonGate.block (j-i) x y = false := by
  have li : (c.sample xs n).live i = true := by
    simp [sample, RowGate.sample, Nat.lt_trans lt last, a]
  have lj : (c.sample xs n).live j = true := by
    simp [sample, RowGate.sample, last, d]
  have real := c.describes b arg xs n onTime
  have bound := Horizon.Pattern.bounded_depth (f := c.pattern) c.full
  have exactRows := Horizon.Pattern.generate_exact c.full bound real li lj (Nat.ne_of_lt lt) .forward
  have test := Horizon.Pattern.horizon bound real li lj (Nat.ne_of_lt lt) .forward
  rw [Horizon.Pattern.mask_permits] at test
  classical
  refine (not_congr exactRows).trans ?_
  rw [Decidable.not_not, ← test]
  change c.pattern.test ((xs i).getD c.idle) ((xs j).getD c.idle)
    (Horizon.bin (c.pattern.depth c.names) ((j : Int) - i)) .forward = true ↔ _
  simp [horizonGate, a, d, Int.ofNat_sub (Nat.le_of_lt lt)]

include b arg onTime in
theorem horizon_exact : RowGate.Exact c.rows (fun _ => false) c.idle c.horizonGate := by
  intro xs
  have per (n : Nat) :
      RowGate.passes c.rows (fun _ => false) c.idle xs n = true ↔
      ∀ i j x y, i < j → j < n → xs i = some x → xs j = some y →
        c.horizonGate.block (j-i) x y = false := by
    have covered : ∀ i, (c.sample xs n).live i = true → i ∈ List.range n :=
      fun _ h => List.mem_range.mpr (of_decide_eq_true (Bool.and_eq_true_iff.mp h).1)
    refine (Horizon.Pattern.check_forward List.nodup_range covered c.rows).trans ?_
    constructor
    · intro allow i j x y lt last a d
      have ij := (before_total (Nat.ne_of_lt lt) (List.mem_range.mpr (Nat.lt_trans lt last))
        (List.mem_range.mpr last)).resolve_right
          (fun rev => Nat.lt_asymm lt (pairwise_at _ List.pairwise_lt_range rev))
      apply (c.pair b arg onTime xs n i j x y lt last a d).mp
      exact allow i j (by simp [sample,RowGate.sample,Nat.lt_trans lt last,a])
        (by simp [sample,RowGate.sample,last,d]) ij
    · intro ok i j li lj ij
      obtain ⟨x,a⟩ := Option.isSome_iff_exists.mp (Bool.and_eq_true_iff.mp li).2
      obtain ⟨y,d⟩ := Option.isSome_iff_exists.mp (Bool.and_eq_true_iff.mp lj).2
      have lt := pairwise_at _ List.pairwise_lt_range ij
      have last := List.mem_range.mp (covered j lj)
      exact (c.pair b arg onTime xs n i j x y lt last a d).mpr (ok i j x y lt last a d)
  constructor
  · intro legal n
    apply (per n).mpr
    intro i j x y lt _ a d
    by_cases recent : j-i ≤ c.horizonGate.depth
    · exact legal.2 i j x y lt a d recent
    change ¬ j-i ≤ c.pattern.depth c.names at recent
    have far : Horizon.bin (c.pattern.depth c.names) (j-i : Nat) = .late := by
      unfold Horizon.bin
      split
      · omega
      · split
        · rfl
        · omega
    simp [horizonGate,far,Horizon.Pattern.test,Horizon.Pattern.permits,
      Horizon.Pattern.permitsWith,Horizon.Pattern.cutOrder,Horizon.Bin.flip,Horizon.leAt]
  · intro pass
    exact ⟨fun _ _ _ => rfl, fun i j x y lt a d _ =>
      (per _).mp (pass (j+1)) i j x y lt (Nat.lt_succ_self j) a d⟩

/-- Default and pinned uses both obtain a gate. The inferred depth is
    minimal among exact implementations of this history interface. -/
theorem infer (ok : c.accepts = true) :
    ∃ g, c.gate = some g ∧ g.depth ≤ c.pattern.depth c.names ∧ c.Verified b arg g := by
  have full := c.horizon_exact b arg (c.due ok)
  have finite := (RowGate.infer_iff c.rows (fun _ => false) c.idle).mpr ⟨_,full⟩
  obtain ⟨g,found⟩ := Option.isSome_iff_exists.mp finite
  have least := (RowGate.infer_sound c.rows (fun _ => false) c.idle found).2
  exact ⟨g,found,least _ full,c.verify b arg ok found⟩

/-- No failure of the clock tests can be repaired by a different
    implementation of the same inferred controller. A different
    supplier or placement may change the answer. -/
theorem verified_iff : (∃ g, c.gate = some g ∧ c.Verified b arg g) ↔ c.accepts = true := by
  constructor
  · rintro ⟨_,_,valid⟩
    exact c.accepts_iff.mpr valid.meets
  · intro ok
    obtain ⟨g,found,_,valid⟩ := c.infer b arg ok
    exact ⟨g,found,valid⟩

theorem no_implementation (m : M) {reason : Refusal} (why : c.failure m = some reason) :
    ¬ ∃ g, c.gate = some g ∧ c.Verified b arg g := by
  intro existsGate
  exact c.refused why (c.accepts_iff.mp ((c.verified_iff b arg).mp existsGate) m)

omit [DecidableEq M] in
/-- In this two-stage adapter, every positive II refusal has a
    register witness. Issue precedes writeback in a shared clock. -/
theorem short_iff (m : M) (d : Nat) (pos : 0 < d) :
    d < c.pattern.minII m ↔ d ≤ (c.timing m).writeback ∧
      ∃ k, k ∈ (c.access m).writes ∧ k ∈ (c.access m).reads := by
  have conflict : c.pattern.interferes m .writeback m .issue = true ↔
      ∃ k, k ∈ (c.access m).writes ∧ k ∈ (c.access m).reads := by
    simp [pattern, shared, Horizon.Access.conflicts, Horizon.Access.hits, List.any_eq_true]
  constructor
  · intro short
    apply Classical.byContradiction
    intro missing
    apply Nat.not_le_of_gt short
    refine (c.pattern.minII_le m d).mpr ⟨pos,?_⟩
    intro a _ b _ hit
    cases a <;> cases b
    · simp [pattern, atStage, Horizon.Offset.separation]; omega
    · simp [pattern, atStage, Horizon.Offset.separation]
    · have bound : (c.timing m).writeback < d :=
        Nat.lt_of_not_ge fun le => missing ⟨le,conflict.mp hit⟩
      simp [pattern, atStage, Horizon.Offset.separation]; omega
    · simp [pattern, atStage, Horizon.Offset.separation]; omega
  · rintro ⟨le,witness⟩
    apply Nat.lt_of_not_ge
    intro ok
    have sep := ((c.pattern.minII_le m d).mp ok).2 .writeback (by simp [pattern])
      .issue (by simp [pattern]) (conflict.mpr witness)
    simp [pattern, atStage, Horizon.Offset.separation] at sep
    omega

end Schedcheck.Multicycle.MethodBody.Contract
