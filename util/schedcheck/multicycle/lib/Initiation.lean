import HorizonRows

/-! Minimum initiation interval for successive, separately owned calls
of one method in acceptance order. Each interfering pair gives a lower
bound on their spacing. Publication moves by the same amount on both
calls, so it adds no constraint. -/

namespace Multicycle.Annotations.Horizon

/-- Clocks needed to put `a` strictly before the next call's `b`.
Sharing a clock is possible only in increasing phase order. -/
def Offset.separation (a b : Offset) : Nat :=
  a.cycle + (if a.phase < b.phase then 0 else 1) - b.cycle

theorem Offset.separation_iff (a b : Offset) (d : Nat) :
    a.separation b ≤ d ↔ (!leAt b a (Bin.lag d).flip) = true := by
  simp only [separation, Bin.flip, leAt, Bool.not_eq_true', decide_eq_false_iff_not]
  change _ ↔ ¬ (0 + (b.cycle : Int) < -↑d + a.cycle ∨
    (0 + (b.cycle : Int) = -↑d + a.cycle ∧ b.phase ≤ a.phase))
  split <;> omega

namespace Pattern
variable {M D : Type} (f : Pattern M D) (x : M)

private def greatest (xs : List D) (weight : D → Nat) : Nat :=
  xs.foldr (fun a n => max (weight a) n) 0

private theorem greatest_le (xs : List D) (weight : D → Nat) (d : Nat) :
    greatest xs weight ≤ d ↔ ∀ a ∈ xs, weight a ≤ d := by
  induction xs with
  | nil => simp [greatest]
  | cons a xs ih =>
    change max (weight a) (greatest xs weight) ≤ d ↔ _
    simp [Nat.max_le, ih]

/-- Least positive initiation interval imposed by the shared state.
Compute directly from the sites without materializing a row table. -/
def minII : Nat :=
  max 1 (greatest (f.sites x) fun a => greatest (f.sites x) fun b =>
    if f.interferes x a x b then (f.time x a).separation (f.time x b) else 0)

theorem minII_le (d : Nat) :
    f.minII x ≤ d ↔ 0 < d ∧ ∀ a ∈ f.sites x, ∀ b ∈ f.sites x,
      f.interferes x a x b = true → (f.time x a).separation (f.time x b) ≤ d := by
  simp only [minII, Nat.max_le, greatest_le]
  have bound (hit : Bool) (n : Nat) : (if hit then n else 0) ≤ d ↔ (hit = true → n ≤ d) := by
    cases hit <;> simp
  simp only [bound]
  rfl

theorem minII_pos : 0 < f.minII x := ((f.minII_le x _).mp (Nat.le_refl _)).1

/-- Exact for any positive separation, including lags beyond the
horizon. At zero, even independent calls are outside the II model. -/
theorem minII_iff (d : Nat) :
    f.minII x ≤ d ↔ 0 < d ∧ f.test x x (.lag d) .forward = true := by
  have pub : f.cutOrder x x (.lag d) .forward = true := by
    simp only [cutOrder, leAt, decide_eq_true_eq]
    change 0 + ((f.publish x).cycle : Int) < ↑d + (f.publish x).cycle ∨
      (0 + ((f.publish x).cycle : Int) = ↑d + (f.publish x).cycle ∧ _)
    rcases Nat.eq_zero_or_pos d with rfl | pos
    · exact Or.inr ⟨rfl,Int.le_refl _⟩
    · left; omega
  have ok (hit p : Bool) : (if hit then p else true) = true ↔ (hit = true → p = true) := by
    cases hit <;> simp
  simp only [minII_le, Offset.separation_iff, test, List.all_eq_true, ok,
    permits, permitsWith, pub, Bool.and_true]

theorem minII_bound {L : Nat} (bound : f.Bounded L) : f.minII x ≤ L + 1 := by
  refine (f.minII_le x _).mpr ⟨Nat.succ_pos _, ?_⟩
  intro a ha b _ _
  have := (bound x).2 a ha
  unfold Offset.separation
  split <;> omega

/-- All interfering site pairs that prevent this forward spacing.
The first site belongs to the earlier call. -/
def blockers (d : Nat) : List (D × D) :=
  (f.sites x).flatMap fun a =>
    ((f.sites x).filter fun b => f.interferes x a x b &&
      decide (d < (f.time x a).separation (f.time x b))).map (a, ·)

theorem mem_blockers (a b : D) (d : Nat) :
    (a,b) ∈ f.blockers x d ↔ a ∈ f.sites x ∧ b ∈ f.sites x ∧ f.interferes x a x b = true ∧
      d < (f.time x a).separation (f.time x b) := by
  simp [blockers]

theorem blockers_empty {d : Nat} (pos : 0 < d) :
    f.blockers x d = [] ↔ f.minII x ≤ d := by
  rw [minII_le, and_iff_right pos]
  constructor
  · intro empty a ha b hb hit
    apply Nat.le_of_not_gt
    intro short
    have mem := (f.mem_blockers x a b d).mpr ⟨ha,hb,hit,short⟩
    simp [empty] at mem
  · intro all
    apply List.eq_nil_iff_forall_not_mem.mpr
    rintro ⟨a,b⟩ mem
    obtain ⟨ha,hb,hit,short⟩ := (f.mem_blockers x a b d).mp mem
    exact Nat.not_lt_of_ge (all a ha b hb hit) short

/-- A bound above the positive floor always has a limiting pair.
These sites witness failure at every smaller positive spacing. -/
theorem critical_pair (h : 1 < f.minII x) :
    ∃ a ∈ f.sites x, ∃ b ∈ f.sites x, f.interferes x a x b = true ∧
      (f.time x a).separation (f.time x b) = f.minII x := by
  apply Classical.byContradiction
  intro absent
  have tooSmall : f.minII x ≤ f.minII x - 1 := by
    refine (f.minII_le x _).mpr ⟨by omega, ?_⟩
    intro a ha b hb hit
    have le := ((f.minII_le x _).mp (Nat.le_refl _)).2 a ha b hb hit
    have ne : (f.time x a).separation (f.time x b) ≠ f.minII x :=
      fun eq => absent ⟨a,ha,b,hb,hit,eq⟩
    exact Nat.le_sub_one_of_lt (Nat.lt_of_le_of_ne le ne)
  omega

/-- All pairs in the unbounded periodic stream, including calls
separated by multiple initiations. -/
def ForwardStream (period : Nat) : Prop :=
  0 < period ∧ ∀ i j : Nat, i < j →
    f.test x x (.lag (↑(j * period) - ↑(i * period))) .forward = true

theorem minII_stream (period : Nat) : f.minII x ≤ period ↔ f.ForwardStream x period := by
  constructor
  · intro ok
    refine ⟨((f.minII_iff x period).mp ok).1, ?_⟩
    intro i j lt
    have le := Nat.mul_le_mul_right period lt
    rw [Nat.succ_mul] at le
    have gap : f.minII x ≤ j * period - i * period := by omega
    simpa only [Int.ofNat_sub (by omega : i * period ≤ j * period)] using
      ((f.minII_iff x _).mp gap).2
  · rintro ⟨pos,all⟩
    exact (f.minII_iff x _).mpr ⟨pos,by simpa using all 0 1 (by decide)⟩

open Multicycle.ProtectedCut
variable {H G E K V : Type} [DecidableEq H] [DecidableEq M]

/-- With one owner per call, checking both orientations reduces to
the forward order on live pairs. Unused owner slots may be present. -/
private theorem check_forward {s : Sample H M G} {ids : List H} (nd : ids.Nodup)
    (covered : ∀ h, s.live h = true → h ∈ ids) (rs : List (Interaction M G)) :
    Annotations.check s rs ids id ids = true ↔
      ∀ a b, s.live a = true → s.live b = true → Before a b ids → ¬ Forbids s rs a b .forward := by
  rw [check_iff _ _ _ covered, and_iff_right nd, satisfies_iff_not_forbids _ _ _ nd]
  constructor
  · exact fun ok a b la lb ab => ok.2 a b la lb .forward ab
  · intro ok
    refine ⟨covered,?_⟩
    intro a b la lb p atPos
    cases p with
    | joint =>
      change a = b at atPos
      subst b
      exact MethodRows.not_self _ _ _ _
    | forward => exact ok a b la lb atPos
    | reverse => exact fun bad => ok b a lb la atPos ((forbids_reverse_eq_forward _ _ _ _).mp bad)

/-- Necessary and sufficient for the executable row check on a
strictly increasing stream of one method, even with irregular gaps. -/
theorem check_minII_iff {names : List M} {L : Nat} {ids : List H}
    {m : FootprintModel H M G E K V CutTime} {event : H → D → E}
    (full : ∀ y, y ∈ names) (bound : f.Bounded L) (real : f.Describes m event)
    (nd : ids.Nodup) (covered : ∀ h, m.sample.live h = true → h ∈ ids)
    (same : ∀ h, m.sample.live h = true → m.sample.method h = x)
    (increasing : ∀ a b, m.sample.live a = true → m.sample.live b = true → Before a b ids →
      (m.sample.accept a).cycle < (m.sample.accept b).cycle) :
    Annotations.check m.sample (f.generate names L) ids id ids = true ↔
      ∀ a b, m.sample.live a = true → m.sample.live b = true → Before a b ids →
        (m.sample.accept a).cycle + f.minII x ≤ (m.sample.accept b).cycle := by
  rw [check_forward nd covered]
  refine forall_congr' fun a => forall_congr' fun b => forall_congr' fun la =>
    forall_congr' fun lb => forall_congr' fun ab => ?_
  have lt := increasing a b la lb ab
  have ne : a ≠ b := fun eq => by subst b; exact Nat.lt_irrefl _ lt
  let d := (m.sample.accept b).cycle - (m.sample.accept a).cycle
  have lag : (Calendar.lag (m.sample.accept a) (m.sample.accept b)).cycle = (d : Int) :=
    (Int.ofNat_sub (Nat.le_of_lt lt)).symm
  have pos : 0 < d := Nat.sub_pos_of_lt lt
  have allowed := (f.minII_iff x d).trans (and_iff_right pos)
  rw [generate_test full bound real la lb ne, same a la, same b lb, lag, Decidable.not_not,
    ← allowed]
  omega

end Pattern
end Multicycle.Annotations.Horizon
#audit_multicycle
