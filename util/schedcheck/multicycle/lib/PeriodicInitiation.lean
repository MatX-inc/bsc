import Initiation
import Periodic

/-! Infer an exact repetition period for a batch of reservations.
State imposes a lower bound. Modulo collisions can exclude individual
periods above it, so taking the maximum of two minima is insufficient. -/

namespace Multicycle.ValueFlow.Composition.Reservation

private def firstPassing (test : Nat → Bool) (lo : Nat) : Nat → Nat
  | 0 => lo
  | fuel + 1 => if test lo then lo else firstPassing test (lo + 1) fuel

private theorem firstPassing_spec (test : Nat → Bool) (lo fuel : Nat)
    (last : test (lo + fuel) = true) :
    let d := firstPassing test lo fuel
    lo ≤ d ∧ test d = true ∧ ∀ n, lo ≤ n → test n = true → d ≤ n := by
  induction fuel generalizing lo with
  | zero => exact ⟨Nat.le_refl _,last,fun _ h _ => h⟩
  | succ fuel ih =>
    simp only [firstPassing]
    split
    · exact ⟨Nat.le_refl _,by assumption,fun _ h _ => h⟩
    · rename_i fail
      obtain ⟨low,ok,least⟩ := ih (lo + 1) (by
        rw [show lo + 1 + fuel = lo + (fuel + 1) by omega]
        exact last)
      refine ⟨Nat.le_trans (Nat.le_succ _) low,ok,?_⟩
      intro n hn pass
      have ne : lo ≠ n := fun eq => fail (eq ▸ pass)
      exact least n (by omega) pass

variable {A R : Type}

/-- Maximum relative clock of any reservation in the batch. -/
private def latest (uses : List (Slot R)) : Nat :=
  uses.foldr (fun s n => max s.2 n) 0

private theorem phase_id (uses : List (Slot R)) {d : Nat} (big : latest uses < d) :
    uses.map (phase d) = uses := by
  induction uses with
  | nil => rfl
  | cons s ss ih =>
    change max s.2 (latest ss) < d at big
    have h := Nat.max_lt.mp big
    rw [List.map_cons,ih h.2,phase,Nat.mod_eq_of_lt h.1]

variable (p : Plan A R) (batch : List A) [DecidableEq R]

/-- No rejected position at any tick of the recurring workload. -/
def Sustains (period : Nat) : Prop :=
  0 < period ∧ ∀ t, (arbiter p).run (recurring batch period) t =
    (recurring batch period t).map some

theorem Sustains.nodup {d : Nat} (grant : Sustains p batch d) : (batch.flatMap p).Nodup := by
  have pass := (checkPeriod_iff p batch d).mpr grant
  rw [checkPeriod,decide_eq_true_iff] at pass
  exact (List.pairwise_map.mp pass.2).imp fun ne eq => ne (congrArg _ eq)

/-- No user-supplied upper bound. If the batch is internally legal,
any period past its last use has distinct phases. Search from the
requested floor, stopping at the first success. -/
def minimumPeriod? (lo : Nat := 1) : Option Nat :=
  let uses := batch.flatMap p
  -- Materialize the uses once, including any excluded native gaps.
  let valid (d : Nat) := decide (0 < d ∧ (uses.map (phase d)).Nodup)
  if uses.Nodup then some (firstPassing valid (max 1 lo) (latest uses)) else none

theorem minimumPeriod_none (lo : Nat) :
    minimumPeriod? p batch lo = none ↔ ¬ (batch.flatMap p).Nodup := by
  simp [minimumPeriod?]

theorem minimumPeriod_iff (lo d : Nat) :
    minimumPeriod? p batch lo = some d ↔
      (lo ≤ d ∧ Sustains p batch d) ∧ ∀ n, lo ≤ n → Sustains p batch n → d ≤ n := by
  have fits (n : Nat) : checkPeriod p batch n = true ↔ Sustains p batch n :=
    checkPeriod_iff p batch n
  by_cases ok : (batch.flatMap p).Nodup
  · let start := max 1 lo
    have pos : 0 < start := Nat.le_max_left _ _
    have last : checkPeriod p batch (start + latest (batch.flatMap p)) = true := by
      rw [checkPeriod,decide_eq_true_iff,phase_id _ (by omega)]
      exact ⟨by omega,ok⟩
    obtain ⟨low,pass,least⟩ := firstPassing_spec
      (fun d => checkPeriod p batch d) start (latest (batch.flatMap p)) last
    have lower := Nat.le_trans (Nat.le_max_right 1 lo) low
    have optimal (n : Nat) (hn : lo ≤ n) (h : Sustains p batch n) :=
      least n (Nat.max_le.mpr ⟨h.1,hn⟩) ((fits n).mpr h)
    simp only [minimumPeriod?,ite_eq_left ok,Option.some.injEq]
    constructor
    · rintro rfl
      exact ⟨⟨lower,(fits _).mp pass⟩,optimal⟩
    · rintro ⟨⟨hd,grant⟩,minim⟩
      exact Nat.le_antisymm (optimal d hd grant) (minim _ lower ((fits _).mp pass))
  · rw [(minimumPeriod_none p batch lo).mpr ok]
    refine ⟨by simp, ?_⟩
    rintro ⟨⟨_,grant⟩,_⟩
    exact False.elim (ok (grant.nodup p batch))

end Multicycle.ValueFlow.Composition.Reservation

namespace Multicycle.Annotations.Horizon.Pattern
open Multicycle.ValueFlow.Composition.Reservation
variable {M D R : Type} [DecidableEq R] (f : Pattern M D) (x : M) (p : Plan M R)

/-- One call of x every period. All capacity-one uses of that call
must be included in p. -/
def minIIWith? : Option Nat := minimumPeriod? p [x] (f.minII x)

theorem minIIWith_iff (d : Nat) :
    f.minIIWith? x p = some d ↔
      (f.ForwardStream x d ∧ Sustains p [x] d) ∧
      ∀ n, f.ForwardStream x n → Sustains p [x] n → d ≤ n := by
  simp only [minIIWith?, minimumPeriod_iff, minII_stream]

theorem minIIWith_none : f.minIIWith? x p = none ↔ ¬ (p x).Nodup := by
  simp [minIIWith?,minimumPeriod_none]

end Multicycle.Annotations.Horizon.Pattern
#audit_multicycle
