import Circuit

/-! Capacity-one resources with fixed uses relative to acceptance.
A slot is a resource and a nonnegative clock offset. The caller lists
this clock's offers in urgency order. Every position gets its own
answer, including repeated offers with equal payloads. -/

namespace Multicycle.ValueFlow.Composition.Reservation
variable {A R : Type}

abbrev Slot (R : Type) := R × Nat

/-- All uses of one request are irrevocable once accepted. -/
abbrev Plan (A R : Type) := A → List (Slot R)

private def age : Slot R → Option (Slot R)
  | (_, 0) => none
  | (r, d+1) => some (r, d)

def advance (busy : List (Slot R)) := busy.filterMap age

theorem mem_advance (r : R) (d : Nat) (busy : List (Slot R)) :
    (r,d) ∈ advance busy ↔ (r,d+1) ∈ busy := by
  rw [advance, List.mem_filterMap]
  constructor
  · rintro ⟨⟨s,_|k⟩, mem, hit⟩
    · contradiction
    · cases Option.some.inj hit
      exact mem
  · exact fun mem => ⟨_, mem, rfl⟩

private theorem advance_nodup {busy : List (Slot R)} (ok : busy.Nodup) :
    (advance busy).Nodup := by
  apply List.pairwise_filterMap.mpr
  apply ok.imp
  rintro ⟨r,_|i⟩ ⟨s,_|j⟩ ne _ a _ b eq <;> simp [age] at a b
  grind

variable [DecidableEq R]

/-- A single request may itself have a double booking. -/
def fits (busy need : List (Slot R)) : Bool :=
  decide need.Nodup && need.all (fun slot => decide (slot ∉ busy))

theorem fits_iff {busy need : List (Slot R)} (ok : busy.Nodup) :
    fits busy need = true ↔ (busy ++ need).Nodup := by
  rw [List.nodup_append, and_iff_right ok]
  simp only [fits, Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq]
  exact and_congr_right fun _ =>
    ⟨fun free _ old _ new eq => free _ new (eq ▸ old),
     fun apart s new old => apart s old s new rfl⟩

variable (p : Plan A R)

def choose (busy : List (Slot R)) : List A → List (Option A)
  | [] => []
  | x :: xs =>
    if fits busy (p x) then some x :: choose (busy ++ p x) xs
    else none :: choose busy xs

def winners (busy : List (Slot R)) (xs : List A) : List A :=
  (choose p busy xs).filterMap id

theorem length_choose (busy : List (Slot R)) (xs : List A) :
    (choose p busy xs).length = xs.length := by
  induction xs generalizing busy with
  | nil => rfl
  | cons x xs ih => rw [choose]; split <;> simp [ih]

theorem choose_append (busy : List (Slot R)) (xs ys : List A) :
    choose p busy (xs ++ ys) = choose p busy xs ++
      choose p (busy ++ (winners p busy xs).flatMap p) ys := by
  induction xs generalizing busy with
  | nil => simp [choose, winners]
  | cons x xs ih =>
    by_cases ok : fits busy (p x) = true <;>
      simp [winners, choose, ok, ih, List.append_assoc]

/-- Later candidates cannot change an earlier decision. Only prior
grants and the winning prefix of this clock compete with this offer. -/
theorem decision (busy : List (Slot R)) (xs : List A) (x : A) (ys : List A) :
    (choose p busy (xs ++ x :: ys))[xs.length]? =
      some (if fits (busy ++ (winners p busy xs).flatMap p) (p x) then some x else none) := by
  rw [choose_append, List.getElem?_append_right (by simp [length_choose]), length_choose,
    Nat.sub_self, choose]
  split <;> rfl

theorem refused_iff (busy : List (Slot R)) (xs : List A) (x : A) (ys : List A) :
    (choose p busy (xs ++ x :: ys))[xs.length]? = some none ↔
      ¬ (p x).Nodup ∨ ∃ slot ∈ p x, slot ∈ busy ∨ slot ∈ (winners p busy xs).flatMap p := by
  rw [decision]
  simp [fits]
  grind

/-- The accepted occurrences preserve offer order and multiplicity. -/
theorem sublist (busy : List (Slot R)) (xs : List A) :
    (winners p busy xs).Sublist xs := by
  induction xs generalizing busy with
  | nil => exact .slnil
  | cons x xs ih =>
    by_cases ok : fits busy (p x) = true
    · simpa [winners, choose, ok] using (ih (busy ++ p x)).cons_cons x
    · simpa [winners, choose, ok] using (ih busy).cons x

/-- No rejected offer can be added to the final grants. A different
priority may still grant more smaller requests. -/
theorem maximal (busy : List (Slot R)) (xs : List A) (x : A) (ys : List A)
    (refused : (choose p busy (xs ++ x :: ys))[xs.length]? = some none) :
    ¬ (busy ++ (winners p busy (xs ++ x :: ys)).flatMap p ++ p x).Nodup := by
  intro ok
  obtain ⟨_, one, disjoint⟩ := List.nodup_append.mp ok
  obtain bad | ⟨s, need, old | earlier⟩ := (refused_iff p busy xs x ys).mp refused
  · exact bad one
  · exact disjoint s (List.mem_append_left _ old) s need rfl
  · apply disjoint s (List.mem_append_right _ ?_) s need rfl
    rw [winners, choose_append, List.filterMap_append, List.flatMap_append]
    exact List.mem_append_left _ earlier

theorem choose_safe {busy : List (Slot R)} (ok : busy.Nodup) (xs : List A) :
    (busy ++ (winners p busy xs).flatMap p).Nodup := by
  induction xs generalizing busy with
  | nil => simpa [winners, choose]
  | cons x xs ih =>
    by_cases h : fits busy (p x) = true
    · simpa [winners, choose, h, List.append_assoc] using ih ((fits_iff ok).mp h)
    · simpa [winners, choose, h] using ih ok

theorem choose_all {busy : List (Slot R)} (xs : List A) (ok : (busy ++ xs.flatMap p).Nodup) :
    choose p busy xs = xs.map some := by
  induction xs generalizing busy with
  | nil => rfl
  | cons x xs ih =>
    rw [List.flatMap_cons, ← List.append_assoc] at ok
    have pre := (List.nodup_append.mp ok).1
    rw [choose, ite_eq_left ((fits_iff (List.nodup_append.mp pre).1).mpr pre), ih ok]
    rfl

/-- The state retains only resources and remaining offsets. Payloads
and the history of refused offers are unnecessary for arbitration. -/
def arbiter : Circuit (List A) (List (Option A)) where
  State := List (Slot R)
  init := []
  tick busy xs :=
    let out := choose p busy xs
    (out, advance (busy ++ (out.filterMap id).flatMap p))

variable (offers : Nat → List A)

def grants (t : Nat) : List A :=
  ((arbiter p).run offers t).filterMap id

def pending (t : Nat) : List (Slot R) := (arbiter p).state offers t

theorem state_next (t : Nat) :
    pending p offers (t+1) =
      advance (pending p offers t ++ (grants p offers t).flatMap p) := rfl

theorem state_nodup (t : Nat) : (pending p offers t).Nodup := by
  induction t with
  | zero => exact List.nodup_nil
  | succ t ih => exact advance_nodup (choose_safe p ih (offers t))

/-- An occupied slot is exactly a still-outstanding use of an earlier
grant. The equality includes an offset-zero use due on the current tick. -/
theorem outstanding (t : Nat) (r : R) (k : Nat) :
    (r,k) ∈ pending p offers t ↔
      ∃ i < t, ∃ d, (r,d) ∈ (grants p offers i).flatMap p ∧ i+d = t+k := by
  induction t generalizing k with
  | zero => simp [pending, Circuit.state, arbiter]
  | succ t ih =>
    rw [state_next, mem_advance, List.mem_append, ih]
    constructor
    · rintro (⟨i, lt, d, mem, eq⟩ | mem)
      · exact ⟨i, by omega, d, mem, by omega⟩
      · exact ⟨t, by omega, k+1, mem, by omega⟩
    · rintro ⟨i, lt, d, mem, eq⟩
      rcases Nat.lt_or_eq_of_le (Nat.le_of_lt_succ lt) with earlier | rfl
      · exact .inl ⟨i, earlier, d, mem, by omega⟩
      · rw [show d = k+1 by omega] at mem
        exact .inr mem

theorem bounded {D : Nat} (bound : ∀ a, ∀ s ∈ p a, s.2 ≤ D)
    {t : Nat} {r : R} {k : Nat} (mem : (r,k) ∈ pending p offers t) :
    k < D := by
  obtain ⟨i, lt, d, use, eq⟩ := (outstanding p offers t r k).mp mem
  obtain ⟨a, _, taken⟩ := List.mem_flatMap.mp use
  have : d ≤ D := bound a _ taken
  omega

/-- Physical capacity across all absolute clocks, including same-tick
uses by different offers and multiple uses by the same offer. -/
def CollisionFree (issued : Nat → List A) : Prop :=
  (∀ i, ((issued i).flatMap p).Nodup) ∧
    ∀ i j, i < j → ∀ r d e, (r,d) ∈ (issued i).flatMap p →
      (r,e) ∈ (issued j).flatMap p → i+d ≠ j+e

theorem safe : CollisionFree p (grants p offers) := by
  have ok (t : Nat) : (pending p offers t ++ (grants p offers t).flatMap p).Nodup :=
    choose_safe p (state_nodup p offers t) (offers t)
  refine ⟨fun i => (List.nodup_append.mp (ok i)).2.1, ?_⟩
  intro i j lt r d e old new eq
  have busy := (outstanding p offers j r e).mpr ⟨i, lt, d, old, eq⟩
  exact (List.nodup_append.mp (ok j)).2.2 _ busy _ new rfl

/-- Exactly the already feasible traffic passes through unchanged. -/
theorem faithful_iff :
    (∀ t, (arbiter p).run offers t = (offers t).map some) ↔ CollisionFree p offers := by
  have same {t} (all : (arbiter p).run offers t = (offers t).map some) :
      grants p offers t = offers t := by simp [grants, all]
  constructor
  · intro all
    rw [← show grants p offers = offers from funext (fun t => same (all t))]
    exact safe p offers
  · intro ok t
    induction t using Nat.strongRecOn with
    | ind t ih =>
      apply choose_all
      refine List.nodup_append.mpr ⟨state_nodup p offers t, ok.1 t, ?_⟩
      rintro ⟨r,k⟩ busy _ new rfl
      obtain ⟨i, lt, d, old, eq⟩ := (outstanding p offers t r k).mp busy
      rw [same (ih i lt)] at old
      exact ok.2 i t lt r d k old new eq

end Multicycle.ValueFlow.Composition.Reservation
#audit_multicycle
