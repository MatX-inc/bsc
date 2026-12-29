import SharedSchedule

/-! Specialize the reservation calendar to a single shared scaler.
Every step is taken. Its result occupies the scaler three ticks later.
Direct clients may use any remaining slot and must retry on refusal. -/

open Multicycle.ValueFlow Multicycle.ValueFlow.Composition
namespace Schedcheck.Multicycle.Shared
open Contract_Shared (Method)

inductive Side | a | b
  deriving DecidableEq, Repr

def Side.other : Side → Side
  | .a => .b
  | .b => .a

def Side.method : Side → Method
  | .a => .m_applyA
  | .b => .m_applyB

structure Offer (w : Nat) where
  step : Option (Fin w) := none
  a : Option Nat := none
  b : Option Nat := none
  deriving Repr

variable {w : Nat}

def Offer.direct (o : Offer w) : Side → Option Nat
  | .a => o.a
  | .b => o.b

inductive Policy
  | fixed (first : Side)
  | rotating (first : Side)
  deriving DecidableEq, Repr

def Policy.initial : Policy → Side
  | .fixed s | .rotating s => s

def Policy.next : Policy → Side → Option Side → Side
  | .rotating _, _, some s => s.other
  | _, prior, _ => prior

def pick (first : Side) (vacant : Bool) (o : Offer w) : Option Side :=
  if !vacant then none
  else if (o.direct first).isSome then some first
  else if (o.direct first.other).isSome then some first.other
  else none

theorem work_conserving (first : Side) (vacant : Bool) (o : Offer w) :
    (pick first vacant o).isSome = true ↔
      vacant = true ∧ (o.a.isSome = true ∨ o.b.isSome = true) := by
  cases first <;> cases vacant <;> simp [pick, Offer.direct, Side.other] <;> grind

theorem requested (first : Side) (vacant : Bool) (o : Offer w) (s : Side)
    (won : pick first vacant o = some s) :
    vacant = true ∧ (o.direct s).isSome = true := by
  unfold pick at won
  split at won <;> grind

/-- Priority is exactly the choice left by current availability,
actual requests and the obligation to use a slot whenever possible. -/
theorem choice_iff (vacant : Bool) (o : Offer w) (won : Option Side) :
    (∃ first, pick first vacant o = won) ↔
      (∀ s, won = some s → vacant = true ∧ (o.direct s).isSome = true) ∧
      (vacant = true → o.a.isSome = true ∨ o.b.isSome = true → won.isSome = true) := by
  constructor
  · rintro ⟨first, rfl⟩
    exact ⟨requested first vacant o, fun free ready => (work_conserving first vacant o).mpr ⟨free, ready⟩⟩
  · rintro ⟨valid, eager⟩
    cases won with
    | none =>
      refine ⟨.a, ?_⟩
      have no : (pick .a vacant o).isSome ≠ true := fun yes =>
        let ⟨free, ready⟩ := (work_conserving .a vacant o).mp yes
        Bool.false_ne_true (eager free ready)
      simpa using no
    | some s =>
      obtain ⟨free, hit⟩ := valid s rfl
      exact ⟨s, by simp [pick, free, hit]⟩

def inputs (xs : Nat → Offer w) (t : Nat) := (xs t).step

def freeAt (xs : Nat → Offer w) (t : Nat) :=
  (Delay.line 3 (inputs xs) t).isNone

variable (policy : Policy) (xs : Nat → Offer w)

def turn : Nat → Side
  | 0 => policy.initial
  | t+1 => policy.next (turn t) (pick (turn t) (freeAt xs t) (xs t))

def winner (t : Nat) := pick (turn policy xs t) (freeAt xs t) (xs t)

private def offerIf (present : Bool) (m : Method) : List Method :=
  if present then [m] else []

private def ordered (first : Side) (o : Offer w) : List Method :=
  offerIf o.step.isSome .m_step ++
    offerIf (o.direct first).isSome first.method ++
    offerIf (o.direct first.other).isSome first.other.method

private def accepted (o : Offer w) (won : Option Side) : List Method :=
  offerIf o.step.isSome .m_step ++ won.toList.map Side.method

def proposals (t : Nat) := ordered (turn policy xs t) (xs t)

def issued (t : Nat) := accepted (xs t) (winner policy xs t)

private theorem local_choice (busy : List (Reservation.Slot Unit)) (future : ((),3) ∉ busy)
    (first : Side) (o : Offer w) :
    Reservation.winners plan busy (ordered first o) =
      accepted o (pick first (decide (((),0) ∉ busy)) o) := by
  cases first <;> cases hs : o.step.isSome <;> cases ha : o.a.isSome <;> cases hb : o.b.isSome <;>
    by_cases h : ((),0) ∈ busy <;>
    simp [Reservation.winners, Reservation.choose, Reservation.fits, ordered, offerIf, accepted,
      Side.method, Side.other, Offer.direct, plan, slots, pick, hs, ha, hb, h, future]

private theorem positive_use (o : Offer w) (won : Option Side) (d : Nat) (pos : 0 < d) :
    ((),d) ∈ (accepted o won).flatMap plan ↔ o.step.isSome = true ∧ d = 3 := by
  have ne := Nat.ne_of_gt pos
  cases won with
  | none => cases h : o.step.isSome <;> simp [accepted, offerIf, h, plan, slots]
  | some s =>
    cases s <;> cases h : o.step.isSome <;>
      simp [accepted, offerIf, h, plan, slots, Side.method, ne]

private theorem vacant_iff (t : Nat) :
    freeAt xs t = false ↔ ∃ i, (xs i).step.isSome = true ∧ i+3 = t := by
  constructor
  · intro busy
    rw [freeAt, Delay.exact_delay] at busy
    split at busy
    · exact ⟨t-3, by simpa [inputs] using busy, by omega⟩
    · contradiction
  · rintro ⟨i, hit, rfl⟩
    simp [freeAt, Delay.due, inputs, hit]

/-- The three pending valid bits suffice. Neither payloads nor a
queue of earlier contenders are needed to implement the calendar. -/
theorem occupancy (t k : Nat) :
    ((),k) ∈ Reservation.pending plan (proposals policy xs) t ↔
      ∃ i < t, (xs i).step.isSome = true ∧ i+3 = t+k := by
  have never (i : Nat) : ((),3) ∉ Reservation.pending plan (proposals policy xs) i := by
    intro mem
    have bound : ∀ a, ∀ s ∈ plan a, s.2 ≤ 3 := by
      intro a
      cases a <;> simp [plan, slots]
    exact Nat.lt_irrefl 3 (Reservation.bounded plan _ bound mem)
  have issuedAt (i : Nat) :
      Reservation.grants plan (proposals policy xs) i =
        accepted (xs i) (pick (turn policy xs i)
          (decide (((),0) ∉ Reservation.pending plan (proposals policy xs) i)) (xs i)) :=
    local_choice _ (never i) _ _
  rw [Reservation.outstanding]
  constructor
  · rintro ⟨i, lt, d, use, eq⟩
    rw [issuedAt, positive_use _ _ _ (by omega)] at use
    exact ⟨i, lt, use.1, by omega⟩
  · rintro ⟨i, lt, hit, eq⟩
    refine ⟨i, lt, 3, ?_, eq⟩
    rw [issuedAt, positive_use _ _ _ (by decide)]
    exact ⟨hit,rfl⟩

theorem grants_eq :
    Reservation.grants plan (proposals policy xs) = issued policy xs := by
  funext t
  have future : ((),3) ∉ Reservation.pending plan (proposals policy xs) t := by
    rw [occupancy]
    rintro ⟨_, _, _, _⟩
    omega
  have free : decide (((),0) ∉ Reservation.pending plan (proposals policy xs) t) = freeAt xs t := by
    apply Bool.eq_iff_iff.mpr
    rw [decide_eq_true_eq, occupancy, ← Bool.not_eq_false, vacant_iff]
    grind
  have h := local_choice _ future (turn policy xs t) (xs t)
  rw [free] at h
  exact h

/-- Every grant prefix satisfies the public rows. For feasible
offered traffic every position is granted, even at full throughput. -/
theorem traffic :
    (∀ n, passes (issued policy xs) n = true) ∧
    ((∀ t, (Reservation.arbiter plan).run (proposals policy xs) t =
        (proposals policy xs t).map some) ↔ ∀ n, passes (proposals policy xs) n = true) := by
  have checked := Reservation.checked plan methods .m_step full (proposals policy xs)
  rw [grants_eq] at checked
  simpa only [public_prefix] using checked

theorem unchanged :
    issued policy xs = proposals policy xs ↔ ∀ n, passes (proposals policy xs) n = true := by
  constructor
  · intro same
    rw [← same]
    exact (traffic policy xs).1
  · intro feasible
    funext t
    rw [← grants_eq, Reservation.grants, (traffic policy xs).2.mpr feasible t]
    simp

def grant (t : Nat) : Method → Bool
  | .m_step => (xs t).step.isSome
  | .m_applyA => decide (winner policy xs t = some .a)
  | .m_applyB => decide (winner policy xs t = some .b)

theorem grant_list (t : Nat) : methods.filter (grant policy xs t) = issued policy xs t := by
  have casesAt (won : Option Side) (h : winner policy xs t = won) :
      methods.filter (grant policy xs t) = accepted (xs t) won := by
    cases won with
    | none => cases e : (xs t).step.isSome <;> simp [methods, grant, h, e, accepted, offerIf]
    | some s =>
      cases s <;> cases e : (xs t).step.isSome <;>
        simp [methods, grant, h, e, accepted, offerIf, Side.method]
  exact casesAt _ rfl

theorem step_issued (t : Nat) :
    .m_step ∈ issued policy xs t ↔ (xs t).step.isSome = true := by
  unfold issued
  cases winner policy xs t with
  | none => simp [accepted, offerIf]
  | some s => cases s <;> simp [accepted, offerIf, Side.method]

theorem direct_issued (s : Side) (t : Nat) :
    s.method ∈ issued policy xs t ↔ winner policy xs t = some s := by
  unfold issued
  cases winner policy xs t with
  | none => cases s <;> simp [accepted, offerIf, Side.method]
  | some r => cases s <;> cases r <;> simp [accepted, offerIf, Side.method]

theorem direct_service (t : Nat) :
    (∃ s : Side, s.method ∈ issued policy xs t) ↔
      freeAt xs t = true ∧ ((xs t).a.isSome = true ∨ (xs t).b.isSome = true) := by
  simp only [direct_issued, ← Option.isSome_iff_exists, winner, work_conserving]

/-- Continuous steps can consume every slot after startup, regardless
of priority. An unconditional response bound needs another assumption. -/
theorem reserved (t : Nat) (step : (xs t).step.isSome = true) :
    winner policy xs (t+3) = none := by
  simp [winner, pick, freeAt, inputs, step]

/-- A client requesting at two consecutive *available* slots wins at
least once. It need not present a request while the scaler is busy. -/
def TwoSlotService (w : Nat) (wins : (Nat → Offer w) → Nat → Side → Prop) : Prop :=
  ∀ (os : Nat → Offer w) (s : Side) (i j : Nat), i < j →
    freeAt os i = true → freeAt os j = true →
    (∀ k, i < k → k < j → freeAt os k = false) →
    ((os i).direct s).isSome = true → ((os j).direct s).isSome = true →
    wins os i s ∨ wins os j s

def WithinTwo (w : Nat) (p : Policy) : Prop :=
  TwoSlotService w fun os t s => winner p os t = some s

private theorem skip_busy (i j : Nat) (lt : i < j)
    (busy : ∀ k, i < k → k < j → freeAt xs k = false) :
    turn policy xs j = turn policy xs (i+1) := by
  induction j with
  | zero => omega
  | succ j ih =>
    by_cases eq : i = j
    · rw [eq]
    have old := ih (by omega) (fun k left right => busy k left (by omega))
    rw [turn, busy j (by omega) (by omega)]
    cases policy <;> simpa [pick, Policy.next] using old

theorem two_slots (first : Side) : WithinTwo w (.rotating first) := by
  intro os s i j lt now later busy offer retry
  let p := Policy.rotating first
  by_cases hit : winner p os i = some s
  · exact .inl hit
  have other : winner p os i = some s.other := by
    unfold winner at hit ⊢
    rw [now] at hit ⊢
    cases s <;> cases h : turn p os i <;> simp [pick, Side.other, h, offer] at hit ⊢ <;> grind
  right
  have ready : turn p os j = s := by
    rw [skip_busy p os i j lt busy, turn]
    change p.next _ (winner p os i) = s
    rw [other]
    cases s <;> rfl
  change pick (turn p os j) (freeAt os j) (os j) = some s
  simp [ready, later, pick, retry]

def contention (w : Nat) (_ : Nat) : Offer w := { a := some 1, b := some 2 }

/-- Two equal inputs in a row must be distinguished. This excludes
every deterministic selector using only the current offer and vacancy,
even one that inspects both payloads. -/
theorem needs_history (choose : Bool → Offer w → Option Side) :
    ¬ TwoSlotService w (fun os t s => choose (freeAt os t) (os t) = some s) := by
  intro fair
  have each (s : Side) : choose true (contention w 0) = some s := by
    have won := fair (contention w) s 0 1 (by decide) rfl rfl
      (by intros; omega) (by cases s <;> rfl) (by cases s <;> rfl)
    exact won.elim (fun h => h) (fun h => h)
  have both := (each .a).symm.trans (each .b)
  contradiction

theorem fixed_turn (s : Side) (t : Nat) : turn (.fixed s) xs t = s := by
  induction t with
  | zero => rfl
  | succ t ih => exact ih

theorem fixed_contention (w : Nat) (s : Side) (t : Nat) :
    winner (.fixed s) (contention w) t = some s := by
  have openSlot : freeAt (contention w) t = true := by
    rw [← Bool.not_eq_false, vacant_iff]
    simp [contention]
  rw [winner, fixed_turn, openSlot]
  cases s <;> rfl

/-- Among these four policies the service requirement determines
rotation but leaves the initial priority open. -/
theorem policy_iff (w : Nat) :
    WithinTwo w policy ↔ ∃ first, policy = .rotating first := by
  constructor
  · intro fair
    cases policy with
    | rotating s => exact ⟨s,rfl⟩
    | fixed s =>
      have miss := fair (contention w) s.other 0 1 (by decide) rfl rfl
        (by intros; omega) (by cases s <;> rfl) (by cases s <;> rfl)
      simp only [fixed_contention] at miss
      cases s <;> simp [Side.other] at miss
  · rintro ⟨first, rfl⟩
    exact two_slots first

/-- Enumerate the four implementations, retaining every choice
compatible with the optional initial preference and service bound. -/
def policies (withinTwo : Bool) (first : Option Side := none) : List Policy :=
  let all := if withinTwo then [.rotating .a, .rotating .b]
             else [.fixed .a, .fixed .b, .rotating .a, .rotating .b]
  all.filter fun p : Policy => first.all (· == p.initial)

end Schedcheck.Multicycle.Shared
