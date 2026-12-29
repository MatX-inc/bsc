import Init

/-! A finite, executable schedule family for two opposing transfers.
    The service calculation is independent of the finite search bounds. -/
namespace Schedcheck.Multicycle.Exchange

/-- The token was just enqueued. Each intervening clock consumes one
    unit of the delay, whether or not a request was made. -/
def remaining (age : Nat) : Nat → Nat
  | 0 => age - 1
  | n + 1 => remaining age n - 1

theorem remaining_eq (age idle : Nat) : remaining age idle = age - (idle + 1) := by
  induction idle with
  | zero => rfl
  | succ n ih => rw [remaining, ih]; omega

/-- The same promise applies after priming and after every accepted pair. -/
def Supports (age gap : Nat) : Prop :=
  0 < gap ∧ ∀ idle, gap ≤ idle + 1 → remaining age idle = 0

theorem supports_iff (age gap : Nat) : Supports age gap ↔ 0 < gap ∧ age ≤ gap := by
  unfold Supports
  simp only [remaining_eq]
  constructor
  · rintro ⟨pos, h⟩
    have := h (gap - 1) (by omega)
    omega
  · rintro ⟨pos, enough⟩
    exact ⟨pos, fun n h => by omega⟩

structure Binding where
  a : Nat
  b : Nat
  abFirst : Bool
  latency : Nat
  deriving DecidableEq, Repr

structure Request where
  a : Option Nat := none
  b : Option Nat := none
  abFirst : Option Bool := none
  latency : Option Nat := none
  ii : Option Nat := none
  cut : Bool := false
  deriving Repr

/-- An empty slot needs enqueue first. A full slot needs dequeue first.
    In the first transfer, A supplies the token exactly when ab goes first. -/
def orderOK (age : Nat) (deqFirst : Bool) : Bool :=
  deqFirst == decide (0 < age)

def Binding.legal (p : Binding) (seedA : Bool) : Bool :=
  orderOK p.a p.abFirst && orderOK p.b (!p.abFirst) && (p.abFirst == seedA)

def Binding.age (p : Binding) (seedA : Bool) : Nat := if seedA then p.a else p.b

theorem legal_iff (p : Binding) (seedA : Bool) :
    p.legal seedA = true ↔ p.abFirst = seedA ∧ 0 < p.age seedA ∧ p.age (!seedA) = 0 := by
  cases seedA <;> cases h : p.abFirst <;>
    simp [Binding.legal, orderOK, Binding.age, h, and_comm]

def fits [DecidableEq α] (requested : Option α) (actual : α) : Bool :=
  match requested with
  | none => true
  | some x => decide (x = actual)

def Request.pins (r : Request) (p : Binding) : Bool :=
  fits r.a p.a && fits r.b p.b && fits r.abFirst p.abFirst &&
  fits r.latency p.latency && (!r.cut || p.latency == 1)

def domain : List Binding :=
  (List.range 4).flatMap fun a =>
    (List.range 4).flatMap fun b =>
      [true, false].flatMap fun first =>
        (List.range 2).map fun latency => ⟨a, b, first, latency⟩

def solutions (seedA : Bool) (r : Request) : List Binding :=
  domain.filter fun p => p.legal seedA && r.pins p &&
    match r.ii with
    | none => true
    | some gap => decide (0 < gap ∧ p.age seedA ≤ gap)

theorem domain_iff (p : Binding) :
    p ∈ domain ↔ p.a < 4 ∧ p.b < 4 ∧ p.latency < 2 := by
  rcases p with ⟨a, b, ab, l⟩
  cases ab <;> simp [domain, List.mem_flatMap, List.mem_map] <;>
    exact ⟨fun ⟨i, hi, j, hj, k, hk, ha, hb, hl⟩ => by omega,
           fun ⟨ha, hb, hl⟩ => ⟨a, ha, b, hb, l, hl, rfl, rfl, rfl⟩⟩

/-- Order, priming, user pins, service and the explicit realization bounds
    are all needed. The search fixes one member for the whole history. -/
def Meets (seedA : Bool) (r : Request) (p : Binding) : Prop :=
  (p.a < 4 ∧ p.b < 4 ∧ p.latency < 2) ∧
  ((p.abFirst = seedA ∧ 0 < p.age seedA ∧ p.age (!seedA) = 0) ∧ r.pins p) ∧
  ∀ gap, r.ii = some gap → Supports (p.age seedA) gap

theorem solutions_iff (seedA : Bool) (r : Request) (p : Binding) :
    p ∈ solutions seedA r ↔ Meets seedA r p := by
  cases h : r.ii <;>
    simp [solutions, List.mem_filter, domain_iff, Meets, legal_iff, h, supports_iff]

theorem impossible_iff (seedA : Bool) (r : Request) :
    solutions seedA r = [] ↔ ¬ ∃ p, Meets seedA r p := by
  simp only [← solutions_iff]
  exact List.eq_nil_iff_forall_not_mem.trans (by simp)

/-- A choice can depend on a static initializer. Moving that choice under
    the history quantifier would promise a different, dynamic capability. -/
theorem coherent :
    (∀ seedA, ∃ p, Meets seedA { ii := some 1 } p) ∧
    ¬ ∃ p, ∀ seedA, Meets seedA { ii := some 1 } p := by
  constructor
  · intro seedA
    cases seedA
    · exact ⟨⟨0, 1, false, 0⟩, (solutions_iff ..).mp (by decide)⟩
    · exact ⟨⟨1, 0, true, 0⟩, (solutions_iff ..).mp (by decide)⟩
  · rintro ⟨p, h⟩
    have zero := (h false).2.1.1.1
    have one := (h true).2.1.1.1
    simp [zero] at one

end Schedcheck.Multicycle.Exchange
