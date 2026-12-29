import MethodUse

/-! Static composition for two opposing transfers. The child orders
    come from the elaborated providers. The caller's clocks are checked
    on the same emitted method contract as every other client. -/

open Schedcheck.Multicycle.MethodBody Multicycle.ValueFlow.Composition
namespace Schedcheck.Multicycle.Exchange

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
  publish : Option Nat := none
  cut : Bool := false
  deriving Repr

/-- Both transfer owners must respect each slot's exported precedence.
    The first one consumes the initial token. -/
def Binding.legal (p : Binding) (deqFirst : Nat → Bool) (seedA : Bool) : Bool :=
  (deqFirst p.a == p.abFirst) && (deqFirst p.b == !p.abFirst) && (p.abFirst == seedA)

theorem legal_iff (p : Binding) (deqFirst : Nat → Bool) (seedA : Bool) :
    p.legal deqFirst seedA = true ↔
      deqFirst p.a = p.abFirst ∧ deqFirst p.b = !p.abFirst ∧ p.abFirst = seedA := by
  simp [Binding.legal, and_assoc]

def fits [DecidableEq α] (requested : Option α) (actual : α) : Bool :=
  requested.all (fun x => decide (x = actual))

def Request.staticPins (r : Request) (p : Binding) : Bool :=
  fits r.a p.a && fits r.b p.b && fits r.abFirst p.abFirst && (!r.cut || p.latency == 1)

def domain : List Binding :=
  (List.range 4).flatMap fun a =>
    (List.range 4).flatMap fun b =>
      [true, false].flatMap fun first =>
        (List.range 2).map fun latency => ⟨a, b, first, latency⟩

theorem domain_iff (p : Binding) :
    p ∈ domain ↔ p.a < 4 ∧ p.b < 4 ∧ p.latency < 2 := by
  rcases p with ⟨a, b, ab, l⟩
  cases ab <;> simp [domain, List.mem_flatMap, List.mem_map] <;>
    exact ⟨fun ⟨i, hi, j, hj, k, hk, ha, hb, hl⟩ => by omega,
           fun ⟨ha, hb, hl⟩ => ⟨a, ha, b, hb, l, hl, rfl, rfl, rfl⟩⟩

variable {M K V : Type} (supplier : Contract M K) (deqFirst : Nat → Bool) (seedA : Bool)
  (r : Request)

/-- A held token becomes readable on the clock after writeback. The
    RTL comparison checks this interpretation for the selected binding. -/
def Binding.bindTo (p : Binding) (c : Contract M K) (seedA : Bool) (r : Request) :
    Contract M K :=
  { c with
    timing := fun _ => { writeback := (if seedA then p.a else p.b) - 1, latency := p.latency }
    ask := fun _ => { publish := r.publish, latency := r.latency, ii := r.ii } }

variable [DecidableEq K]

def solutions : List Binding :=
  domain.filter fun p => p.legal deqFirst seedA && r.staticPins p &&
    (p.bindTo supplier seedA r).accepts

def Meets (p : Binding) : Prop :=
  (p.a < 4 ∧ p.b < 4 ∧ p.latency < 2) ∧
  (deqFirst p.a = p.abFirst ∧ deqFirst p.b = !p.abFirst ∧ p.abFirst = seedA) ∧
  r.staticPins p = true ∧ ∀ m, (p.bindTo supplier seedA r).Meets m

theorem solutions_iff (p : Binding) :
    p ∈ solutions supplier deqFirst seedA r ↔ Meets supplier deqFirst seedA r p := by
  simp [solutions, List.mem_filter, domain_iff, Meets, legal_iff, Contract.accepts_iff, and_assoc]

theorem impossible_iff :
    solutions supplier deqFirst seedA r = [] ↔ ¬ ∃ p, Meets supplier deqFirst seedA r p := by
  simp only [← solutions_iff]
  exact List.eq_nil_iff_forall_not_mem.trans (by simp)

/-- The initializer can specialize the implementation once. A single
    static order cannot consume both possible initial tokens first. -/
theorem coherent : ¬ ∃ p, ∀ seed, Meets supplier deqFirst seed r p := by
  rintro ⟨p, all⟩
  have zero := (all false).2.1.2.2
  have one := (all true).2.1.2.2
  simp [zero] at one

theorem build [DecidableEq M] {p : Binding}
    (chosen : p ∈ solutions supplier deqFirst seedA r)
    (b : (p.bindTo supplier seedA r).Bodies V) (arg : Nat → V) {g : Gate M}
    (found : (p.bindTo supplier seedA r).gate = some g) :
    (p.bindTo supplier seedA r).Verified b arg g :=
  Contract.verify _ b arg (Contract.accepts_iff _ |>.mpr
    ((solutions_iff supplier deqFirst seedA r p).mp chosen).2.2.2) found

end Schedcheck.Multicycle.Exchange
