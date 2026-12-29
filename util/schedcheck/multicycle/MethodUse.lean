import MethodResponse

/-! A single executable interface for an unpinned or pinned use of
    the same supplier. All checks concern the selected implementation.
    Failure on one supplier need not imply failure of a whole family. -/

open Multicycle.Annotations Multicycle.ProtectedCut Multicycle.ValueFlow
open Multicycle.ValueFlow.Composition

namespace Schedcheck.Multicycle.MethodBody

inductive Refusal where
  | beforeWriteback (requested earliest : Nat)
  | fixedPublication (requested fixed : Nat)
  | wrongLatency (requested provided : Nat)
  | shortInterval (requested minimum : Nat)
  deriving DecidableEq, Repr

namespace Contract
variable {M K V : Type} (c : Contract M K) [DecidableEq K]

def latency (m : M) := (c.ask m).latency.getD (c.timing m).latency
def interval (m : M) := (c.ask m).ii.getD (c.pattern.minII m)

def failure (m : M) : Option Refusal :=
  let t := c.timing m
  let p := c.publication m
  let fixed := t.fixedPublish.getD p
  if p < t.writeback then some (.beforeWriteback p t.writeback)
  else if p ≠ fixed then some (.fixedPublication p fixed)
  else if c.latency m ≠ t.latency then some (.wrongLatency (c.latency m) t.latency)
  else if c.interval m < c.pattern.minII m then
    some (.shortInterval (c.interval m) (c.pattern.minII m))
  else none

def Meets (m : M) : Prop :=
  (c.timing m).writeback ≤ c.publication m ∧
  c.publication m = (c.timing m).fixedPublish.getD (c.publication m) ∧
  c.latency m = (c.timing m).latency ∧
  c.pattern.minII m ≤ c.interval m

theorem failure_iff (m : M) : c.failure m = none ↔ c.Meets m := by
  simp only [failure, Meets]
  repeat' split
  all_goals grind

theorem refused {m : M} {why : Refusal} (bad : c.failure m = some why) : ¬ c.Meets m :=
  fun ok => by have := (c.failure_iff m).mpr ok; rw [bad] at this; contradiction

def accepts : Bool := c.names.all fun m => (c.failure m).isNone

theorem accepts_iff : c.accepts = true ↔ ∀ m, c.Meets m := by
  simp [accepts,List.all_eq_true,c.full, failure_iff]

theorem due (ok : c.accepts = true) : c.Due :=
  fun m => ((c.accepts_iff.mp ok) m).1

variable [DecidableEq M] (b : c.Bodies V) (arg : Nat → V) {g : Gate M}

include b arg in
/-- The behavioral reading of the II pin. Failure of the numeric bound
    rules out even a stream with just two grants at the requested gap. -/
theorem promises_iff (onTime : c.Due) (found : c.gate = some g) (m : M) :
    c.failure m = none ↔
      c.publication m = (c.timing m).fixedPublish.getD (c.publication m) ∧
      c.latency m = (c.timing m).latency ∧ Service g m (c.interval m) := by
  rw [c.failure_iff, c.service_iff b arg onTime found, Meets, and_iff_right (onTime m)]

/-- The client supplies only offers and arguments. Every finite prefix
    has a serial interpretation, with replies on the promised cycles. -/
structure Verified (g : Gate M) : Prop where
  meets : ∀ m, c.Meets m
  service : ∀ m, Service g m (c.interval m)
  selected : ∀ xs t, grant g xs t = (xs t).filter (ready g xs t)
  published : ∀ xs n, c.Published b arg (grant g xs) n
  replies : ∀ xs n s, ∃ ref,
    run (c.atomic b arg (grant g xs) n) (List.range n) s = some ref ∧
    ∀ m t, c.response b arg (grant g xs) n s m t =
      if c.latency m ≤ t then
        pulses (grant g xs) n m (fun h => some (ref (.inr (h,none)))) (t - c.latency m)
      else none

theorem verify (ok : c.accepts = true) (found : c.gate = some g) :
    c.Verified b arg g := by
  have meets := c.accepts_iff.mp ok
  have onTime := c.due ok
  refine ⟨meets, fun m => (c.service_iff b arg onTime found m _).mpr (meets m).2.2.2,
    fun xs => (c.selected xs found).1,
    fun xs n => c.publishes b arg xs n onTime found,?_⟩
  intro xs n s
  obtain ⟨ref,ran,pulsesEq⟩ := c.responses b arg xs n s onTime found
  exact ⟨ref,ran,fun m t => by rw [(meets m).2.2.1]; exact pulsesEq m t⟩

end Contract
end Schedcheck.Multicycle.MethodBody
