import NamedCalls

open Multicycle.Annotations
namespace Schedcheck.Multicycle

/-- Explicit cycle offsets. The typed interface determines whether a
sample or result exists. Retention can continue after publication. -/
structure MethodClock where
  sample : Option Nat
  result : Option Nat
  throughEnd : Option Nat
  publish : Nat
  deriving Repr

def MethodClock.WellFormed (t : MethodClock) : Prop :=
  t.sample.getD 0 ≤ t.publish ∧
  t.result.getD t.publish ≤ t.publish ∧
  t.result.getD t.publish ≤ t.throughEnd.getD (t.result.getD t.publish)

/-- A resolved public placement contract. Its functional interpretation
and evidence that a supplier honors it are separate. -/
structure PublicSchedule (M G : Type) where
  clock : M → MethodClock
  wellFormed : ∀ m, (clock m).WellFormed
  rows : List (Interaction M G)

end Schedcheck.Multicycle
