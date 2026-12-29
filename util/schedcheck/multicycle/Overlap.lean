import SchedcheckMulticycle
import Demonstration

open Multicycle.ValueFlow Multicycle.ValueFlow.Composition
open Multicycle.ValueFlow.Composition.TwoMemories
namespace Schedcheck.Multicycle.Overlap

/-- Concrete specialization with arbitrary extra padding. The two memories
and selector are the existing Lean design. The reference binding uses a
single abstract Reg holding the state of their selected controller. -/
abbrev implementation (k : Nat) := RegisterMachine.binding (controller (installed k))

theorem every_offer (k : Nat) (xs : Delay.Stream Input) :
    (∃ ys states, (implementation k).Run xs ys states) ∧
      ∀ ys states, (implementation k).Run xs ys states → Agreement (installed k) xs ys :=
  transfer (installed k) RegisterTick.built (RegisterMachine.refinement _)
    (RegisterMachine.service _) xs

/-- A schedule with a rigid +3 result, +4 completion, and a dependent
two-clock operation admits one request per clock on alternating banks. -/
theorem overlap (k : Nat) :
    (∃ ys states, (implementation k).Run wave ys states) ∧
    ∀ ys states, (implementation k).Run wave ys states →
      ∀ n, (ys n).accepted = true ∧ (ys (n+(5+k))).done = true ∧
        (ys (n+(5+k))).value = ((indexSpec.seq choose).seq dataSpec).run wave n := by
  refine ⟨(every_offer k wave).1,fun ys states h n => ?_⟩
  rw [(RegisterMachine.exact_run (controller (installed k)) wave ys).mp ⟨states,h⟩]
  exact sustained k n

theorem backpressure (ys states)
    (h : (implementation 0).Run (fun _ => some (update 0)) ys states) :
    (ys 0).accepted = true ∧ (ys 1).accepted = false := by
  rw [(RegisterMachine.exact_run (controller (installed 0)) _ ys).mp ⟨states,h⟩,
    same_as_direct]
  exact adjacent_refused

/-- The rigid island cannot be retimed merely by changing its claim. -/
example : (elaborate design forged).isSome = false := rigid

end Schedcheck.Multicycle.Overlap
