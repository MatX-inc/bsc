import Drained

open Multicycle.SparseSchedule

namespace Schedcheck.Multicycle.TimedCallsTest

private abbrev port (required : Bool) : Modular.Iface where
  M := Unit
  decM := inferInstanceAs (DecidableEq Unit)
  ann := {
    prec := fun _ _ => false
    sbr := fun _ _ => false
    conf := fun _ _ => true
    share := fun _ => false
    hasEn := fun _ => true
    alwaysEn := fun _ => required
    alwaysRdy := fun _ => true }

/-- Two public methods share one physical port at phases 0 and 2. -/
private def plan (required : Bool) : PhaseSchedule (port required) Bool Unit Unit 3 where
  body late := [⟨if late then 2 else 0, ((), id)⟩]
  methods := [()]
  mandatory := by intro m _; cases m; simp
  keys := [(false,0),(false,1),(false,2),(true,0),(true,1),(true,2)]
  full := by rintro ⟨method, phase⟩; cases method <;> revert phase <;> decide

private def traffic (early : Nat) : Launches Bool Unit :=
  [[⟨true,(),0⟩],[⟨false,(),early⟩]]

-- Overlap is legal when the physical uses land on different clocks.
example : checkTimedCalls (plan false).rows (traffic 1) 4 = true := by decide

-- Exactly the same launches pass a short prefix and collide at tick 2.
example : checkTimedCalls (plan false).rows (traffic 2) 2 = true := by decide
example : checkTimedCalls (plan false).rows (traffic 2) 3 = false := by decide

-- A required port must be serviced on every tick, including idle ticks.
example : checkTimedCalls (plan true).rows [[⟨false,(),0⟩]] 1 = true := by decide
example : checkTimedCalls (plan true).rows [[⟨false,(),0⟩]] 2 = false := by decide
example : checkTimedCalls (plan true).rows [] 1 = false := by decide
example : checkTimedCalls (plan true).rows [] 0 = true := by decide

example : checkDrained (plan false).rows (traffic 1) = true := by decide
example : checkDrained (plan false).rows (traffic 2) = false := by decide
example : checkDrained (plan true).rows [[⟨false,(),0⟩]] = false := by decide

end Schedcheck.Multicycle.TimedCallsTest
