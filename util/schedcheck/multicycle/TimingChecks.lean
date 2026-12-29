import TimingInference

/-! Small regressions for the clock solver independent of the emitted
fixture. Both methods touch the same cell at acceptance. -/
open Multicycle.Annotations Multicycle.Annotations.TimingInference Multicycle.ClockSearch
namespace Schedcheck.Multicycle.TimingChecks

def writer : Placement Bool Unit where
  names := [true,false]
  full := by decide
  sites _ := [()]
  time _ _ := ⟨0,0⟩
  phase _ := 1
  interferes _ _ _ _ := true

def clocks (f : Placement Bool Unit) (r : Requirements Bool) :=
  (f.earliest r).map fun p => (p true,p false)

def coupled (release : Nat) : Requirements Bool where
  publish x := if x then {lo := release} else {}
  requests := [⟨true,false,1,.forward,true⟩]

/-- The last event of the second method is at acceptance. To preserve
the requested order its publication must wait until +2. -/
theorem cross_method :
    clocks writer {} = some (0,0) ∧
    clocks writer (coupled 3) = some (3,2) ∧
    clocks writer (coupled 1000000) = some (1000000,999999) ∧
    clocks writer {coupled 3 with requests := [⟨false,true,-1,.reverse,true⟩]} = some (3,2) ∧
    clocks writer {coupled 3 with publish := fun x => if x then {lo := 3}
      else {hi := some 1}} = none := by decide

/-- A forbidden order can impose a strict *lower* bound on the first
cut. Asking for both such strict bounds makes a positive cycle. -/
theorem strict :
    clocks writer {requests := [⟨true,false,1,.forward,false⟩]} = some (2,0) ∧
    clocks writer {requests := [⟨true,false,1,.forward,false⟩,
      ⟨false,true,1,.forward,false⟩]} = none ∧
    clocks writer {requests := [⟨true,false,0,.joint,true⟩]} = none ∧
    clocks writer {requests := [⟨true,true,1,.forward,false⟩]} = none := by decide

def carry : Placement Bool Unit := { writer with time := fun _ _ => ⟨0,2⟩ }
def ties : Placement Bool Unit := { writer with phase := fun x => if x then 2 else 1 }

/-- The cycle alone cannot decide a tie within a clock. -/
theorem phases :
    clocks carry {} = some (1,1) ∧
    clocks carry {publish := fun _ => .atClock 0} = none ∧
    clocks ties (coupled 3) = some (3,3) ∧
    clocks ties {requests := [⟨true,false,1,.forward,false⟩]} = some (1,0) := by decide

def table := (writer.pattern (fun _ => 0)).compact writer.names 0

/-- A whole table can force propagation too. The target omits all
publication numbers. It constrains their differences. -/
theorem table_forces :
    clocks writer {coupled 3 with requests := [], exactRows := some table} = some (3,2) ∧
    clocks writer {exactRows := some []} = none := by decide

/-- Reversing the list of two dependent events within an operation
cannot be repaired by delaying that operation's publication. -/
theorem inverted :
    let f : Placement Bool Bool := {
      names := writer.names
      full := writer.full
      sites := fun _ => [true,false]
      time := fun _ j => ⟨j.toNat,0⟩
      phase := fun _ => 1
      interferes := fun _ _ _ _ => true }
    (f.earliest {}).isNone = true := by decide

/-- Two relaxation rounds must carry the first bound through both
edges, even when they appear in reverse topological order. -/
theorem chain :
    let names := List.finRange 3
    let es : List (Edge (Fin 3)) := [⟨1,2,-1⟩,⟨0,1,4⟩]
    (names.map (Edge.propagate names es (fun _ => 0))) = [0,4,3] := by decide

/-- Detailed diagnostics are explicitly bounded, and a finite bound
on printing alternatives does not affect the selected solution. -/
theorem diagnostic_limit :
    (writer.solutions (coupled 3) 1).isEmpty = true ∧
    ((writer.solutions (coupled 3) 3).map fun p => (p true,p false)) = [(3,2),(3,3)] ∧
    clocks writer (coupled 3) = some (3,2) := by decide

theorem unsupported_rows :
    let row : Interaction Bool String :=
      {lhs := [true], rhs := [false], restrictions := [.before]}
    (Horizon.Line.read? {row with phaseLag := .atCycle 0}).isNone = true ∧
    (Horizon.Line.read? {row with guard := .signal "enabled"}).isNone = true ∧
    (Horizon.Line.read? {row with lhs := [true,false]}).isNone = true := by decide

end Schedcheck.Multicycle.TimingChecks
