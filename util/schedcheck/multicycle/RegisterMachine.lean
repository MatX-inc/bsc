import ClockRefinement
import RegisterTick

/-!
A reference realization of a Mealy machine. The register's read result
feeds the supplied transition, and the transition drives the write bus.
The state type is abstract. This gives a semantics for storage, without
requiring a bit-level representation of the whole state or a new compiler.
-/
open Multicycle.ValueFlow.Composition Modular
namespace Schedcheck.Multicycle.RegisterMachine
open RegisterTick

variable {I O : Type} (c : Circuit I O)

abbrev chip := (Reg (V := c.State)).toU

def binding : Binding (chip c) I O :=
  letI : Inhabited c.State := ⟨c.init⟩
  { init := c.init
    connect := fun i p o y =>
      let v := c.tick (o.ret Reg.read) i
      p = ⟨calls v.2,wires v.2⟩ ∧ y = v.1 }

def refinement : (binding c).Refinement c where
  rel := Eq
  start := rfl
  advance := by
    letI : Inhabited c.State := ⟨c.init⟩
    intro s a i y p o t same conn step
    subst a
    obtain ⟨rfl,rfl⟩ := conn
    obtain ⟨order,groups,all⟩ := step
    obtain ⟨fin,exec,clean,_⟩ := all ()
    obtain ⟨rd,wr⟩ := RegisterTick.serial groups exec clean
    exact ⟨congrArg (fun old => (c.tick old i).1) rd,
      wr.trans (congrArg (fun old => (c.tick old i).2) rd)⟩

theorem service : (binding c).Service (refinement c) := by
  letI : Inhabited c.State := ⟨c.init⟩
  constructor
  · intro s _ _ i
    obtain ⟨o,t,g,hw,_⟩ := exists_step s (c.tick s i).2
    have rd : o.ret Reg.read = s := hw.1 0
    refine ⟨(c.tick s i).1,t,⟨calls (c.tick s i).2,wires (c.tick s i).2⟩,o,g,?_,hw⟩
    simp only [binding,rd,and_self]
  · intro s a i p o y t g _ conn _
    obtain ⟨rfl,rfl⟩ := conn
    exact ⟨rfl,legal _,drives _,trivial,ready _ _⟩

theorem exact_run (xs : Nat → I) (ys : Nat → O) :
    (∃ states, (binding c).Run xs ys states) ↔ ys = c.run xs := by
  constructor
  · rintro ⟨states,h⟩
    exact (refinement c).matches built (service c) h
  · rintro rfl
    exact (refinement c).progress built (service c) xs

end Schedcheck.Multicycle.RegisterMachine
