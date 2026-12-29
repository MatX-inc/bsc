import MkPair
import SchedcheckMulticycle

/-!
MkPair is the unmodified schedcheck output in bsc's regression suite.
Method numbers in its exported interface are total=0, copy=1, put=2.
This file tests the generated table and consumes its actual Built proof.
-/
open Modular Emit Multicycle.ValueFlow Multicycle.ValueFlow.Composition
namespace Schedcheck.Multicycle.GeneratedPair

-- Resolve the emitted interface once. Call sites use method names.
abbrev total : MkPair.X.M := 0
abbrev copy : MkPair.X.M := 1
abbrev put : MkPair.X.M := 2

/-- Static register ports for this emitted module. A port belongs to
an instance, so equal method numbers on two registers remain distinct. -/
abbrev Port := Σ j : MkPair.I, (MkPair.CI j).M

/-- Keep exactly the emitted sites. A padded entry of an empty
step must never turn into a register read. -/
def emitted (s : MkPair.St) : List Port :=
  let k := MkPair.tix s
  (List.range (MkPair.kR k)).map fun i => (MkPair.keyT.get k).get i

def ports (m : MkPair.X.M) := emitted (.inl m)

def reads (m : MkPair.X.M) : List (Fin 2) :=
  (ports m).filterMap fun
    | ⟨⟨.reg,i⟩,.rd _⟩ => some i
    | ⟨⟨.reg,_⟩,.wr _⟩ => none

def writes (m : MkPair.X.M) : List (Fin 2) :=
  (ports m).filterMap fun
    | ⟨⟨.reg,_⟩,.rd _⟩ => none
    | ⟨⟨.reg,i⟩,.wr _⟩ => some i

theorem emitted_eq {V : Type} (ops : MkPair.Ops V) (E : EqC V) (s : MkPair.St) :
    MkPair.fp ops E s = emitted s := by
  rcases s with m | r
  · have all : m = total ∨ m = copy ∨ m = put := by revert m; decide
    rcases all with rfl | rfl | rfl <;> rfl
  · have zero : r = 0 := by revert r; decide
    subst r
    rfl

theorem footprints {V : Type} (ops : MkPair.Ops V) (E : EqC V) (m : MkPair.X.M) :
    MkPair.fp ops E (.inl m) = ports m := emitted_eq ops E (.inl m)

/-- Coverage of actual calls comes from the generated proof. A
static port need not be called every time the method executes. -/
theorem calls_in_footprint {V : Type} (ops : MkPair.Ops V) (E : EqC V)
    (u : MkPair.St → Nat → V) (oc : MkPair.OC V) (w : Wires MkPair.X.M V) (m : MkPair.X.M) :
    ∀ c ∈ trS (MkPair.P ops E u) oc w (.inl m), (⟨c.1,c.2.1⟩ : Port) ∈ ports m := by
  rw [← footprints ops E m]
  exact MkPair.fpOk ops E u oc w (.inl m)

/-- The client chooses the two operation bodies and their argument
wiring. Both read at acceptance. The delayed put has one free clock
in the implementation span, and the immediate put is fixed.
Read and write use phases 0 and 1. The default cut follows both. -/
def template (V : Type) (last : Nat) :
    TimingProgram MkPair.X Bool Bool (Fin 2) V V (Fin (last+1)) (last+1) where
  names := [true,false]
  full := by decide
  methods := [total,copy,put]
  mandatory := by intro _ h; contradiction
  sites _ := [false,true]
  child late write := if write then put else if late then total else copy
  argument _ _ := id
  access m := ⟨reads m,writes m⟩
  clock k late write := if late && write then k else 0
  phase _ write := write.toNat

/-- Three clocks suffice for the example. PairTiming.complete proves
that extending the span cannot uncover another solution. -/
abbrev program (V : Type) := template V 2

/-- The original two-cycle witness, retained as a regression case. -/
def plan (V : Type) := (program V).schedule 2

def two (t : Nat) : Launches Bool Bool := [[⟨true,false,0⟩],[⟨false,true,t⟩]]

-- Clock 1 is usable while the first operation is pending.
example : checkTimedCalls (plan Bool).rows (two 1) 3 = true := by decide
-- At clock 2 put conflicts with put. A prefix ending before it cannot detect this.
example : checkTimedCalls (plan Bool).rows (two 2) 2 = true := by decide
example : checkTimedCalls (plan Bool).rows (two 2) 3 = false := by decide
-- Same two requests in opposite order. No duplicated action port at clock zero.
example : checkTimedCalls (plan Bool).rows (two 0) 3 = true := by decide
example : checkTimedCalls (plan Bool).rows (two 0).reverse 3 = false := by decide

/-- Keep all emitted operator and solver premises. The extra local relation
to the original operation is explicit. The generated obligation alone
does not prove that a delayed put implements any given source rule. -/
theorem compiled {V A B S : Type} [Inhabited V] [DecidableEq V]
    (ops : MkPair.Ops V) (E : EqC V) (hy : MkPair.Hyps ops E)
    (lv : MkPair.Leaves V ops.toB) (sub : MkPair.Subs V)
    {f : Spec A B S} (supplier : Certified f)
    (b : Binding (MkPair.modU ops E lv sub) (Option A) (Pins B))
    (r : b.Refinement (controller supplier))
    {n : Nat} {owners : Launches Bool V}
    (run : (plan V).Run (MkPair.modU ops E lv sub) owners n)
    (checked : checkTimedCalls (plan V).rows owners n = true)
    (xs : Delay.Stream A) (ys : Nat → Pins B) (init : run.state 0 = b.init)
    (connected : ∀ k : Fin n, b.connect (xs k)
      ⟨(plan V).groupsAt owners k.val,run.wires k⟩ (run.outputs k) (ys k)) :
    ∃ full, Agreement supplier xs full ∧ ∀ k < n, ys k = full k :=
  checked_prefix (plan V) (MkPair.built ops E hy lv sub) run checked supplier r xs ys init connected

end Schedcheck.Multicycle.GeneratedPair
