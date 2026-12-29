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

def reads (m : MkPair.X.M) : List (Fin 2) :=
  if m = total then [0,1] else if m = copy then [0] else []

def writes (m : MkPair.X.M) : List (Fin 2) :=
  if m = copy then [1] else if m = put then [0] else []

def ports (m : MkPair.X.M) : List Port :=
  (reads m).map (fun i => ⟨MkPair.iReg i, Reg.read⟩) ++
  (writes m).map (fun i => ⟨MkPair.iReg i, Reg.write⟩)

theorem footprints {V : Type} (ops : MkPair.Ops V) (E : EqC V) (m : MkPair.X.M) :
    MkPair.fp ops E (.inl m) = ports m := by
  have all : m = total ∨ m = copy ∨ m = put := by revert m; decide
  rcases all with rfl | rfl | rfl <;> rfl

/-- Coverage of actual calls comes from the generated proof. A
static port need not be called every time the method executes. -/
theorem calls_in_footprint {V : Type} (ops : MkPair.Ops V) (E : EqC V)
    (u : MkPair.St → Nat → V) (oc : MkPair.OC V) (w : Wires MkPair.X.M V) (m : MkPair.X.M) :
    ∀ c ∈ trS (MkPair.P ops E u) oc w (.inl m), (⟨c.1,c.2.1⟩ : Port) ∈ ports m := by
  rw [← footprints ops E m]
  exact MkPair.fpOk ops E u oc w (.inl m)

/-- A selected placement. The first operation reads total and writes put
two clocks later. The other operation uses copy then put immediately. -/
def plan (V : Type) : PhaseSchedule MkPair.X Bool V V 3 where
  body late := if late then [⟨0,(total,id)⟩,⟨2,(put,id)⟩] else [⟨0,(copy,id)⟩,⟨0,(put,id)⟩]
  methods := [total,copy,put]
  mandatory := by intro _ h; contradiction
  keys := [(false,0),(false,1),(false,2),(true,0),(true,1),(true,2)]
  full := by rintro ⟨m,k⟩; cases m <;> revert k <;> decide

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
