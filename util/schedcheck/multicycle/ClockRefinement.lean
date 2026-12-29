import Schedcheck
import Circuit

/-!
A binding wires a schedcheck module to a selected clocked machine. The
module's state can have an entirely different representation. No check
of readiness, assertions or source behavior filters the physical runs.
-/
open Multicycle.Schedcheck Multicycle.ValueFlow.Composition
namespace Schedcheck.Multicycle

variable {V I O : Type} {X : Modular.Iface} {m : Modular.ModuleU V X}

/-- Only the solver for the wiring sees the physical buses. The relation
cannot inspect hidden state, an arbitrary future input or a skipped value. -/
structure Binding (m : Modular.ModuleU V X) (I O : Type) where
  init : m.S
  connect : I → Input X V → Modular.Outs X.M V → O → Prop

namespace Binding

variable (b : Binding m I O)

def Tick (s : m.S) (i : I) (y : O) (t : m.S) : Prop :=
  ∃ p o g, b.connect i p o y ∧ m.hw s p.wires o t g

def Run (xs : Nat → I) (ys : Nat → O) (states : Nat → m.S) : Prop :=
  states 0 = b.init ∧ ∀ n, b.Tick (states n) (xs n) (ys n) (states (n+1))

/-- A local invariant and serial-step proof. It can be used with an
independently checked finite phase table, or a total supplier below. -/
structure Refinement (c : Circuit I O) where
  rel : m.S → c.State → Prop
  start : rel b.init c.init
  advance : ∀ {s a i y p o t}, rel s a → b.connect i p o.ports y →
    serialFamily m p s o t →
    y = (c.tick a i).1 ∧ rel t (c.tick a i).2

/-- For an unrestricted offer stream, account for every physically
possible response and show a response always exists. Rejection of an
offer, if allowed, is an observed response in O. -/
structure Service {c : Circuit I O} (r : b.Refinement c) : Prop where
  total : ∀ {s a}, r.rel s a → ∀ i, ∃ y t, b.Tick s i y t
  valid : ∀ {s a i p o y t g}, r.rel s a → b.connect i p o y →
    m.hw s p.wires o t g →
      m.clean s = s ∧ Modular.Legal X.ann p.groups ∧
      Modular.Drives X.ann p.wires p.groups ∧ m.ok g ∧
      ∀ k ∈ p.groups.flatten, X.ann.alwaysRdy k.1 = false → o.rdy k.1 = true

variable {b} {c : Circuit I O} (r : b.Refinement c)

theorem Refinement.step (built : Modular.Built X m) (service : b.Service r)
    {s a i y t} (rel : r.rel s a) (tick : b.Tick s i y t) :
    y = (c.tick a i).1 ∧ r.rel t (c.tick a i).2 := by
  obtain ⟨p,o,g,connect,hw⟩ := tick
  obtain ⟨clean,legal,drives,ok,ready⟩ := service.valid rel connect hw
  have raw : hardware m.hwm p s ⟨o,m.trc g⟩ t :=
    ⟨g,clean,legal,drives,hw,ok,ready,fun _ => rfl⟩
  obtain ⟨_,serial,rfl⟩ := family_simulates m built.realizes _ _ _ _ _ rfl raw
  exact r.advance rel connect serial

/-- A finite prefix may end with any number of owners still in flight. -/
theorem Refinement.prefix (built : Modular.Built X m) (service : b.Service r)
    (xs : Nat → I) (ys : Nat → O) (states : Nat → m.S)
    (n : Nat) (init : states 0 = b.init)
    (steps : ∀ k < n, b.Tick (states k) (xs k) (ys k) (states (k+1))) :
    r.rel (states n) (c.state xs n) ∧ ∀ k < n, ys k = c.run xs k := by
  induction n with
  | zero => exact ⟨init.symm ▸ r.start,by simp⟩
  | succ n ih =>
    obtain ⟨prev,earlier⟩ := ih fun k h => steps k (by omega)
    obtain ⟨out,next⟩ := r.step built service prev (steps n (by omega))
    refine ⟨next,fun k h => ?_⟩
    by_cases eq : k = n
    · exact eq.symm ▸ out
    · exact earlier k (by omega)

theorem Refinement.matches (built : Modular.Built X m) (service : b.Service r)
    {xs ys states} (run : b.Run xs ys states) : ys = c.run xs := by
  funext k
  exact (r.prefix built service xs ys states (k+1) run.1
    (fun i _ => run.2 i)).2 k (Nat.lt_succ_self _)

/-- Progress for every input stream is a consequence of local service.
The existential schedule here chooses physical witnesses, never a
different specialization for each input stream. -/
theorem Refinement.progress (built : Modular.Built X m) (service : b.Service r)
    (xs : Nat → I) : ∃ states, b.Run xs (c.run xs) states := by
  let Good := fun n => {s : m.S // r.rel s (c.state xs n)}
  have step : ∀ n (s : Good n), ∃ t : Good (n+1), b.Tick s.val (xs n) (c.run xs n) t.val := by
    intro n s
    obtain ⟨y,t,tick⟩ := service.total s.property (xs n)
    obtain ⟨result,next⟩ := r.step built service s.property tick
    change y = c.run xs n at result
    exact ⟨⟨t,next⟩,result ▸ tick⟩
  let path : ∀ n, Good n := Nat.rec (motive := Good) ⟨b.init,r.start⟩
    (fun n s => (step n s).choose)
  exact ⟨fun n => (path n).val,rfl,fun n => (step n (path n)).choose_spec⟩

end Binding
end Schedcheck.Multicycle
