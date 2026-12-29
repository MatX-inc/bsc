import Atomic
import Admission

/-!
A component has explicit private state. Its combinational transition sees
the current input and the pre-clock state. The interpreter and composition
operators do not inspect future inputs. The type alone imposes no bound
on the representation of an arbitrary supplied component's private state.
-/
namespace Multicycle.ValueFlow.Composition

structure Circuit (I O : Type) where
  State : Type
  init : State
  tick : State → I → O × State

namespace Circuit
variable {I O T A B S : Type}

def state (c : Circuit I O) (xs : Nat → I) : Nat → c.State
  | 0 => c.init
  | t+1 => (c.tick (state c xs t) (xs t)).2

def run (c : Circuit I O) (xs : Nat → I) : Nat → O :=
  fun t => (c.tick (c.state xs t) (xs t)).1

theorem state_causal (c : Circuit I O) (xs ys : Nat → I) (t : Nat)
    (same : ∀ i, i < t → xs i = ys i) : c.state xs t = c.state ys t := by
  induction t with
  | zero => rfl
  | succ t ih =>
    rw [state,state,ih (fun i h => same i (by omega)),same t (by omega)]

theorem run_causal (c : Circuit I O) (xs ys : Nat → I) (t : Nat)
    (same : ∀ i, i ≤ t → xs i = ys i) : c.run xs t = c.run ys t := by
  rw [run,run,state_causal c xs ys t (fun i h => same i (by omega)),same t (by omega)]

def arr (f : I → O) : Circuit I O where
  State := Unit
  init := ()
  tick _ x := (f x,())

@[simp] theorem run_arr (f : I → O) (xs : Nat → I) :
    (arr f).run xs = fun t => f (xs t) := rfl

def thenC (f : Circuit I O) (g : Circuit O T) : Circuit I T where
  State := f.State × g.State
  init := (f.init,g.init)
  tick st x :=
    let (y,s') := f.tick st.1 x
    let (z,t') := g.tick st.2 y
    (z,(s',t'))

theorem state_thenC (f : Circuit I O) (g : Circuit O T) (xs : Nat → I) (t : Nat) :
    (f.thenC g).state xs t = (f.state xs t,g.state (f.run xs) t) := by
  induction t with
  | zero => rfl
  | succ t ih =>
    rw [state,ih,state,state]
    rfl

@[simp] theorem run_thenC (f : Circuit I O) (g : Circuit O T) (xs : Nat → I) :
    (f.thenC g).run xs = g.run (f.run xs) := by
  funext t
  rw [run,state_thenC]
  rfl

def both (f : Circuit I O) (g : Circuit I T) : Circuit I (O × T) where
  State := f.State × g.State
  init := (f.init,g.init)
  tick st x :=
    let (y,s') := f.tick st.1 x
    let (z,t') := g.tick st.2 x
    ((y,z),(s',t'))

theorem state_both (f : Circuit I O) (g : Circuit I T) (xs : Nat → I) (t : Nat) :
    (f.both g).state xs t = (f.state xs t,g.state xs t) := by
  induction t with
  | zero => rfl
  | succ t ih =>
    rw [state,ih,state,state]
    rfl

@[simp] theorem run_both (f : Circuit I O) (g : Circuit I T) (xs : Nat → I) :
    (f.both g).run xs = fun t => (f.run xs t,g.run xs t) := by
  funext t
  rw [run,state_both]
  rfl

/-- A fixed chain of optional registers, including a direct depth-zero path. -/
def line (A : Type) (d : Nat) : Circuit (Option A) (Option A) where
  State := Delay.Cells A d
  init := (Delay.chain d).initial
  tick := (Delay.chain d).tick

theorem state_line (A : Type) (d : Nat) (xs : Delay.Stream A) (t : Nat) :
    (line A d).state xs t = (Delay.chain d).state xs t := by
  induction t with
  | zero => rfl
  | succ t ih => rw [state,ih,Delay.Device.state]; rfl

@[simp] theorem run_line (A : Type) (d : Nat) (xs : Delay.Stream A) :
    (line A d).run xs = Delay.line d xs := by
  funext t
  rw [run,state_line]
  rfl

/-- Only the admitted input advances the logical register state. -/
def reg (f : Spec A B S) : Circuit (Option A) (Option B) where
  State := S
  init := f.init
  tick s x := match x with
    | none => (none,s)
    | some a =>
      let (y,s') := f.step s a
      (some y,s')

theorem state_reg (f : Spec A B S) (xs : Delay.Stream A) (t : Nat) :
    (reg f).state xs t = f.state xs t := by
  induction t with
  | zero => rfl
  | succ t ih =>
    rw [state,ih,Spec.state]
    cases xs t <;> rfl

@[simp] theorem run_reg (f : Spec A B S) (xs : Delay.Stream A) :
    (reg f).run xs = f.run xs := by
  funext t
  rw [run,state_reg,run_at]
  cases xs t <;> rfl

/-- Store accepted inputs in the bounded history. An unaccepted request
    inserts a bubble even when the original offer was present. -/
def selector (g : Gate A) : Circuit (Option A) (Option A) where
  State := History g
  init := fun _ => none
  tick h x :=
    let accepted := x.filter (allows g h)
    (accepted,remember g h accepted)

theorem state_selector (g : Gate A) (xs : Delay.Stream A) (t : Nat) :
    (selector g).state xs t = history g xs t := by
  induction t with
  | zero => rfl
  | succ t ih => rw [state,ih,history]; rfl

@[simp] theorem run_selector (g : Gate A) (xs : Delay.Stream A) :
    (selector g).run xs = grant g xs := by
  funext t
  rw [run,state_selector]
  rfl

end Circuit
end Multicycle.ValueFlow.Composition
#audit_multicycle
