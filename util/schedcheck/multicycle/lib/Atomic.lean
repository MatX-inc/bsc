import Delay

/-!
A logical step receives one accepted argument and one pre-state. It
returns a result and the next state together. The two compositions below
own disjoint component states. Data may flow from one expression to the
next within a single step. Neither component rereads an updated state.
-/
namespace Multicycle.ValueFlow.Composition

variable {A B C S T : Type}

structure Spec (A B S : Type) where
  init : S
  step : S → A → B × S

/-- State immediately before tick t. An absent invocation has no effect. -/
def Spec.state (f : Spec A B S) (xs : Delay.Stream A) : Nat → S
  | 0 => f.init
  | t+1 => match xs t with
    | none => f.state xs t
    | some x => (f.step (f.state xs t) x).2

def Spec.run (f : Spec A B S) (xs : Delay.Stream A) : Delay.Stream B :=
  fun t => (xs t).map (fun x => (f.step (f.state xs t) x).1)

theorem run_at (f : Spec A B S) (xs : Delay.Stream A) (t : Nat) :
    f.run xs t = (xs t).map (fun x => (f.step (f.state xs t) x).1) := rfl

/-- Delaying every launch leaves the initial state during fill and
    preserves exactly the original prefix thereafter. -/
theorem state_delay (f : Spec A B S) (xs : Delay.Stream A) (d t : Nat) :
    f.state (Delay.line d xs) t = f.state xs (t-d) := by
  induction t with
  | zero => simp [Spec.state]
  | succ t ih =>
    rw [Spec.state,ih,Delay.exact_delay]
    by_cases h : d ≤ t
    · rw [ite_eq_left h,show t+1-d = (t-d)+1 by omega,Spec.state]
    · rw [ite_eq_right h,show t+1-d = 0 by omega,show t-d = 0 by omega]

theorem run_delay (f : Spec A B S) (xs : Delay.Stream A) (d : Nat) :
    f.run (Delay.line d xs) = Delay.line d (f.run xs) := by
  funext t
  rw [run_at,state_delay,Delay.exact_delay,Delay.exact_delay]
  split <;> rfl

/-- One atomic update with a pure dependency through the first result. -/
def Spec.seq (f : Spec A B S) (g : Spec B C T) : Spec A C (S × T) where
  init := (f.init,g.init)
  step st x :=
    let (y,s') := f.step st.1 x
    let (z,t') := g.step st.2 y
    (z,(s',t'))

theorem state_seq (f : Spec A B S) (g : Spec B C T) (xs : Delay.Stream A) (t : Nat) :
    (f.seq g).state xs t = (f.state xs t,g.state (f.run xs) t) := by
  induction t with
  | zero => rfl
  | succ t ih =>
    rw [Spec.state,ih,Spec.state,Spec.state,run_at]
    cases xs t <;> rfl

theorem run_seq (f : Spec A B S) (g : Spec B C T) (xs : Delay.Stream A) :
    (f.seq g).run xs = g.run (f.run xs) := by
  funext t
  rw [run_at,state_seq,run_at,run_at]
  cases xs t <;> rfl

/-- One invocation updates both components from their respective old states. -/
def Spec.fork (f : Spec A B S) (g : Spec A C T) : Spec A (B × C) (S × T) where
  init := (f.init,g.init)
  step st x :=
    let (y,s') := f.step st.1 x
    let (z,t') := g.step st.2 x
    ((y,z),(s',t'))

def zipStream (xs : Delay.Stream B) (ys : Delay.Stream C) : Delay.Stream (B × C) :=
  fun t => (xs t).bind (fun x => (ys t).map (fun y => (x,y)))

theorem state_fork (f : Spec A B S) (g : Spec A C T) (xs : Delay.Stream A) (t : Nat) :
    (f.fork g).state xs t = (f.state xs t,g.state xs t) := by
  induction t with
  | zero => rfl
  | succ t ih =>
    rw [Spec.state,ih,Spec.state,Spec.state]
    cases xs t <;> rfl

theorem run_fork (f : Spec A B S) (g : Spec A C T) (xs : Delay.Stream A) :
    (f.fork g).run xs = zipStream (f.run xs) (g.run xs) := by
  funext t
  unfold zipStream
  rw [run_at,state_fork,run_at,run_at]
  cases xs t <;> rfl

theorem zip_delay (xs : Delay.Stream B) (ys : Delay.Stream C) (d : Nat) :
    zipStream (Delay.line d xs) (Delay.line d ys) = Delay.line d (zipStream xs ys) := by
  funext t
  unfold zipStream
  rw [Delay.exact_delay,Delay.exact_delay,Delay.exact_delay]
  split <;> rfl

end Multicycle.ValueFlow.Composition
#audit_multicycle
