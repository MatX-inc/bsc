import Multicycle.ProofAudit

/-! One optional input per tick. At depth zero the connection is direct.
    Every register captures on every tick, including bubbles. -/
namespace Multicycle.ValueFlow.Delay
universe u v w
variable {α : Type u} {β : Type w} {σ : Type v}

abbrev Stream (α : Type u) := Nat → Option α

structure Device (α : Type u) (σ : Type v) where
  initial : σ
  tick : σ → Option α → Option α × σ

def Device.state (m : Device α σ) (xs : Stream α) : Nat → σ
  | 0 => m.initial
  | n+1 => (m.tick (m.state xs n) (xs n)).2

def Device.run (m : Device α σ) (xs : Stream α) : Stream α :=
  fun n => (m.tick (m.state xs n) (xs n)).1

/-- Prepend one initially invalid register. The following stage always
    receives the old value. All stages advance on the same tick. -/
def register (m : Device α σ) : Device α (Option α × σ) where
  initial := (none,m.initial)
  tick q x := let (out,next) := m.tick q.2 q.1; (out,x,next)

def Cells (α : Type u) : Nat → Type u
  | 0 => PUnit
  | d+1 => Option α × Cells α d

def chain : (d : Nat) → Device α (Cells α d)
  | 0 => ⟨PUnit.unit,fun q x => (x,q)⟩
  | d+1 => register (chain d)

def line (d : Nat) (xs : Stream α) : Stream α := (chain d).run xs

def shifted (xs : Stream α) : Stream α
  | 0 => none
  | n+1 => xs n

theorem register_state (m : Device α σ) (xs : Stream α) (n : Nat) :
    (register m).state xs n = (shifted xs n,m.state (shifted xs) n) := by
  induction n with
  | zero => rfl
  | succ n ih => rw [Device.state,ih]; rfl

@[simp] theorem line_zero (xs : Stream α) : line 0 xs = xs := rfl

theorem register_run (m : Device α σ) (xs : Stream α) :
    (register m).run xs = m.run (shifted xs) := by
  funext n
  unfold Device.run
  rw [register_state]
  rfl

theorem line_succ (d : Nat) (xs : Stream α) : line (d+1) xs = line d (shifted xs) :=
  register_run (chain d) xs

/-- Every sample has its own exact due tick independent of later inputs.
    This includes consecutive valid inputs and arbitrary runs of bubbles. -/
@[simp] theorem due (d : Nat) (xs : Stream α) (n : Nat) : line d xs (n+d) = xs n := by
  induction d generalizing xs n with
  | zero => rfl
  | succ d ih =>
    rw [line_succ,show n + (d+1) = n+1+d by omega,ih]
    rfl

theorem early (d : Nat) (xs : Stream α) (t : Nat) (h : t < d) : line d xs t = none := by
  induction d generalizing xs with
  | zero => omega
  | succ d ih =>
    rw [line_succ]
    by_cases lt : t < d
    · exact ih _ lt
    have eq : t = 0+d := by omega
    rw [eq,due]
    rfl

theorem exact_delay (d : Nat) (xs : Stream α) (t : Nat) :
    line d xs t = if d ≤ t then xs (t-d) else none := by
  split
  · rename_i h
    exact (congrArg (line d xs) (Nat.sub_add_cancel h).symm).trans (due d xs _)
  · exact early d xs t (by omega)

/-- Splitting the registers at any point preserves the whole stream. -/
theorem split (a b : Nat) (xs : Stream α) :
    line b (line a xs) = line (a+b) xs := by
  funext t
  rw [exact_delay,exact_delay (a+b)]
  by_cases h : b ≤ t
  · rw [ite_eq_left h,exact_delay]
    by_cases k : a ≤ t-b
    · rw [ite_eq_left k,ite_eq_left (show a+b ≤ t by omega),show t-b-a = t-(a+b) by omega]
    · rw [ite_eq_right k,ite_eq_right (show ¬ a+b ≤ t by omega)]
  · rw [ite_eq_right h,ite_eq_right (show ¬ a+b ≤ t by omega)]

/-- An arbitrary pure payload map commutes with the line, including a
    noninjective projection that erases proof-only invocation labels. -/
theorem map_line (f : α → β) (d : Nat) (xs : Stream α) :
    line d (fun n => (xs n).map f) = fun n => (line d xs n).map f := by
  funext n
  simp only [exact_delay]
  split <;> rfl

theorem retime (f : α → β) (a b : Nat) (xs : Stream α) :
    line b (fun n => (line a xs n).map f) = fun n => (line (a+b) xs n).map f := by
  rw [map_line,split]

/-- A length-d history followed by an all-bubble continuation. -/
def feed {d : Nat} (history : Fin d → Option α) : Stream α :=
  fun n => if h : n < d then history ⟨n,h⟩ else none

def Device.encode (m : Device α σ) (d : Nat) (history : Fin d → Option α) : σ :=
  m.state (feed history) d

/-- For the lower bound, only the d observation ticks after a fill are
    required. The environment supplies identical bubbles during this drain.
    Equal states can therefore remember different histories only if the
    required observations agree, including validity at every position. -/
theorem pending_observations (m : Device α σ) (d : Nat) (observe : α → β)
    (correct : ∀ (h : Fin d → Option α) (i : Fin d),
      (m.run (feed h) (d+i.val)).map observe = (h i).map observe)
    {x y : Fin d → Option α} (same : m.encode d x = m.encode d y) (i : Fin d) :
    (x i).map observe = (y i).map observe := by
  have tail (t : Nat) : feed x (d+t) = feed y (d+t) := by
    simp [feed, Nat.not_lt.mpr (Nat.le_add_right d t)]
  have states (t : Nat) : m.state (feed x) (d+t) = m.state (feed y) (d+t) := by
    induction t with
    | zero => exact same
    | succ t ih => rw [Nat.add_succ,Device.state,Device.state,ih,tail]
  rw [← correct,← correct]
  unfold Device.run
  rw [states,tail]

/-- When validity and the entire payload must reappear at their due ticks,
    the state after d ticks distinguishes every d-tick input history.
    Proof-only labels need not be stored when the client erases them. -/
theorem history_injective (m : Device α σ) (d : Nat)
    (correct : ∀ xs n, m.run xs (n+d) = xs n) : Function.Injective (m.encode d) := by
  intro x y same
  funext i
  have test (h : Fin d → Option α) (j : Fin d) :
      (m.run (feed h) (d+j.val)).map id = (h j).map id := by
    rw [Nat.add_comm,correct]
    simp [feed,j.isLt]
  simpa using pending_observations m d id test same i

/-- Even with no payload bits, one validity bit cannot realize an
    arbitrary bubble pattern at depth two or more. -/
theorem one_bit_impossible (m : Device Unit Bool) (d : Nat) (long : 2 ≤ d) :
    ¬ (∀ xs n, m.run xs (n+d) = xs n) := by
  intro correct
  have inj := history_injective m d correct
  let quiet : Fin d → Option Unit := fun _ => none
  let full : Fin d → Option Unit := fun _ => some ()
  let pulse : Fin d → Option Unit := fun i => if i.val = 0 then some () else none
  have a : m.encode d quiet ≠ m.encode d full := by
    intro e
    have clash := congrFun (inj e) ⟨0,by omega⟩
    simp [quiet,full] at clash
  have b : m.encode d quiet ≠ m.encode d pulse := by
    intro e
    have clash := congrFun (inj e) ⟨0,by omega⟩
    simp [quiet,pulse] at clash
  have c : m.encode d full ≠ m.encode d pulse := by
    intro e
    have clash := congrFun (inj e) ⟨1,by omega⟩
    simp [full,pulse] at clash
  cases h : m.encode d quiet <;> cases k : m.encode d full <;>
    cases l : m.encode d pulse <;> simp [h,k,l] at a b c

end Multicycle.ValueFlow.Delay
#audit_multicycle
