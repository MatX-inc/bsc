import Boundary

/-!
An opaque synchronous memory with one obligatory read and one optional
full-word write in the same transaction. A collision returns the old word.
Each physical grant can make a related request unavailable on the next
clock. The last-grant register is private to the physical implementation.
-/
namespace Multicycle.ValueFlow.Composition.RigidMemory
open Delay

variable {Addr Data K : Type}
abbrev Request (Addr Data : Type) := Addr × Option (Addr × Data)
abbrev Conflict (Addr Data : Type) := Request Addr Data → Request Addr Data → Bool

/-- An example fixed restriction. No bank touched by either operation
    may be touched by the next transaction on the next clock. -/
def sameBank [DecidableEq K] (bank : Addr → K) : Conflict Addr Data :=
  let banks (x : Request Addr Data) := bank x.1 :: (x.2.map (fun w => bank w.1)).toList
  fun x y => (banks x).any fun i => (banks y).any fun j => decide (i = j)

def gate (conflict : Conflict Addr Data) : Gate (Request Addr Data) :=
  ⟨fun _ => true,1,fun _ => conflict⟩

structure Physical (Addr Data : Type) where
  ram : Addr → Data
  lastGrant : Option (Request Addr Data)

def denied (conflict : Conflict Addr Data) (last now : Option (Request Addr Data)) : Bool :=
  match last,now with
  | some x,some y => conflict x y
  | _,_ => false

variable [DecidableEq Addr] (seed : Addr → Data) (conflict : Conflict Addr Data)

def spec : Spec (Request Addr Data) Data (Addr → Data) where
  init := seed
  step m x := (m x.1,fun i => match x.2 with
    | none => m i
    | some (j,v) => if i = j then v else m i)

/-- This port actually refuses an illegal request. Only a granted
    request changes RAM. The read tap is before the write. -/
def port : Circuit (Option (Request Addr Data)) (Option Data) where
  State := Physical Addr Data
  init := ⟨seed,none⟩
  tick st now :=
    if denied conflict st.lastGrant now then (none,⟨st.ram,none⟩)
    else match now with
    | none => (none,⟨st.ram,none⟩)
    | some (i,wr) =>
      let ram := match wr with
        | none => st.ram
        | some (j,v) => fun k => if j = k then v else st.ram k
      (some (st.ram i),⟨ram,now⟩)

variable (xs : Stream (Request Addr Data))

def prior : Nat → Option (Request Addr Data)
  | 0 => none
  | t+1 => xs t

omit [DecidableEq Addr] in
theorem permitted (ok : Legal (gate conflict) xs) (t : Nat) :
    denied conflict (prior xs t) (xs t) = false := by
  cases t with
  | zero => rfl
  | succ t =>
    rw [prior]
    cases h : xs t with
    | none => rfl
    | some x =>
      cases k : xs (t+1) with
      | none => rfl
      | some y => exact ok.2 t (t+1) x y (by omega) h k (by change _ ≤ 1; omega)

/-- Relate the richer private state to the logical memory and the
    accepted history. No assumption about the result of a refusal. -/
theorem state_eq (ok : Legal (gate conflict) xs) (t : Nat) :
    (port seed conflict).state xs t =
      (⟨(spec seed).state xs t,prior xs t⟩ : Physical Addr Data) := by
  induction t with
  | zero => rfl
  | succ t ih =>
    rw [Circuit.state,ih,Spec.state,prior]
    have allow := permitted conflict xs ok t
    cases e : xs t with
    | none => simp [port,e] at allow ⊢
    | some x =>
      rcases x with ⟨i,_ | ⟨j,v⟩⟩ <;>
        simp only [e] at allow <;> simp [port,allow,spec]
      funext q
      by_cases hit : j = q
      · subst j; rfl
      · simp only [ite_eq_right hit,ite_eq_right (Ne.symm hit)]

theorem no_denial (ok : Legal (gate conflict) xs) (t : Nat) :
    denied conflict ((port seed conflict).state xs t).lastGrant (xs t) = false := by
  rw [state_eq seed conflict xs ok]
  exact permitted conflict xs ok t

theorem port_correct (ok : Legal (gate conflict) xs) :
    (port seed conflict).run xs = (spec seed).run xs := by
  funext t
  rw [Circuit.run,state_eq seed conflict xs ok,run_at]
  have allow := permitted conflict xs ok t
  cases e : xs t <;> simp only [e] at allow <;> simp [port,allow,spec]

def implementation (tm : Timing) : Realization (Request Addr Data) Data where
  machine := wrap tm ((port seed conflict).thenC (Circuit.line Data tm.result))
  obligations offers := 0 < tm.result ∧ tm.Valid ∧
    ∀ t, denied conflict ((port seed conflict).state offers t).lastGrant (offers t) = false

/-- Delay and the result/completion distinction belong to the supplier.
    The parent can consume this interface without seeing the array. -/
def certify (tm : Timing) (positive : 0 < tm.result) (valid : tm.Valid) :
    Certified (spec seed) where
  ann := ⟨gate conflict,tm⟩
  hw := implementation seed conflict tm
  valid := valid
  safe := fun offers legal => ⟨positive,valid,no_denial seed conflict offers legal⟩
  correct := by
    intro offers legal
    apply wrap_correct
    rw [Circuit.run_thenC,Circuit.run_line,port_correct seed conflict offers legal]

/-- A reusable per-address reply bound for a downstream prediction gate.
    Only initialization and the admitted writes need preserve the range. -/
theorem range (possible : Addr → List Data) (initial : ∀ q, seed q ∈ possible q)
    (writes : ∀ t x q v, xs t = some x → x.2 = some (q,v) → v ∈ possible q)
    (t : Nat) (x : Request Addr Data) (_launch : xs t = some x) :
    ((spec seed).step ((spec seed).state xs t) x).1 ∈ possible x.1 := by
  have inv (n : Nat) (q : Addr) : (spec seed).state xs n q ∈ possible q := by
    induction n with
    | zero => exact initial q
    | succ n ih =>
      rw [Spec.state]
      cases e : xs n with
      | none => exact ih
      | some a =>
        rcases a with ⟨i,_ | ⟨j,v⟩⟩
        · exact ih
        · by_cases hit : q = j
          · subst j
            simpa [spec] using writes _ _ q v e rfl
          · simpa [spec,hit] using ih
  exact inv t x.1

end Multicycle.ValueFlow.Composition.RigidMemory
#audit_multicycle
