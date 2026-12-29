import Delay

/-!
Fixed cycle offsets for a two-child composition. Both children come with
their own validity evidence. Result transport may add delay. Publication
must enclose both native completions even when a result was available
earlier. Equal clock offsets permit a directed same-cycle handoff.
-/
namespace Multicycle.ValueFlow.Composition

structure Timing where
  result : Nat
  publish : Nat
  deriving Repr, DecidableEq

structure Layout where
  left : Nat
  right : Nat
  out : Timing
  deriving Repr, DecidableEq

def Timing.Valid (t : Timing) : Prop := t.result ≤ t.publish

structure SerialOK (a b : Timing) (l : Layout) : Prop where
  valid : l.out.Valid
  handoff : l.left + a.result ≤ l.right
  ready : l.right + b.result ≤ l.out.result
  leftDone : l.left + a.publish ≤ l.out.publish
  rightDone : l.right + b.publish ≤ l.out.publish

structure ForkOK (a b : Timing) (l : Layout) : Prop where
  valid : l.out.Valid
  leftReady : l.left + a.result ≤ l.out.result
  rightReady : l.right + b.result ≤ l.out.result
  leftDone : l.left + a.publish ≤ l.out.publish
  rightDone : l.right + b.publish ≤ l.out.publish

def checkSerial (a b : Timing) (l : Layout) : Bool :=
  decide (l.out.result ≤ l.out.publish ∧ l.left + a.result ≤ l.right ∧
    l.right + b.result ≤ l.out.result ∧ l.left + a.publish ≤ l.out.publish ∧
    l.right + b.publish ≤ l.out.publish)

def checkFork (a b : Timing) (l : Layout) : Bool :=
  decide (l.out.result ≤ l.out.publish ∧ l.left + a.result ≤ l.out.result ∧
    l.right + b.result ≤ l.out.result ∧ l.left + a.publish ≤ l.out.publish ∧
    l.right + b.publish ≤ l.out.publish)

theorem checkSerial_iff (a b : Timing) (l : Layout) :
    checkSerial a b l = true ↔ SerialOK a b l := by
  rw [checkSerial,decide_eq_true_iff]
  constructor
  · rintro ⟨v,h,r,x,y⟩; exact ⟨v,h,r,x,y⟩
  · rintro ⟨v,h,r,x,y⟩; exact ⟨v,h,r,x,y⟩

theorem checkFork_iff (a b : Timing) (l : Layout) :
    checkFork a b l = true ↔ ForkOK a b l := by
  rw [checkFork,decide_eq_true_iff]
  constructor
  · rintro ⟨v,h,r,x,y⟩; exact ⟨v,h,r,x,y⟩
  · rintro ⟨v,h,r,x,y⟩; exact ⟨v,h,r,x,y⟩

def earliestSerial (a b : Timing) : Layout :=
  let result := a.result + b.result
  ⟨0,a.result,⟨result,max result (max a.publish (a.result + b.publish))⟩⟩

def earliestFork (a b : Timing) : Layout :=
  let result := max a.result b.result
  ⟨0,0,⟨result,max result (max a.publish b.publish)⟩⟩

theorem earliestSerial_ok (a b : Timing) : SerialOK a b (earliestSerial a b) := by
  constructor <;> simp only [Timing.Valid,earliestSerial] <;> omega

theorem earliestFork_ok (a b : Timing) : ForkOK a b (earliestFork a b) := by
  constructor <;> simp only [Timing.Valid,earliestFork] <;> omega

theorem check_earliestSerial (a b : Timing) :
    checkSerial a b (earliestSerial a b) = true :=
  (checkSerial_iff _ _ _).mpr (earliestSerial_ok a b)

theorem check_earliestFork (a b : Timing) :
    checkFork a b (earliestFork a b) = true :=
  (checkFork_iff _ _ _).mpr (earliestFork_ok a b)

/-- Componentwise minimality within the stated timing constraints.
    Resource and causal restrictions may still exclude a layout. -/
def Layout.LE (x y : Layout) : Prop :=
  x.left ≤ y.left ∧ x.right ≤ y.right ∧
  x.out.result ≤ y.out.result ∧ x.out.publish ≤ y.out.publish

theorem earliestSerial_minimal (a b : Timing) (l : Layout) (h : SerialOK a b l) :
    (earliestSerial a b).LE l := by
  rcases h with ⟨v,handoff,ready,leftDone,rightDone⟩
  unfold Timing.Valid at v
  simp only [Layout.LE,earliestSerial]
  omega

theorem earliestFork_minimal (a b : Timing) (l : Layout) (h : ForkOK a b l) :
    (earliestFork a b).LE l := by
  rcases h with ⟨v,leftReady,rightReady,leftDone,rightDone⟩
  unfold Timing.Valid at v
  simp only [Layout.LE,earliestFork]
  omega

theorem early_handoff :
    earliestSerial ⟨3,4⟩ ⟨2,2⟩ = ⟨0,3,⟨5,5⟩⟩ ∧
    checkSerial ⟨3,4⟩ ⟨2,2⟩ ⟨0,3,⟨5,5⟩⟩ = true ∧
    checkSerial ⟨3,4⟩ ⟨2,2⟩ ⟨0,2,⟨5,5⟩⟩ = false ∧
    checkSerial ⟨3,4⟩ ⟨2,2⟩ ⟨0,3,⟨4,5⟩⟩ = false := by decide

theorem native_completion_retained :
    checkSerial ⟨3,7⟩ ⟨2,2⟩ ⟨0,3,⟨5,5⟩⟩ = false ∧
    earliestSerial ⟨3,7⟩ ⟨2,2⟩ = ⟨0,3,⟨5,7⟩⟩ ∧
    checkFork ⟨3,4⟩ ⟨2,7⟩ ⟨0,0,⟨3,4⟩⟩ = false ∧
    earliestFork ⟨3,4⟩ ⟨2,7⟩ = ⟨0,0,⟨3,7⟩⟩ := by decide

end Multicycle.ValueFlow.Composition
#audit_multicycle
