import Boundary
import Prediction

/-!
A parent calls each participating child once per owner through an
independent instance. The second input in a serial composition is the
physical final value of the first child. It may arrive before the first
child finishes. All inputs and effects remain private to the same owner.
-/
namespace Multicycle.ValueFlow.Composition
open Delay
variable {A B C S T : Type} {f : Spec A B S} {g : Spec B C T}

/-- An admission summary for the deferred call. Its check can use the
    original argument only, never the future physical output. -/
structure Promise (f : Spec A B S) (left : Gate A) (right : Gate B) where
  require : Gate A
  sufficient : ∀ xs, Legal left xs → Legal require xs → Legal right (f.run xs)

/-- A finite public guarantee gives a computable sufficient condition.
    A supplier can establish it under its reachable-state invariant. -/
def predict (p : Certified f) (q : Certified g) (possible : A → List B)
    (covers : ∀ xs, Legal p.ann.gate xs → Covered possible xs (f.run xs)) :
    Promise f p.ann.gate q.ann.gate where
  require := q.ann.gate.predict possible
  sufficient xs ok offered := (prediction_exact _ _ _).mp offered _ (covers xs ok)

def unguarded (p : Certified f) (q : Certified g) (free : q.ann.gate = Gate.free) :
    Promise f p.ann.gate q.ann.gate where
  require := Gate.free
  sufficient xs _ _ := by rw [free]; exact free_legal _

/-- Witnessed events of an enclosed child at its actual invocation cuts.
    This includes completion, even if nobody reads the reply. -/
def Invoked (p : Certified f) (xs : Stream A) : Prop :=
  Legal p.ann.gate xs ∧ p.hw.obligations xs ∧
  ∀ t, (p.hw.machine.run xs t).accepted = (xs t).isSome ∧
    (p.hw.machine.run xs t).done = (line p.ann.time.publish xs t).isSome

theorem invoked (p : Certified f) (xs : Stream A) (ok : Legal p.ann.gate xs) :
    Invoked p xs := by
  refine ⟨ok,p.safe _ ok,?_⟩
  rw [p.correct _ ok]
  exact fun _ => ⟨rfl,rfl⟩

/-- Use the child's result port and pad only the distance remaining
    between its production and the consumer's sample. -/
def reach (p : Certified f) (start target : Nat) : Circuit (Option A) (Option B) :=
  ((Circuit.line A start).thenC p.hw.values).thenC
    (Circuit.line B (target - (start + p.ann.time.result)))

theorem reach_eq (p : Certified f) (xs : Stream A) (start target : Nat)
    (fit : start + p.ann.time.result ≤ target) (ok : Legal p.ann.gate xs) :
    (reach p start target).run xs = line target (f.run xs) := by
  simp only [reach,Circuit.run_thenC,Circuit.run_line]
  rw [values_correct p _ (legal_delay _ _ start ok),run_delay,Delay.split,
      Delay.split,← Nat.add_assoc,Nat.add_sub_of_le fit]

variable (p : Certified f) (q : Certified g) (l : Layout)
  (link : Promise f p.ann.gate q.ann.gate)

/-- Actual serial circuit. The physical path imposes the intra-clock
    direction when the handoff has zero added cycles. -/
def serialHW : Realization A C where
  machine := wrap l.out (((reach p l.left l.right).thenC q.hw.values).thenC
    (Circuit.line C (l.out.result - (l.right + q.ann.time.result))))
  obligations xs :=
    SerialOK p.ann.time q.ann.time l ∧
    Invoked p (line l.left xs) ∧
    Invoked q ((reach p l.left l.right).run xs)

def serial (fit : SerialOK p.ann.time q.ann.time l) : Certified (f.seq g) where
  ann := ⟨p.ann.gate.meet link.require,l.out⟩
  hw := serialHW p q l
  valid := fit.valid
  safe := by
    intro xs ok
    obtain ⟨a,b⟩ := (legal_meet _ _ xs).mp ok
    refine ⟨fit,invoked p _ (legal_delay _ _ _ a),?_⟩
    rw [reach_eq p xs _ _ fit.handoff a]
    exact invoked q _ (legal_delay _ _ _ (link.sufficient xs a b))
  correct := by
    intro xs ok
    obtain ⟨a,b⟩ := (legal_meet _ _ xs).mp ok
    apply wrap_correct
    simp only [Circuit.run_thenC,Circuit.run_line]
    rw [reach_eq p xs _ _ fit.handoff a,
        values_correct q _ (legal_delay _ _ _ (link.sufficient xs a b)),
        run_delay,run_seq,Delay.split,Delay.split,← Nat.add_assoc,Nat.add_sub_of_le fit.ready]

/-- The admitted downstream slot is the same owner, even when a later
    invocation of the producer is active and all payloads happen to agree. -/
theorem downstream (fit : SerialOK p.ann.time q.ann.time l)
    (xs : Stream A) (ok : Legal (p.ann.gate.meet link.require) xs)
    (n : Nat) (x : A) (fire : xs n = some x) :
    let actual := (reach p l.left l.right).run xs
    actual (n+l.right) = some (f.step (f.state xs n) x).1 ∧
    (q.hw.machine.run actual (n+l.right)).accepted = true ∧
    (q.hw.machine.run actual (n+l.right+q.ann.time.publish)).done = true ∧
    n+l.right+q.ann.time.publish ≤ n+l.out.publish := by
  obtain ⟨a,b⟩ := (legal_meet _ _ xs).mp ok
  rw [reach_eq p xs _ _ fit.handoff a]
  dsimp only
  rw [q.correct _ (legal_delay _ _ _ (link.sufficient xs a b))]
  simp only [trace,Delay.due,run_at,fire,Option.map_some,Option.isSome_some]
  simp only [true_and]
  have := fit.rightDone
  omega

section Parallel
variable {h : Spec A C T} (r : Certified h)

def parallelHW : Realization A (B × C) where
  machine := wrap l.out
    (((reach p l.left l.out.result).both (reach r l.right l.out.result)).thenC
      (Circuit.arr fun pair => pair.1.bind fun b => pair.2.map fun c => (b,c)))
  obligations xs :=
    ForkOK p.ann.time r.ann.time l ∧
    Invoked p (line l.left xs) ∧ Invoked r (line l.right xs)

def parallel (fit : ForkOK p.ann.time r.ann.time l) : Certified (f.fork h) where
  ann := ⟨p.ann.gate.meet r.ann.gate,l.out⟩
  hw := parallelHW p l r
  valid := fit.valid
  safe := by
    intro xs ok
    obtain ⟨a,b⟩ := (legal_meet _ _ xs).mp ok
    exact ⟨fit,invoked p _ (legal_delay _ _ _ a),invoked r _ (legal_delay _ _ _ b)⟩
  correct := by
    intro xs ok
    obtain ⟨a,b⟩ := (legal_meet _ _ xs).mp ok
    apply wrap_correct
    simp only [Circuit.run_thenC,Circuit.run_both,Circuit.run_arr]
    rw [reach_eq p xs _ _ fit.leftReady a,reach_eq r xs _ _ fit.rightReady b,run_fork]
    exact zip_delay _ _ _
end Parallel

end Multicycle.ValueFlow.Composition
#audit_multicycle
