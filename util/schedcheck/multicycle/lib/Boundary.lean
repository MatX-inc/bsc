import Circuit
import Timing

/-!
The external method, hidden machine, functional specification and evidence
remain separate. Timing is selected once. A call at t consumes its argument
then, yields its final (possibly internal) value at t + result, and must
finish at t + publish. No independent observer sees hidden state in between.
A child supplies a guarantee for every stream admitted by its public gate.
-/
namespace Multicycle.ValueFlow.Composition
open Delay
variable {A B C S T : Type}

structure Annotation (A : Type) where
  gate : Gate A
  time : Timing

structure Pins (B : Type) where
  accepted : Bool
  value : Option B
  done : Bool
  deriving Repr, DecidableEq

/-- The caller can use any specified stream behavior here. A law need
    not be an atomic rule and can be verified independently. -/
def trace (tm : Timing) (xs : Stream A) (answers : Stream B) (t : Nat) : Pins B :=
  ⟨(xs t).isSome, line tm.result answers t, (line tm.publish xs t).isSome⟩

structure Realization (A B : Type) where
  machine : Circuit (Option A) (Pins B)
  obligations : Stream A → Prop

def Compliant (a : Annotation A) (hw : Realization A B) (law : Stream A → Stream B) : Prop :=
  ∀ xs, Legal a.gate xs → hw.machine.run xs = trace a.time xs (law xs)

def Atomic (a : Annotation A) (law : Stream A → Stream B) (f : Spec A B S) : Prop :=
  ∀ xs, Legal a.gate xs → law xs = f.run xs

def Safe (a : Annotation A) (hw : Realization A B) : Prop :=
  ∀ xs, Legal a.gate xs → hw.obligations xs

theorem refine (a : Annotation A) (hw : Realization A B) (law : Stream A → Stream B)
    (f : Spec A B S) (external : Compliant a hw law) (serial : Atomic a law f) :
    Compliant a hw f.run := by
  intro xs ok
  rw [external xs ok,serial xs ok]

/-- Only the annotation and signal interface are needed by elaboration.
    A proof of substitutability can use the source semantics separately. -/
structure Certified (f : Spec A B S) where
  ann : Annotation A
  hw : Realization A B
  valid : ann.time.Valid
  safe : Safe ann hw
  correct : Compliant ann hw f.run

def Realization.values (h : Realization A B) : Circuit (Option A) (Option B) :=
  h.machine.thenC (Circuit.arr Pins.value)

theorem values_correct {f : Spec A B S} (c : Certified f) (xs : Stream A)
    (ok : Legal c.ann.gate xs) :
    c.hw.values.run xs = line c.ann.time.result (f.run xs) := by
  rw [Realization.values,Circuit.run_thenC,c.correct xs ok]
  rfl

/-- A feed-forward wrapper adds the acceptance and publication pulses to
    a selected data path. Truth of the completion pulse requires separate
    evidence for all enclosed work. Delaying Unit is sufficient. -/
def wrap (tm : Timing) (data : Circuit (Option A) (Option B)) :
    Circuit (Option A) (Pins B) :=
  let token := Circuit.arr (fun x : Option A => x.map (fun _ => ()))
  let done := token.thenC (Circuit.line Unit tm.publish)
  ((token.both data).both done).thenC
    (Circuit.arr fun p => ⟨p.1.1.isSome,p.1.2,p.2.isSome⟩)

theorem wrap_correct (tm : Timing) (data : Circuit (Option A) (Option B))
    (xs : Stream A) (ys : Stream B)
    (ok : data.run xs = line tm.result ys) :
    (wrap tm data).run xs = trace tm xs ys := by
  simp only [wrap,Circuit.run_thenC,Circuit.run_both,Circuit.run_arr,Circuit.run_line,ok]
  rw [Delay.map_line]
  funext t
  simp [trace]

/-- A register body has no hard-coded forwarding or pipeline cells.
    The chosen placement of its update can be anywhere from acceptance
    through final result. An output delay finishes the transport. -/
def registers (f : Spec A B S) (tm : Timing) (atClock : Nat)
    (fits : atClock ≤ tm.result) (valid : tm.Valid) : Certified f where
  ann := ⟨Gate.free,tm⟩
  hw := ⟨wrap tm (((Circuit.line A atClock).thenC (Circuit.reg f)).thenC
                    (Circuit.line B (tm.result - atClock))), fun _ => atClock ≤ tm.result⟩
  valid := valid
  safe := fun _ _ => fits
  correct := by
    intro xs _
    apply wrap_correct
    simp only [Circuit.run_thenC,Circuit.run_reg,Circuit.run_line,run_delay,Delay.split]
    rw [Nat.add_sub_of_le fits]

/-- Issue only irrevocable grants to a checked body. -/
def controller {f : Spec A B S} (c : Certified f) :=
  (Circuit.selector c.ann.gate).thenC c.hw.machine

theorem execute {f : Spec A B S} (c : Certified f) (xs : Stream A) :
    let accepted := grant c.ann.gate xs
    Legal c.ann.gate accepted ∧ c.hw.obligations accepted ∧
    (controller c).run xs = trace c.ann.time accepted (f.run accepted) := by
  have ok := grant_legal c.ann.gate xs
  refine ⟨ok,c.safe _ ok,?_⟩
  rw [controller,Circuit.run_thenC,Circuit.run_selector]
  exact c.correct _ ok

theorem preserves {f : Spec A B S} (c : Certified f) (xs : Stream A)
    (ok : Legal c.ann.gate xs) :
    (controller c).run xs = trace c.ann.time xs (f.run xs) := by
  rw [controller,Circuit.run_thenC,Circuit.run_selector,grant_identity _ xs ok]
  exact c.correct _ ok

theorem replace {f : Spec A B S} (c d : Certified f) (same : c.ann = d.ann) :
    (controller c).run = (controller d).run := by
  funext xs
  rw [(execute c xs).2.2,(execute d xs).2.2,same]

end Multicycle.ValueFlow.Composition
#audit_multicycle
