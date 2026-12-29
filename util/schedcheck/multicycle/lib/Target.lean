import Minimal

/-!
Exact public timing by private enclosure. The child accepts at its original
cut. Two independent lines capture its final reply and its actual native
completion. Only the enclosing outputs are delayed. The private child
retains its implementation, admission contract and native completion.

Use this rule where the child's pins and state are private to the owner.
A promised observation at an independently visible cut cannot be moved by
this argument. The decision theorem covers this shape grammar followed by
a permitted enclosing delay. It does not search for alternative suppliers.
-/
namespace Multicycle.ValueFlow.Composition
open Delay
variable {A B S : Type} {f : Spec A B S} {u : Gate A}

private def pulse (b : Bool) : Option Unit := if b then some () else none

private theorem pulse_eq (x : Option A) : pulse x.isSome = x.map (fun _ => ()) := by
  cases x <;> rfl

/-- Capture each output once. Invalid positions advance every clock,
    so later completions and equal-valued replies retain their identity. -/
def padPins (B : Type) (native target : Timing) : Circuit (Pins B) (Pins B) :=
  let accept := Circuit.arr (fun pin : Pins B => pin.accepted)
  let data := (Circuit.arr (fun pin : Pins B => pin.value)).thenC
    (Circuit.line B (target.result - native.result))
  let done := (Circuit.arr (fun pin : Pins B => pulse pin.done)).thenC
    (Circuit.line Unit (target.publish - native.publish))
  ((accept.both data).both done).thenC
    (Circuit.arr fun p => ⟨p.1.1, p.1.2, p.2.isSome⟩)

theorem padPins_correct (native target : Timing) (fit : native.LE target)
    (xs : Stream A) (ys : Stream B) :
    (padPins B native target).run (trace native xs ys) = trace target xs ys := by
  simp only [padPins, Circuit.run_thenC, Circuit.run_arr, Circuit.run_both,
             Circuit.run_line, trace, pulse_eq]
  rw [Delay.map_line, Delay.split, Delay.split,
      Nat.add_sub_of_le fit.1, Nat.add_sub_of_le fit.2]
  funext t
  simp [trace]

def padHW (c : Certified f) (target : Timing) : Realization A B where
  machine := c.hw.machine.thenC (padPins B c.ann.time target)
  obligations xs := target.Valid ∧ c.ann.time.LE target ∧ Invoked c xs

/-- An enclosure with the original source and gate. Reusing the same
    child does not require unfolding any of its private circuitry. -/
def pad (c : Certified f) (target : Timing) (valid : target.Valid)
    (fit : c.ann.time.LE target) : Certified f where
  ann := ⟨c.ann.gate, target⟩
  hw := padHW c target
  valid := valid
  safe xs ok := ⟨valid, fit, invoked c xs ok⟩
  correct := by
    intro xs ok
    change ((padHW c target).machine.run xs) = trace target xs (f.run xs)
    rw [padHW, Circuit.run_thenC, c.correct xs ok, padPins_correct _ _ fit]

/-- The same owner issues at n, the child completes on its own clock,
    and the wrapper presents this owner's reply and completion at the
    independent target offsets. -/
theorem pad_owner (c : Certified f) (target : Timing) (valid : target.Valid)
    (fit : c.ann.time.LE target) (xs : Stream A) (ok : Legal c.ann.gate xs)
    (n : Nat) (x : A) (fire : xs n = some x) :
    let d := pad c target valid fit
    (c.hw.machine.run xs (n+c.ann.time.publish)).done = true ∧
    (d.hw.machine.run xs n).accepted = true ∧
    (d.hw.machine.run xs (n+target.result)).value = some (f.step (f.state xs n) x).1 ∧
    (d.hw.machine.run xs (n+target.publish)).done = true := by
  intro d
  rw [c.correct xs ok, d.correct xs ok]
  change (trace c.ann.time xs (f.run xs) (n+c.ann.time.publish)).done = true ∧
    (trace target xs (f.run xs) n).accepted = true ∧
    (trace target xs (f.run xs) (n+target.result)).value = some (f.step (f.state xs n) x).1 ∧
    (trace target xs (f.run xs) (n+target.publish)).done = true
  simp [trace, Delay.due, run_at, fire]

/-- Unlike deadline bounds, an exact target must itself be well-formed. -/
def checkTarget (s : Shape) (target : Timing) : Bool :=
  decide (target.result ≤ target.publish) && checkDeadline s target

theorem checkTarget_iff (s : Shape) (target : Timing) :
    checkTarget s target = true ↔ target.Valid ∧
      ∃ x : Schedule s, s.check x = true ∧ (s.time x).LE target := by
  simp only [checkTarget, Bool.and_eq_true, decide_eq_true_iff, Timing.Valid,
             checkDeadline_iff]

theorem target_eager_iff (s : Shape) (target : Timing) :
    checkTarget s target = true ↔ target.Valid ∧ (s.time s.eager).LE target := by
  simp only [checkTarget, Bool.and_eq_true, decide_eq_true_iff, Timing.Valid,
             checkDeadline, Shape.earliest_eq, Timing.LE]

def eagerChild (d : Design f u) : Certified f :=
  (lower d d.shape.eager d.shape.eager_ok).hide

def buildTarget (d : Design f u) (target : Timing)
    (ok : checkTarget d.shape target = true) : Built f u target :=
  let fits := (target_eager_iff _ _).mp ok
  packageChild (pad (eagerChild d) target fits.1 fits.2)

def elaborateTarget (d : Design f u) (target : Timing) : Option (Built f u target) :=
  if ok : checkTarget d.shape target = true then some (buildTarget d target ok) else none

theorem elaborateTarget_check (d : Design f u) (target : Timing) :
    (elaborateTarget d target).isSome = true ↔ checkTarget d.shape target = true := by
  unfold elaborateTarget
  split <;> simp_all

/-- Exact among accepted internal schedules and permitted private
    enclosures. Both the child build and the wrapper are constructive. -/
theorem elaborateTarget_iff (d : Design f u) (target : Timing) :
    (elaborateTarget d target).isSome = true ↔ target.Valid ∧
      ∃ x : Schedule d.shape, (elaborate d x).isSome = true ∧
        (d.shape.time x).LE target := by
  rw [elaborateTarget_check, checkTarget_iff]
  simp only [accepted_iff]

theorem target_execution (d : Design f u) (target : Timing) (built : Built f u target)
    (hit : elaborateTarget d target = some built) (xs : Stream A) :
    let launched := grant u xs
    built.hw = padHW (eagerChild d) target ∧
    Invoked (eagerChild d) launched ∧
    (controller built.hide).run xs = trace target launched (f.run launched) ∧
    (launched = xs ↔ Legal u xs) := by
  unfold elaborateTarget at hit
  split at hit
  · cases hit
    exact ⟨rfl, invoked _ _ (grant_legal u xs), (execute _ xs).2.2, grant_fixed_iff _ _⟩
  · contradiction

theorem fixed_target_iff (c : Certified f) (target : Timing) :
    (elaborateTarget (.fixed c) target).isSome = true ↔
      target.Valid ∧ c.ann.time.LE target := by
  rw [elaborateTarget_check, target_eager_iff]
  rfl

/-- A direct claim of (5,8) on a (3,7) block fails. Enclosing it and
    delaying the outputs by 2 and 1 respectively succeeds. -/
theorem fixed_padding :
    let s := Shape.fixed ⟨3,7⟩
    s.check (show Timing from ⟨5,8⟩) = false ∧
    checkTarget s ⟨5,8⟩ = true ∧
    checkTarget s ⟨3,6⟩ = false ∧
    checkTarget s ⟨9,8⟩ = false := by decide

end Multicycle.ValueFlow.Composition
#audit_multicycle
