import Retirement
import Export
import Guards

/-!
A layout alone does not establish a caller's contract. Check both exact
public offsets and inclusion of all advertised traffic. The finite list is
used only by this executable inclusion test, never by the elaborator.
-/
namespace Multicycle.ValueFlow.Composition
open Delay
variable {A B S : Type} {f : Spec A B S} {u : Gate A}
         (d : Design f u) (s : Schedule d.shape) (wanted : Annotation A)
         (values : List A) (complete : ∀ x, x ∈ values)

def qualify : Bool :=
  d.shape.check s && decide (d.shape.time s = wanted.time) &&
    Refinement.check wanted.gate u values

theorem qualify_iff (complete : ∀ x, x ∈ values) :
    qualify d s wanted values = true ↔
    (d.shape.check s = true ∧ d.shape.time s = wanted.time) ∧
      ∀ xs, Legal wanted.gate xs → Legal u xs := by
  simp only [qualify, Bool.and_eq_true, decide_eq_true_iff,
             Refinement.check_iff _ _ _ complete]

/-- The advertised gate drives the public controller. No change to the
    child machines or the internal wires is permitted at export. -/
def install (complete : ∀ x, x ∈ values) (ok : qualify d s wanted values = true) :
    Certified f :=
  let proof := (qualify_iff d s wanted values complete).mp ok
  (lower d s proof.1.1).hide.restrictGate wanted.gate proof.2

def build? (complete : ∀ x, x ∈ values) : Option (Certified f) :=
  if ok : qualify d s wanted values = true then some (install d s wanted values complete ok)
  else none

theorem build_iff :
    (build? d s wanted values complete).isSome = true ↔
      (d.shape.check s = true ∧ d.shape.time s = wanted.time) ∧
      ∀ xs, Legal wanted.gate xs → Legal u xs := by
  rw [← qualify_iff d s wanted values complete]
  unfold build?
  split <;> simp_all

variable (ok : qualify d s wanted values = true)

theorem install_ann :
    (install d s wanted values complete ok).ann = wanted := by
  change Annotation.mk wanted.gate (d.shape.time s) = wanted
  rw [((qualify_iff d s wanted values complete).mp ok).1.2]

/-- The generated circuit has the requested interface, meets the
    constituent obligations and delivers both the exact pin trace and
    the original single-step semantics at retirement. -/
theorem qualified (xs : Stream A) (legal : Legal wanted.gate xs) :
    let c := install d s wanted values complete ok
    c.ann = wanted ∧ grant c.ann.gate xs = xs ∧ c.hw.obligations xs ∧
    (controller c).run xs = trace wanted.time xs (f.run xs) ∧
    ((controller c).thenC (observer B wanted.time)).run xs =
      f.run (line wanted.time.publish xs) := by
  intro c
  have ann : c.ann = wanted := install_ann d s wanted values complete ok
  have allowed : Legal c.ann.gate xs := by rw [ann]; exact legal
  have pins := preserves c xs allowed
  have valid := c.valid
  rw [ann] at pins valid
  refine ⟨ann, grant_identity _ xs allowed, c.safe xs allowed, pins, ?_⟩
  rw [Circuit.run_thenC, pins]
  exact retained f _ valid xs

/-- The same source guard proof is available to the next enclosing
    module when only the installed component is visible. -/
theorem installed_guard {p : S → A → Prop} (proof : Guarded d p) :
    Guarded (.fixed (install d s wanted values complete ok)) p := by
  apply Guarded.fixed
  intro xs legal
  exact proof.enables xs (((qualify_iff d s wanted values complete).mp ok).2 xs legal)

/-- If the exact timing and layout pass but export fails, a small
    advertised trace makes the actual support controller drop a call. -/
theorem traffic_failure (fit : d.shape.check s = true) (time : d.shape.time s = wanted.time)
    (failed : qualify d s wanted values = false) :
    ∃ w : Refinement.Witness A, Legal wanted.gate w.stream ∧
      ¬ Legal u w.stream ∧ grant u w.stream ≠ w.stream := by
  simp only [qualify, fit, time, decide_true, Bool.true_and] at failed
  obtain ⟨w, _, good, bad⟩ := Refinement.check_failed _ _ _ failed
  exact ⟨w, good, bad, fun eq => bad ((grant_fixed_iff _ _).mp eq)⟩

/-- Schedule choices are local. Agreement on the requested public
    contract and source suffices even for offers outside that contract. -/
theorem interchangeable {v : Gate A} (other : Design f v) (plan : Schedule other.shape)
    (also : qualify other plan wanted values = true) :
    (controller (install d s wanted values complete ok)).run =
    (controller (install other plan wanted values complete also)).run := by
  apply replace
  rw [install_ann, install_ann]

end Multicycle.ValueFlow.Composition
#audit_multicycle
