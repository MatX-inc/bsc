import CheckedPrefix
import PublicSchedule
import RowRefinement
import RowGate
import HorizonInventory
import CallInventory
import MethodRigid
import RegisterBody
import SerialRecipe
import ReservationRows
import Periodic
import NativeInitiation
import RegisterMachine
import Synthesis

/-!
Public entry point. Use Binding.Refinement for external compliance with
any clocked circuit. Add a certified source only to claim publication
of original atomic operations. All statements use the same offer stream.
-/
open Multicycle.ValueFlow Multicycle.ValueFlow.Composition
namespace Schedcheck.Multicycle
variable {A B S V : Type} {X : Modular.Iface} {m : Modular.ModuleU V X}
    {f : Spec A B S} {u : Gate A}

/-- The two observations are deliberately different. An early final value
is allowed at the pins. The observer consumes the saved value at publication. -/
structure Agreement (supplier : Certified f) (xs : Delay.Stream A)
    (ys : Nat → Pins B) : Prop where
  admitted : Legal supplier.ann.gate (grant supplier.ann.gate xs)
  faithful : grant supplier.ann.gate xs = xs ↔ Legal supplier.ann.gate xs
  constituents : supplier.hw.obligations (grant supplier.ann.gate xs)
  external : ys = trace supplier.ann.time (grant supplier.ann.gate xs)
    (f.run (grant supplier.ann.gate xs))
  atomic : (observer B supplier.ann.time).run ys =
    f.run (Delay.line supplier.ann.time.publish (grant supplier.ann.gate xs))
  due : ∀ t, (ys t).done = true ↔
    ∃ n a, grant supplier.ann.gate xs n = some a ∧ t = n + supplier.ann.time.publish

theorem agreement (supplier : Certified f) (xs : Delay.Stream A) :
    Agreement supplier xs ((controller supplier).run xs) := by
  obtain ⟨admitted,child,pins⟩ := execute supplier xs
  refine ⟨admitted,grant_fixed_iff _ _,child,pins,?_,published_iff _ _⟩
  rw [pins]
  exact retained f _ supplier.valid _

/-- A child with a different private representation can qualify once.
It then inherits publication for all accepted owners, including overlap. -/
theorem transfer (supplier : Certified f) {b : Binding m (Option A) (Pins B)}
    (built : Modular.Built X m) (r : b.Refinement (controller supplier))
    (service : b.Service r) (xs : Delay.Stream A) :
    (∃ ys states, b.Run xs ys states) ∧
      ∀ ys states, b.Run xs ys states → Agreement supplier xs ys := by
  obtain ⟨states,run⟩ := r.progress built service xs
  refine ⟨⟨_,states,run⟩,fun ys st h => ?_⟩
  rw [r.matches built service h]
  exact agreement supplier xs

/-- A source guard on the private design is a separate premise. The checker
transfers it to the installed component without opening it in the parent. -/
theorem checked_schedule (d : Design f u) (s : Schedule d.shape) (wanted : Annotation A)
    (values : List A) (full : ∀ a, a ∈ values) (ok : qualify d s wanted values = true)
    (xs : Delay.Stream A) :
    let supplier := install d s wanted values full ok
    let b := RegisterMachine.binding (controller supplier)
    supplier.ann = wanted ∧
    (∃ ys states, b.Run xs ys states) ∧
    (∀ ys states, b.Run xs ys states → Agreement supplier xs ys) ∧
    ∀ p, Guarded d p → Guarded (.fixed supplier) p := by
  intro supplier b
  obtain ⟨live,sound⟩ := transfer supplier RegisterTick.built
    (RegisterMachine.refinement _) (RegisterMachine.service _) xs
  exact ⟨install_ann _ _ _ _ _ _,live,sound,fun _ => installed_guard _ _ _ _ _ _⟩

/-- For a finite observation window, no totality assumption or future
drain is needed. Use only the actual clocks verified by the phase table. -/
theorem checked_prefix {M P : Type} [DecidableEq M] [DecidableEq V] {span n : Nat}
    (s : PhaseSchedule X M P V span) (built : Modular.Built X m)
    {owners : Launches M P} (run : s.Run m owners n)
    (checked : checkTimedCalls s.rows owners n = true)
    (supplier : Certified f) {b : Binding m (Option A) (Pins B)}
    (r : b.Refinement (controller supplier))
    (xs : Delay.Stream A) (ys : Nat → Pins B) (init : run.state 0 = b.init)
    (connected : ∀ k : Fin n, b.connect (xs k)
      ⟨s.groupsAt owners k.val,run.wires k⟩ (run.outputs k) (ys k)) :
    ∃ full, Agreement supplier xs full ∧ ∀ k < n, ys k = full k := by
  have h := s.refines built run checked r xs ys init connected
  exact ⟨_,agreement supplier xs,fun k hk => h.2 ⟨k,hk⟩⟩

/-- Schedule discovery is optional. When the restricted target constructor
succeeds, the same register binding implements the returned supplier. -/
theorem checked_target (d : Design f u) (wanted : Annotation A) (values : List A)
    (full : ∀ a, a ∈ values) (supplier : Certified f)
    (ok : synthesize d wanted values full = .ok supplier) (xs : Delay.Stream A) :
    let b := RegisterMachine.binding (controller supplier)
    supplier.ann = wanted ∧
    (∃ ys states, b.Run xs ys states) ∧
    (∀ ys states, b.Run xs ys states → Agreement supplier xs ys) ∧
    ∀ p, Guarded d p → Guarded (.fixed supplier) p := by
  obtain ⟨ann,_,_,_,_,_,guard⟩ := synthesis_sound d wanted values full supplier ok xs
  obtain ⟨live,sound⟩ := transfer supplier RegisterTick.built
    (RegisterMachine.refinement _) (RegisterMachine.service _) xs
  exact ⟨ann,live,sound,guard⟩

end Schedcheck.Multicycle
