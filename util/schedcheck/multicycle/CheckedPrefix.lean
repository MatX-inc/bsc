import ClockRefinement
import TimedCalls

open Multicycle.Schedcheck Multicycle.ValueFlow.Composition
namespace Schedcheck.Multicycle
variable {I O M A V : Type} [DecidableEq M] [DecidableEq V]
    {span n : Nat} {X : Modular.Iface} {child : Modular.ModuleU V X}
    {c : Circuit I O} {b : Binding child I O}

/-- The phase verdict and the cross-clock invariant concern precisely
the same groups, outputs, signals and successive physical states. This
prefix result does not require an unrestricted service guarantee. -/
theorem PhaseSchedule.refines (s : PhaseSchedule X M A V span) (built : Modular.Built X child)
    {owners : Launches M A} (run : s.Run child owners n)
    (checked : checkTimedCalls s.rows owners n = true) (r : b.Refinement c)
    (xs : Nat → I) (ys : Nat → O) (init : run.state 0 = b.init)
    (connected : ∀ k : Fin n, b.connect (xs k)
      ⟨s.groupsAt owners k.val,run.wires k⟩ (run.outputs k) (ys k)) :
    (∀ k : Fin (n+1), r.rel (run.state k) (c.state xs k)) ∧
      ∀ k : Fin n, ys k = c.run xs k := by
  obtain ⟨order,proof⟩ := s.built_serial built run checked
  have one (k : Fin n) (prev : r.rel (run.state k.castSucc) (c.state xs k.val)) :
      ys k = c.run xs k ∧ r.rel (run.state k.succ) (c.state xs (k.val+1)) := by
    have serial : serialFamily child ⟨s.groupsAt owners k.val,run.wires k⟩
        (run.state k.castSucc) ⟨run.outputs k,child.trc (run.signals k)⟩ (run.state k.succ) :=
      ⟨order k,proof k⟩
    exact r.advance prev (connected k) serial
  have related : ∀ k : Fin (n+1), r.rel (run.state k) (c.state xs k) := by
    intro k
    induction k using Fin.induction with
    | zero => rw [init]; exact r.start
    | succ k ih => exact (one k ih).2
  exact ⟨related,fun k => (one k (related k.castSucc)).1⟩

end Schedcheck.Multicycle
