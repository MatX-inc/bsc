import Target
import Qualification
import Substitution

/-!
Choose a schedule from a requested contract. The decision is exact for
this fixed design, the supplied traffic summaries and the private delay
wrapper. It does not quantify over other implementations of the leaves.
-/
namespace Multicycle.ValueFlow.Composition
open Delay
variable {A B S : Type} {f : Spec A B S} {u : Gate A}
         (d : Design f u) (wanted : Annotation A)

def Feasible : Prop :=
  (wanted.time.Valid ∧ ∃ s : Schedule d.shape,
    (elaborate d s).isSome = true ∧ (d.shape.time s).LE wanted.time) ∧
  ∀ xs, Legal wanted.gate xs → Legal u xs

theorem feasible_iff :
    Feasible d wanted ↔ checkTarget d.shape wanted.time = true ∧
      ∀ xs, Legal wanted.gate xs → Legal u xs := by
  simp only [Feasible,checkTarget_iff,accepted_iff]

/-- A symbolic inclusion proof avoids enumeration, including for an
    infinite argument type. The generated circuit is the same. -/
def realize (feasible : Feasible d wanted) : Certified f :=
  let ok := (feasible_iff d wanted).mp feasible
  (buildTarget d wanted.time ok.1).hide.restrictGate wanted.gate ok.2

inductive Failure (A : Type) where
  | timing (earliest : Timing)
  | traffic (offending : Refinement.Witness A)

variable (values : List A) (complete : ∀ x, x ∈ values)

def synthesize (complete : ∀ x, x ∈ values) : Except (Failure A) (Certified f) :=
  if fit : checkTarget d.shape wanted.time = true then
    match hit : Refinement.counterexample wanted.gate u values with
    | some w => .error (.traffic w)
    | none => .ok (realize d wanted ((feasible_iff d wanted).mpr
        ⟨fit, (Refinement.check_iff _ _ _ complete).mp
          (by rw [Refinement.check, hit]; rfl)⟩))
  else .error (.timing d.shape.earliest)

theorem synthesize_iff :
    (∃ c, synthesize d wanted values complete = .ok c) ↔ Feasible d wanted := by
  rw [feasible_iff, ← Refinement.check_iff wanted.gate u values complete]
  unfold synthesize
  split
  · split <;> rename_i h <;> simp_all [Refinement.check]
  · simp_all

theorem timing_error (t : Timing)
    (err : synthesize d wanted values complete = .error (.timing t)) :
    t = d.shape.earliest ∧ ¬ (wanted.time.Valid ∧ t.LE wanted.time) := by
  unfold synthesize at err
  split at err
  · split at err <;> cases err
  · rename_i miss
    cases err
    rw [Shape.earliest_eq]
    exact ⟨rfl,fun yes => miss ((target_eager_iff _ _).mpr yes)⟩

theorem traffic_error (w : Refinement.Witness A)
    (err : synthesize d wanted values complete = .error (.traffic w)) :
    checkTarget d.shape wanted.time = true ∧ Legal wanted.gate w.stream ∧
    ¬ Legal u w.stream ∧ grant u w.stream ≠ w.stream := by
  unfold synthesize at err
  split at err
  · rename_i fit
    split at err
    · rename_i v hit
      cases err
      obtain ⟨good,bad⟩ := Refinement.witness_sound _ _ _ _ hit
      exact ⟨fit,good,bad,fun eq => bad ((grant_fixed_iff _ _).mp eq)⟩
    · contradiction
  · cases err

/-- The implementation actually returned by the search has the same
    interface and machine as the symbolic construction. -/
theorem synthesized (c : Certified f) (ok : synthesize d wanted values complete = .ok c) :
    ∃ fit : Feasible d wanted, c = realize d wanted fit := by
  unfold synthesize at ok
  split at ok
  · split at ok
    · contradiction
    · cases ok
      exact ⟨_,rfl⟩
  · contradiction

/-- Every caller. Every clock. Child legality and native completion,
    external pins, logical retirement, fidelity and progress under the
    advertised traffic contract are independent conjuncts. -/
theorem realize_run (fit : Feasible d wanted) (xs : Stream A) :
    let c := realize d wanted fit
    let accepted := grant wanted.gate xs
    c.ann = wanted ∧
    Legal wanted.gate accepted ∧ Invoked (eagerChild d) accepted ∧
    (controller c).run xs = trace wanted.time accepted (f.run accepted) ∧
    ((controller c).thenC (observer B wanted.time)).run xs =
      f.run (line wanted.time.publish accepted) ∧
    (accepted = xs ↔ Legal wanted.gate xs) := by
  intro c accepted
  have legal : Legal wanted.gate accepted := grant_legal _ _
  have pins : (controller c).run xs = trace wanted.time accepted (f.run accepted) :=
    (execute c xs).2.2
  refine ⟨rfl,legal,invoked _ _ (fit.2 _ legal),pins,?_,grant_fixed_iff _ _⟩
  rw [Circuit.run_thenC,pins]
  exact retained _ _ fit.1.1 _

/-- The end-to-end statement refers directly to the returned object.
    With leaf guard evidence it covers enabledness as well as traces. -/
theorem synthesis_sound (c : Certified f) (ok : synthesize d wanted values complete = .ok c)
    (xs : Stream A) :
    let accepted := grant wanted.gate xs
    c.ann = wanted ∧ c.hw.obligations accepted ∧
    Invoked (eagerChild d) accepted ∧
    (controller c).run xs = trace wanted.time accepted (f.run accepted) ∧
    ((controller c).thenC (observer B wanted.time)).run xs =
      f.run (line wanted.time.publish accepted) ∧
    (accepted = xs ↔ Legal wanted.gate xs) ∧
    ∀ p, Guarded d p → Guarded (.fixed c) p := by
  obtain ⟨fit,rfl⟩ := synthesized _ _ _ _ _ ok
  obtain ⟨ann,legal,child,pins,retired,all⟩ := realize_run d wanted fit xs
  refine ⟨ann,(realize d wanted fit).safe _ legal,child,pins,retired,all,?_⟩
  intro p evidence
  exact Guarded.fixed _ (fun ys h => evidence.enables ys (fit.2 ys h))

/-- Any supplied schedule satisfying the very same public contract
    can replace the constructed one at this boundary. -/
theorem selected_or_synthesized (s : Schedule d.shape)
    (chosen : qualify d s wanted values = true)
    (c : Certified f) (ok : synthesize d wanted values complete = .ok c) :
    (controller (install d s wanted values complete chosen)).run = (controller c).run := by
  obtain ⟨fit,rfl⟩ := synthesized _ _ _ _ _ ok
  exact replace _ _ (install_ann _ _ _ _ _ _)

end Multicycle.ValueFlow.Composition
#audit_multicycle
