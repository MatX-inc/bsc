import Admission
import Atomic

/-!
Check downstream admission before the producer's state-dependent reply is
known. The finite lists describe an overapproximation for each argument.
Choosing elements independently can lose correlations between invocations.
-/
namespace Multicycle.ValueFlow.Composition
variable {A B S : Type}

def Gate.predict (g : Gate B) (possible : A → List B) : Gate A where
  accept a := (possible a).all g.accept
  depth := g.depth
  block d a a' := decide (0 < d) &&
    (possible a).any (fun b => (possible a').any (g.block d b))

theorem predict_unblocked (g : Gate B) (possible : A → List B)
    (d : Nat) (positive : 0 < d) (x y : A) :
    (g.predict possible).block d x y = false ↔
      ∀ b ∈ possible x, ∀ c ∈ possible y, g.block d b c = false := by
  simp [Gate.predict, positive]

/-- Every present reply has an input in the same slot that permits it.
    Omitting slots is allowed, so a single offending pair can be isolated. -/
def Covered (possible : A → List B) (xs : Delay.Stream A) (ys : Delay.Stream B) : Prop :=
  ∀ t b, ys t = some b → ∃ a, xs t = some a ∧ b ∈ possible a

/-- Exact for independent choices, even when the actual producer only
    realizes a subset of those choices. No equality test on replies is needed. -/
theorem prediction_exact (g : Gate B) (possible : A → List B) (xs : Delay.Stream A) :
    Legal (g.predict possible) xs ↔
      ∀ ys, Covered possible xs ys → Legal g ys := by
  constructor
  · intro ok ys covered
    constructor
    · intro t b hb
      obtain ⟨x, hx, mem⟩ := covered t b hb
      exact List.all_eq_true.mp (ok.1 t x hx) b mem
    · intro i j b c lt hb hc depth
      obtain ⟨x, hx, bx⟩ := covered i b hb
      obtain ⟨y, hy, cy⟩ := covered j c hc
      exact (predict_unblocked g possible (j-i) (by omega) x y).mp
        (ok.2 i j x y lt hx hy depth) b bx c cy
  · intro safe
    constructor
    · intro t x hx
      apply List.all_eq_true.mpr
      intro b mem
      let ys := fun k : Nat => if k = t then some b else none
      have covered : Covered possible xs ys := by
        intro k c hit
        simp [ys] at hit
        obtain ⟨rfl, rfl⟩ := hit
        exact ⟨x, hx, mem⟩
      exact (safe ys covered).1 t b (by simp [ys])
    · intro i j x y lt hx hy depth
      apply (predict_unblocked g possible (j-i) (by omega) x y).mpr
      intro b bx c cy
      let ys := fun k : Nat => if k = i then some b else if k = j then some c else none
      have covered : Covered possible xs ys := by
        intro k z hit
        by_cases h : k = i
        · subst k
          simp [ys] at hit
          exact ⟨x, hx, hit ▸ bx⟩
        · simp [ys, h] at hit
          obtain ⟨rfl, rfl⟩ := hit
          exact ⟨y, hy, cy⟩
      exact (safe ys covered).2 i j b c lt (by simp [ys])
        (by simp [ys, Nat.ne_of_gt lt]) depth

/-- A producer invariant may establish coverage only at reachable
    pre-states and for the arguments actually admitted there. -/
theorem prediction_legal_on (g : Gate B) (possible : A → List B) (f : Spec A B S)
    (xs : Delay.Stream A)
    (covers : ∀ t a, xs t = some a → (f.step (f.state xs t) a).1 ∈ possible a)
    (ok : Legal (g.predict possible) xs) : Legal g (f.run xs) := by
  apply (prediction_exact g possible xs).mp ok
  intro t b hit
  rw [run_at] at hit
  obtain ⟨a, ha, rfl⟩ := Option.map_eq_some_iff.mp hit
  exact ⟨a, ha, covers t a ha⟩

theorem prediction_legal (g : Gate B) (possible : A → List B) (f : Spec A B S)
    (covers : ∀ s a, (f.step s a).1 ∈ possible a)
    (xs : Delay.Stream A) (ok : Legal (g.predict possible) xs) : Legal g (f.run xs) :=
  prediction_legal_on g possible f xs (fun _ a _ => covers _ a) ok

/-- A consumer disallows adjacent true replies. The producer always
    returns false. Both lists cover it, but only the precise list lets
    this producer run every cycle through the predicted gate. -/
theorem prediction_can_lose_throughput :
    let g : Gate Bool := ⟨fun _ => true, 1, fun _ x y => x && y⟩
    let f : Spec Unit Bool Unit := ⟨(), fun _ _ => (false, ())⟩
    let xs : Delay.Stream Unit := fun _ => some ()
    let sharp := fun _ : Unit => [false]
    let broad := fun _ : Unit => [false, true]
    (∀ s a, (f.step s a).1 ∈ sharp a ∧ (f.step s a).1 ∈ broad a) ∧
      Legal (g.predict sharp) xs ∧ ¬ Legal (g.predict broad) xs := by
  dsimp only
  refine ⟨by simp, ⟨fun _ _ _ => rfl, ?_⟩, ?_⟩
  · intro i j x y lt _ _ _
    simp [Gate.predict]
  · intro ok
    have bad := ok.2 0 1 () () Nat.zero_lt_one rfl rfl (by decide)
    contradiction

end Multicycle.ValueFlow.Composition
#audit_multicycle
