import Elaborate

/-!
Source enablement is separate from the implementation's timing and the
legality of its calls. A leaf proves that its advertised traffic respects
its source guard. A parent derives the corresponding guarantee for the
joint source step. Refused offers impose no enablement requirement.
-/
namespace Multicycle.ValueFlow.Composition

variable {A B S : Type} {f : Spec A B S} {u : Gate A} {p : S → A → Prop}

def Enables (f : Spec A B S) (condition : S → A → Prop) (gate : Gate A) : Prop :=
  ∀ xs, Legal gate xs → ∀ t a, xs t = some a → condition (f.state xs t) a

/-- A sufficient local proof rule for leaves. Other evidence for a
    history-sensitive gate can establish Enables directly. -/
theorem Enables.of_invariant (inv : S → Prop) (init : inv f.init)
    (step : ∀ s a, inv s → u.accept a = true → p s a ∧ inv (f.step s a).2) :
    Enables f p u := by
  intro xs ok t a ha
  have reachable : ∀ n, inv (f.state xs n) := by
    intro n
    induction n with
    | zero => exact init
    | succ n ih =>
      rw [Spec.state]
      cases hit : xs n with
      | none => exact ih
      | some x => exact (step _ x ih (ok.1 n x hit)).2
  exact (step _ a (reachable t) (ok.1 t a ha)).1

/-- The index is the original rule condition. Series routes the original
    left result into the right guard. No updated component state appears
    in either guard, regardless of the physical invocation offsets. -/
inductive Guarded : {A B S : Type} → {f : Spec A B S} → {u : Gate A} →
    Design f u → (S → A → Prop) → Prop
  | reg {A B S : Type} {f : Spec A B S} {p : S → A → Prop}
      (leaf : Enables f p Gate.free) : Guarded (.reg f) p
  | fixed {A B S : Type} {f : Spec A B S} {p : S → A → Prop}
      (c : Certified f) (leaf : Enables f p c.ann.gate) : Guarded (.fixed c) p
  | series {A B C S T : Type} {f : Spec A B S} {g : Spec B C T}
      {u : Gate A} {v : Gate B} {l : Design f u} {r : Design g v}
      {p : S → A → Prop} {q : T → B → Prop}
      (link : Promise f u v) (left : Guarded l p) (right : Guarded r q) :
      Guarded (.series l r link) (fun st a => p st.1 a ∧ q st.2 (f.step st.1 a).1)
  | fork {A B C S T : Type} {f : Spec A B S} {g : Spec A C T}
      {u v : Gate A} {l : Design f u} {r : Design g v}
      {p : S → A → Prop} {q : T → A → Prop}
      (left : Guarded l p) (right : Guarded r q) :
      Guarded (.fork l r) (fun st a => p st.1 a ∧ q st.2 a)

variable {d : Design f u}

theorem Guarded.enables (proof : Guarded d p) : Enables f p u := by
  induction proof with
  | reg leaf => exact leaf
  | fixed _ leaf => exact leaf
  | @series A B C S T f g u v l r p q link _ _ left right =>
    intro xs ok t a ha
    obtain ⟨legal, future⟩ := (legal_meet ..).mp ok
    rw [state_seq]
    exact ⟨left xs legal t a ha,
           right (f.run xs) (link.sufficient xs legal future) t _ (by rw [run_at, ha]; rfl)⟩
  | fork _ _ left right =>
    intro xs ok t a ha
    obtain ⟨legalL, legalR⟩ := (legal_meet ..).mp ok
    rw [state_fork]
    exact ⟨left xs legalL t a ha, right xs legalR t a ha⟩

/-- Hiding the elaborated subtree preserves the already proved guard
    contract. A later parent uses the fixed-leaf rule alone. -/
theorem Guarded.hide (proof : Guarded d p) (s : Schedule d.shape)
    (ok : d.shape.check s = true) : Guarded (.fixed (lower d s ok).hide) p :=
  .fixed _ proof.enables

theorem guarded_end_to_end (proof : Guarded d p) (s : Schedule d.shape)
    (ok : d.shape.check s = true) (xs : Delay.Stream A) :
    let built := lower d s ok
    let accepted := grant u xs
    Legal u accepted ∧ built.hw.obligations accepted ∧
      (∀ t a, accepted t = some a → p (f.state accepted t) a) ∧
      (controller built.hide).run xs = trace (d.shape.time s) accepted (f.run accepted) ∧
      (accepted = xs ↔ Legal u xs) := by
  obtain ⟨legal, safe, correct, complete⟩ := end_to_end d s ok xs
  exact ⟨legal, safe, proof.enables _ legal, correct, complete⟩

end Multicycle.ValueFlow.Composition
#audit_multicycle
