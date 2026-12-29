import Multicycle.PrivateLinear

/-! Public order may be strengthened in one operation by any subrelation
of a supplied order. Neither the graph nor the inserted relation needs a
finite witness for this preservation argument. -/
namespace Multicycle.Grouping
open ProtectedCut (Before before_asymm)
variable {P U : Type} {r : Rel (P ⊕ U)} {parents : List P} {extra : Rel P}

def Compatible (parents : List P) (r : Rel (P ⊕ U)) :=
  ∀ a b, reachable r a b → Before a b parents

def augment (r : Rel (P ⊕ U)) (extra : Rel P) : Rel (P ⊕ U) :=
  fun x y => r x y ∨ ∃ a b, extra a b ∧ x = .inl a ∧ y = .inl b

theorem weak_compatible (ok : Compatible parents r) {a b : P}
    (w : Weak r (.inl a) (.inl b)) : a = b ∨ Before a b parents :=
  w.imp Sum.inl.inj (ok a b)

theorem augmented_path (nd : parents.Nodup) (ok : Compatible parents r)
    (order : ∀ a b, extra a b → Before a b parents) {x y : P ⊕ U}
    (p : Path (augment r extra) x y) :
    Path r x y ∨ ∃ a b, Weak r x (.inl a) ∧ Before a b parents ∧ Weak r (.inl b) y := by
  induction p with
  | one e =>
    rcases e with e|⟨a,b,h,rfl,rfl⟩
    · exact .inl (.one e)
    · exact .inr ⟨a,b,.inl rfl,order _ _ h,.inl rfl⟩
  | snoc _ e ih =>
    rcases e with e|⟨c,d,h,rfl,rfl⟩
    · rcases ih with pre|⟨a,b,pre,ab,post⟩
      · exact .inl (pre.snoc e)
      · exact .inr ⟨a,b,pre,ab,.inr (Path.left post (.one e))⟩
    · have cd := order _ _ h
      rcases ih with pre|⟨a,b,pre,ab,post⟩
      · exact .inr ⟨c,d,.inr pre,cd,.inl rfl⟩
      · have ac : Before a c parents := (weak_compatible ok post).elim
          (fun eq => eq ▸ ab) (Selection.transitive nd ab)
        exact .inr ⟨a,d,pre,Selection.transitive nd ac cd,.inl rfl⟩

theorem extend_public (nd : parents.Nodup) (acy : Acyclic r) (ok : Compatible parents r)
    (order : ∀ a b, extra a b → Before a b parents) :
    Acyclic (augment r extra) ∧ Compatible parents (augment r extra) := by
  constructor
  · intro v loop
    rcases augmented_path nd ok order loop with p|⟨a,b,pre,ab,post⟩
    · exact acy v p
    · rcases weak_compatible ok (post.join pre) with rfl|ba
      · exact before_asymm nd ab ab
      · exact before_asymm nd ab ba
  · intro x y path
    rcases augmented_path nd ok order path with p|⟨a,b,pre,ab,post⟩
    · exact ok x y p
    · have xb : Before x b parents := (weak_compatible ok pre).elim
        (fun eq => eq.symm ▸ ab) (fun xa => Selection.transitive nd xa ab)
      exact (weak_compatible ok post).elim (fun eq => eq ▸ xb) (Selection.transitive nd xb)

theorem insert_public (nd : parents.Nodup) (acy : Acyclic r) (ok : Compatible parents r)
    {a b : P} (ab : Before a b parents) :
    Acyclic (augment r (fun x y => x = a ∧ y = b)) ∧
      Compatible parents (augment r (fun x y => x = a ∧ y = b)) :=
  extend_public nd acy ok (by rintro _ _ ⟨rfl,rfl⟩; exact ab)

end Multicycle.Grouping
#audit_multicycle
