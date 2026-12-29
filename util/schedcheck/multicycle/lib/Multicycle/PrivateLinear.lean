import Multicycle.PrivateSummary
import Multicycle.SelectionPolicy

/-! A finite topological witness by insertion. We maintain the stronger
invariant that no later vertex can reach an earlier one even through
vertices outside the current list. Duplicate inputs are harmless. -/
namespace Multicycle.Grouping
open ProtectedCut (Before before_cons before_asymm before_total pairwise_at)
variable {A B : Type} {r : Rel A} {x y : A}

def Ordered (r : Rel A) (xs : List A) := xs.Pairwise fun a b => ¬ Path r b a

theorem insert_ordered (acy : Acyclic r) (xs : List A) (nd : xs.Nodup) (ord : Ordered r xs)
    (out : x ∉ xs) :
    ∃ ys, List.Nodup ys ∧ Ordered r ys ∧ (∀ a, a ∈ ys ↔ a = x ∨ a ∈ xs) := by
  induction xs with
  | nil => exact ⟨[x],by simp,by simp [Ordered],by simp⟩
  | cons y ys ih =>
    obtain ⟨unused,tail⟩ := List.nodup_cons.mp nd
    obtain ⟨noBack,ordered⟩ := List.pairwise_cons.mp ord
    have ne : x ≠ y := fun h => out (List.mem_cons.mpr (.inl h))
    have fresh : x ∉ ys := fun h => out (List.mem_cons.mpr (.inr h))
    by_cases first : ∀ a ∈ y::ys, ¬Path r a x
    · exact ⟨x::y::ys,List.nodup_cons.mpr ⟨out,nd⟩,
        List.pairwise_cons.mpr ⟨first,ord⟩,fun _ => List.mem_cons⟩
    have can : ¬ Path r x y := by
      intro xy
      apply first
      intro a ma ax
      rcases List.mem_cons.mp ma with rfl|mem
      · exact acy _ (ax.join xy)
      · exact noBack _ mem (ax.join xy)
    obtain ⟨zs,uniq,sorted,same⟩ := ih tail ordered fresh
    refine ⟨y::zs,List.nodup_cons.mpr ⟨?_,uniq⟩,List.pairwise_cons.mpr ⟨?_,sorted⟩,?_⟩
    · exact fun mem => ((same y).mp mem).elim (Ne.symm ne) unused
    · intro a ma
      rcases (same a).mp ma with rfl|mem
      · exact can
      · exact noBack _ mem
    · simp only [List.mem_cons,same]
      grind

theorem sort_vertices (acy : Acyclic r) (xs : List A) :
    ∃ ys, List.Nodup ys ∧ Ordered r ys ∧ (∀ a, a ∈ ys ↔ a ∈ xs) := by
  induction xs with
  | nil => exact ⟨[],by simp,by simp [Ordered],fun _ => Iff.rfl⟩
  | cons x xs ih =>
    obtain ⟨ys,nd,ord,same⟩ := ih
    by_cases inTail : x ∈ ys
    · refine ⟨ys,nd,ord,?_⟩
      intro a
      rw [List.mem_cons,← same]
      exact ⟨Or.inr,fun h => h.elim (fun eq => eq.symm ▸ inTail) id⟩
    obtain ⟨zs,uniq,sorted,eq⟩ := insert_ordered acy ys nd ord inTail
    exact ⟨zs,uniq,sorted,fun a => by rw [eq,same,List.mem_cons]⟩

theorem ordered_before (acy : Acyclic r) {xs : List A} (ord : Ordered r xs)
    (mx : x ∈ xs) (my : y ∈ xs) (xy : Path r x y) : Before x y xs := by
  classical
  have ne : x ≠ y := fun eq => acy _ (eq ▸ xy)
  exact (before_total ne mx my).resolve_right fun back => pairwise_at _ ord back xy

theorem wf_order (xs : List A) (wf : WellFounded r) :
    ∃ ys, List.Nodup ys ∧ (∀ a, a ∈ ys ↔ a ∈ xs) ∧
      ∀ a ∈ xs, ∀ b ∈ xs, r a b → Before a b ys := by
  have acy : Acyclic r := by
    intro a
    induction a using wf.induction with
    | h a ih =>
      intro loop
      cases loop with
      | one e => exact ih _ e (.one e)
      | snoc pre e => exact ih _ e ((Path.one e).join pre)
  obtain ⟨ys,nd,ord,same⟩ := sort_vertices acy xs
  exact ⟨ys,nd,same,fun _ ma _ mb h => ordered_before acy ord
    ((same _).mpr ma) ((same _).mpr mb) (.one h)⟩

theorem acyclic_order (xs : List A) (scope : ∀ a b, r a b → a ∈ xs ∧ b ∈ xs) (acy : Acyclic r) :
    ∃ ys, List.Nodup ys ∧ (∀ a, a ∈ ys ↔ a ∈ xs) ∧ ∀ a b, r a b → Before a b ys := by
  obtain ⟨ys,nd,ord,same⟩ := sort_vertices acy xs
  exact ⟨ys,nd,same,fun _ _ h => ordered_before acy ord
    ((same _).mpr (scope _ _ h).1) ((same _).mpr (scope _ _ h).2) (.one h)⟩

theorem before_acyclic {xs : List A} (nd : xs.Nodup) : Acyclic (fun a b => Before a b xs) := by
  intro a loop
  have aa := loop.implies (t := fun a b => Before a b xs) (fun _ _ _ => Selection.transitive nd) (fun _ _ h => h)
  exact before_asymm nd aa aa

theorem quotient_inventory {xs : List A} (scope : ∀ a b, r a b → a ∈ xs ∧ b ∈ xs)
    (f : A → B) : ∀ a b, quotient r f a b → a ∈ xs.map f ∧ b ∈ xs.map f := by
  rintro _ _ ⟨_,x,y,h,rfl,rfl⟩
  exact ⟨List.mem_map_of_mem (scope _ _ h).1,List.mem_map_of_mem (scope _ _ h).2⟩

theorem finite_order {H U P : Type} {e : Rel (H ⊕ U)} {f : H → P}
    (xs : List (H ⊕ U)) (scope : ∀ a b, e a b → a ∈ xs ∧ b ∈ xs)
    (native : Acyclic e) (ok : Check (reachable e) (barred e) f) :
    ∃ ys, List.Nodup ys ∧ (∀ a, a ∈ ys ↔ a ∈ xs.map (rename f)) ∧
      ∀ a b, full e f a b → Before a b ys :=
  acyclic_order _ (quotient_inventory scope (rename f)) ((grouping_exact native).mpr ok)

end Multicycle.Grouping
#audit_multicycle
