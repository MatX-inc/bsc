import Multicycle.PrivateAugment

/-! Fixing one public specialization order leaves private owners free
to interleave, provided the public order contains all public reachability. -/
namespace Multicycle.Grouping
open ProtectedCut (Before before_cons before_asymm)
variable {P U H : Type} {r : Rel (P ⊕ U)} {parents : List P}

theorem order_unique {xs ys : List P} (nx : xs.Nodup) (ny : ys.Nodup)
    (same : ∀ a, a ∈ xs ↔ a ∈ ys) (forward : ∀ a b, Before a b xs → Before a b ys) : xs = ys := by
  induction xs generalizing ys with
  | nil =>
    cases ys with
    | nil => rfl
    | cons y ys => exact (List.not_mem_nil ((same y).mpr List.mem_cons_self)).elim
  | cons x xs ih =>
    cases ys with
    | nil => exact (List.not_mem_nil ((same x).mp List.mem_cons_self)).elim
    | cons y ys =>
      obtain ⟨ox,tx⟩ := List.nodup_cons.mp nx
      obtain ⟨oy,ty⟩ := List.nodup_cons.mp ny
      have eq : x = y := by
        apply Classical.byContradiction
        intro ne
        have hit := (List.mem_cons.mp ((same y).mpr List.mem_cons_self)).resolve_left (Ne.symm ne)
        have xy := forward x y ((before_cons ..).mpr (.inl ⟨rfl,hit⟩))
        exact oy (((before_cons ..).mp xy).elim And.right fun h => (PrincipalSource.pair_members h).2)
      subst y
      congr 1
      refine ih tx ty ?_ ?_
      · intro a
        specialize same a
        simp only [List.mem_cons] at same
        by_cases h : a = x
        · subst a; exact iff_of_false ox oy
        · simpa only [h,false_or] using same
      · intro a b h
        have ab := forward a b ((before_cons ..).mpr (.inr h))
        exact ((before_cons ..).mp ab).resolve_left fun z =>
          ox (z.1 ▸ (PrincipalSource.pair_members h).1)

def publics : List (P ⊕ U) → List P
  | [] => []
  | .inl p :: xs => p :: publics xs
  | .inr _ :: xs => publics xs

theorem public_member (p : P) (xs : List (P ⊕ U)) : p ∈ publics xs ↔ Sum.inl p ∈ xs := by
  induction xs with
  | nil => simp [publics]
  | cons x xs ih => cases x <;> simp [publics,ih]

theorem public_before (a b : P) (xs : List (P ⊕ U)) :
    Before a b (publics xs) ↔ Before (.inl a) (.inl b) xs := by
  induction xs with
  | nil => simp [publics]
  | cons x xs ih => cases x <;> simp [publics,public_member,ih]

theorem public_nodup {xs : List (P ⊕ U)} (nd : xs.Nodup) : (publics xs).Nodup := by
  induction xs with
  | nil => simp [publics]
  | cons x xs ih =>
    obtain ⟨out,rest⟩ := List.nodup_cons.mp nd
    cases x with
    | inl p => exact List.nodup_cons.mpr ⟨fun mem => out ((public_member ..).mp mem),ih rest⟩
    | inr _ => exact ih rest

theorem fixed_public_order (xs : List (P ⊕ U)) (scope : ∀ a b, r a b → a ∈ xs ∧ b ∈ xs)
    (acy : Acyclic r) (nd : parents.Nodup) (cover : ∀ p, p ∈ parents ↔ Sum.inl p ∈ xs)
    (ok : Compatible parents r) :
    ∃ mixed, List.Nodup mixed ∧ (∀ a, a ∈ mixed ↔ a ∈ xs) ∧ publics mixed = parents ∧
      ∀ a b, r a b → Before a b mixed := by
  let extra := fun a b => Before a b parents
  have good := (extend_public (extra := extra) nd acy ok (fun _ _ p => p)).1
  have sub : ∀ a b, augment r extra a b → a ∈ xs ∧ b ∈ xs := by
    rintro a b (e|⟨p,q,ab,rfl,rfl⟩)
    · exact scope a b e
    · obtain ⟨mp,mq⟩ := PrincipalSource.pair_members ab
      exact ⟨(cover p).mp mp,(cover q).mp mq⟩
  obtain ⟨mixed,nm,same,respect⟩ := acyclic_order xs sub good
  refine ⟨mixed,nm,same,?_,fun a b e => respect a b (.inl e)⟩
  symm
  exact order_unique nd (public_nodup nm)
    (fun p => by rw [public_member,same,cover])
    (fun a b ab => (public_before ..).mpr (respect _ _ (.inr ⟨a,b,ab,rfl,rfl⟩)))

theorem grouped_fixed_public_order {e : Rel (H ⊕ U)} {f : H → P}
    (xs : List (H ⊕ U)) (scope : ∀ a b, e a b → a ∈ xs ∧ b ∈ xs)
    (native : Acyclic e) (ok : Check (reachable e) (barred e) f)
    (nd : parents.Nodup) (cover : ∀ p, p ∈ parents ↔ ∃ a, Sum.inl a ∈ xs ∧ f a = p)
    (order : ∀ a b, publicGraph e f a b → Before a b parents) :
    ∃ mixed, List.Nodup mixed ∧ (∀ a, a ∈ mixed ↔ a ∈ xs.map (rename f)) ∧
      publics mixed = parents ∧ ∀ a b, full e f a b → Before a b mixed := by
  refine fixed_public_order _ (quotient_inventory scope (rename f)) ((grouping_exact native).mpr ok) nd ?_ ?_
  · intro p
    rw [cover,List.mem_map]
    constructor
    · exact fun ⟨a,ma,ha⟩ => ⟨.inl a,ma,(public_preimage ..).mpr ⟨a,rfl,ha⟩⟩
    · rintro ⟨v,mv,hv⟩
      obtain ⟨a,rfl,ha⟩ := (public_preimage ..).mp hv
      exact ⟨a,mv,ha⟩
  · intro a b path
    rw [reachable_exact ok.2] at path
    exact Path.implies (t := fun a b => Before a b parents)
      (fun _ _ _ => Selection.transitive nd) order path

end Multicycle.Grouping
#audit_multicycle
