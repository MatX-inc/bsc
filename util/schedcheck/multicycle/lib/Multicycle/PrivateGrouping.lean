import Multicycle.PrivatePaths

/-! A grouping renames only public occurrences. A private occurrence
remains a singleton and can force two public endpoints to stay apart. -/
namespace Multicycle.Grouping
variable {H U P : Type} {r : Rel (H ⊕ U)} {f : H → P} {p q : P} {u v : U}

def rename (f : H → P) : H ⊕ U → P ⊕ U := Sum.map f id
def reachable (r : Rel (H ⊕ U)) : Rel H := fun a b => Path r (.inl a) (.inl b)
def barred (r : Rel (H ⊕ U)) : Rel H := fun a b =>
  ∃ u, Path r (.inl a) (.inr u) ∧ Path r (.inr u) (.inl b)
def Separate (blocked : Rel H) (f : H → P) := ∀ a b, blocked a b → f a ≠ f b
def Check (reach blocked : Rel H) (f : H → P) :=
  Acyclic (quotient reach f) ∧ Separate blocked f

abbrev full (r : Rel (H ⊕ U)) (f : H → P) := quotient r (rename f)
abbrev publicGraph (r : Rel (H ⊕ U)) (f : H → P) := quotient (reachable r) f

theorem map_simps (f : H → P) (a : H) (u : U) :
    rename (U := U) f (.inl a) = .inl (f a) ∧ rename f (.inr u) = .inr u := ⟨rfl,rfl⟩

theorem public_preimage (f : H → P) (x : H ⊕ U) (p : P) :
    rename f x = .inl p ↔ ∃ a, x = .inl a ∧ f a = p := by cases x <;> simp [rename]

theorem private_preimage (f : H → P) (x : H ⊕ U) (u : U) :
    rename f x = .inr u ↔ x = .inr u := by cases x <;> simp [rename]

theorem public_edge :
    full r f (.inl p) (.inl q) ↔ p ≠ q ∧ ∃ a b, r (.inl a) (.inl b) ∧ f a = p ∧ f b = q := by
  simp only [full,quotient,ne_eq,Sum.inl.injEq,public_preimage]
  constructor
  · rintro ⟨ne,_,_,h,⟨a,rfl,ea⟩,⟨b,rfl,eb⟩⟩
    exact ⟨ne,a,b,h,ea,eb⟩
  · rintro ⟨ne,a,b,h,ea,eb⟩
    exact ⟨ne,_,_,h,⟨a,rfl,ea⟩,⟨b,rfl,eb⟩⟩

theorem out_edge :
    full r f (.inl p) (.inr u) ↔ ∃ a, r (.inl a) (.inr u) ∧ f a = p := by
  simp [full,quotient,public_preimage,private_preimage]
  grind

theorem in_edge :
    full r f (.inr u) (.inl p) ↔ ∃ a, r (.inr u) (.inl a) ∧ f a = p := by
  simp [full,quotient,public_preimage,private_preimage]
  grind

theorem private_edge :
    full r f (.inr u) (.inr v) ↔ u ≠ v ∧ r (.inr u) (.inr v) := by
  simp [full,quotient,private_preimage]

theorem public_path_lifts (path : Path (publicGraph r f) p q) :
    Path (full r f) (.inl p) (.inl q) := by
  apply Path.lift Sum.inl _ path
  rintro _ _ ⟨ne,a,b,hab,rfl,rfl⟩
  exact map_strict_path (rename f) hab (fun eq => ne (Sum.inl.inj eq))

theorem public_rpath_lifts (path : Weak (publicGraph r f) p q) :
    Weak (full r f) (.inl p) (.inl q) :=
  path.imp (congrArg Sum.inl) public_path_lifts

theorem forbidden_reachable {a b : H} (h : barred r a b) : reachable r a b :=
  h.elim fun _ z => z.1.join z.2

theorem necessary (ok : Acyclic (full r f)) : Check (reachable r) (barred r) f := by
  refine ⟨fun p path => ok _ (public_path_lifts path),?_⟩
  rintro a b ⟨u,au,ub⟩ eq
  have left : Path (full r f) (.inl (f a)) (.inr u) :=
    map_strict_path (rename f) au (by simp [rename])
  have right : Path (full r f) (.inr u) (.inl (f b)) :=
    map_strict_path (rename f) ub (by simp [rename])
  rw [eq] at left
  exact ok _ (left.join right)

end Multicycle.Grouping
#audit_multicycle
