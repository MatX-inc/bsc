import Multicycle.PrivateReach

/-! The next interface is computed solely from the two old public
relations and the supplied owner function. Its exactness needs only
separation of marked pairs, even if the public graph has a cycle. -/
namespace Multicycle.Grouping
variable {H U P A : Type} {r : Rel (H ⊕ U)} {f : H → P} {p q : P} {u : U}

def nextReach (reach : Rel H) (f : H → P) : Rel P := Path (quotient reach f)
def nextBar (reach blocked : Rel H) (f : H → P) : Rel P := fun p q =>
  ∃ a b, Weak (quotient reach f) p (f a) ∧ blocked a b ∧ Weak (quotient reach f) (f b) q

theorem reverse_iff {e : Rel A} {a b : A} : Path (rev e) a b ↔ Path e b a :=
  ⟨fun p => p.reverse,fun p => p.reverse⟩

theorem reachable_converse (r : Rel (H ⊕ U)) : reachable (rev r) = rev (reachable r) := by
  funext x y
  exact propext reverse_iff

theorem forbidden_converse (r : Rel (H ⊕ U)) : barred (rev r) = rev (barred r) := by
  funext x y
  apply propext
  exact exists_congr fun u => (and_congr reverse_iff reverse_iff).trans and_comm

theorem private_to_public (sep : Separate (barred r) f)
    (path : Path (full r f) (.inr u) (.inl q)) :
    ∃ b, Path r (.inr u) (.inl b) ∧ Weak (publicGraph r f) (f b) q := by
  have back : Path (full (rev r) f) (.inl q) (.inr u) := by
    rw [full,quotient_converse]
    exact path.reverse
  have away : Separate (barred (rev r)) f := by
    rw [forbidden_converse]
    exact fun a b h => Ne.symm (sep b a h)
  obtain ⟨b,pre,last⟩ := public_reach away back
  rw [publicGraph,reachable_converse,quotient_converse] at pre
  exact ⟨b,last.reverse,pre.imp Eq.symm reverse_iff.mp⟩

theorem reachable_exact (sep : Separate (barred r) f) :
    reachable (full r f) = nextReach (reachable r) f := by
  funext p q
  exact propext ⟨fun h => public_reach sep h,public_path_lifts⟩

theorem forbidden_exact (sep : Separate (barred r) f) :
    barred (full r f) = nextBar (reachable r) (barred r) f := by
  funext p q
  apply propext
  constructor
  · rintro ⟨u,left,right⟩
    obtain ⟨a,pref,through⟩ := public_reach sep left
    obtain ⟨b,tail,suf⟩ := private_to_public sep right
    exact ⟨a,b,pref,⟨u,through,tail⟩,suf⟩
  · rintro ⟨a,b,pref,⟨u,through,tail⟩,suf⟩
    have au : Path (full r f) (.inl (f a)) (.inr u) :=
      map_strict_path (rename f) through (by simp [rename])
    have ub : Path (full r f) (.inr u) (.inl (f b)) :=
      map_strict_path (rename f) tail (by simp [rename])
    exact ⟨u,au.left (public_rpath_lifts pref),ub.right (public_rpath_lifts suf)⟩

theorem recursive_summary (native : Acyclic r) (ok : Check (reachable r) (barred r) f) :
    Acyclic (full r f) ∧ reachable (full r f) = nextReach (reachable r) f ∧
      barred (full r f) = nextBar (reachable r) (barred r) f :=
  ⟨(grouping_exact native).mpr ok,reachable_exact ok.2,forbidden_exact ok.2⟩

theorem next_grouping_exact (native : Acyclic r) (ok : Check (reachable r) (barred r) f)
    (enclosing : P → A) :
    Acyclic (full (full r f) enclosing) ↔
      Check (nextReach (reachable r) f) (nextBar (reachable r) (barred r) f) enclosing := by
  obtain ⟨acy,reach,blocked⟩ := recursive_summary native ok
  rw [grouping_exact acy,reach,blocked]

end Multicycle.Grouping
#audit_multicycle
