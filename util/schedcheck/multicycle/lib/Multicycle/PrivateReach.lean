import Multicycle.PrivateGrouping

/-! A path from a public owner to a private vertex has a public prefix
and a nonempty native suffix. When it returns to a public owner, the
private crossing is exactly what prevents the final edge collapsing. -/
namespace Multicycle.Grouping
variable {H U P : Type} {r : Rel (H ⊕ U)} {f : H → P} {p q : P} {u v : U} {target : P ⊕ U}

def FromPublic (r : Rel (H ⊕ U)) (f : H → P) (p : P) : P ⊕ U → Prop
  | .inl q => Path (publicGraph r f) p q
  | .inr u => ∃ a, Weak (publicGraph r f) p (f a) ∧ Path r (.inl a) (.inr u)

theorem from_public_step (h : full r f (.inl p) target) : FromPublic r f p target := by
  cases target with
  | inl q =>
    obtain ⟨ne,a,b,e,ha,hb⟩ := public_edge.mp h
    exact Path.one ⟨ne,a,b,Path.one e,ha,hb⟩
  | inr u =>
    obtain ⟨a,e,ha⟩ := out_edge.mp h
    exact ⟨a,.inl ha.symm,.one e⟩

theorem public_reach (sep : Separate (barred r) f) (path : Path (full r f) (.inl p) target) :
    FromPublic r f p target := by
  induction path with
  | one e => exact from_public_step e
  | @snoc y z _ e ih =>
    cases y with
    | inl q =>
      have last := from_public_step e
      cases z with
      | inl w => exact Path.join ih last
      | inr u =>
        obtain ⟨a,pref,suf⟩ := last
        exact ⟨a,.inr (Path.right ih pref),suf⟩
    | inr u =>
      obtain ⟨a,pref,suf⟩ := ih
      cases z with
      | inl w =>
        obtain ⟨b,eb,rfl⟩ := in_edge.mp e
        have ne := sep a b ⟨u,suf,.one eb⟩
        exact Path.left pref (.one ⟨ne,a,b,suf.snoc eb,rfl,rfl⟩)
      | inr v => exact ⟨a,pref,suf.snoc (private_edge.mp e).2⟩

def FromPrivate (r : Rel (H ⊕ U)) (f : H → P) (u : U) : P ⊕ U → Prop
  | .inl _ => True
  | .inr v => Path r (.inr u) (.inr v) ∨
    ∃ p, Path (full r f) (.inr u) (.inl p) ∧ Path (full r f) (.inl p) (.inr v)

theorem private_reach (path : Path (full r f) (.inr u) target) :
    FromPrivate r f u target := by
  induction path with
  | @one y e =>
    cases y with
    | inl _ => trivial
    | inr _ => exact Or.inl (Path.one (private_edge.mp e).2)
  | @snoc y z pre e ih =>
    cases z with
    | inl _ => trivial
    | inr v =>
      cases y with
      | inl q => exact Or.inr ⟨q,pre,.one e⟩
      | inr w =>
        rcases ih with native|⟨q,a,b⟩
        · exact Or.inl (native.snoc (private_edge.mp e).2)
        · exact Or.inr ⟨q,a,b.snoc e⟩

theorem grouping_exact (native : Acyclic r) :
    Acyclic (full r f) ↔ Check (reachable r) (barred r) f := by
  refine ⟨necessary,fun ⟨ordered,sep⟩ vertex cycle => ?_⟩
  cases vertex with
  | inl p => exact ordered p (public_reach sep cycle)
  | inr u =>
    rcases private_reach cycle with loop|⟨p,a,b⟩
    · exact native (.inr u) loop
    · exact ordered p (public_reach sep (b.join a))

theorem opaque_substitution {W : Type} {r' : Rel (H ⊕ W)}
    (l : Acyclic r) (h : Acyclic r') (same : reachable r = reachable r')
    (sameBar : barred r = barred r') :
    Acyclic (full r f) ↔ Acyclic (full r' f) := by
  rw [grouping_exact l,grouping_exact h,same,sameBar]

end Multicycle.Grouping
#audit_multicycle
