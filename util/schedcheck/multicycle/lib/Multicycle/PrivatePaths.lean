import Multicycle.ProofAudit

/-! Nonempty reachability and loop-free quotient edges.
These arguments work on arbitrary relations without a finite enumeration. -/
namespace Multicycle.Grouping
abbrev Rel (A : Type) := A → A → Prop
variable {A B : Type} {r : Rel A} {q : Rel B} {a b c : A}

inductive Path (r : Rel A) (a : A) : A → Prop where
  | one {b : A} : r a b → Path r a b
  | snoc {b c : A} : Path r a b → r b c → Path r a c

def Weak (r : Rel A) (a b : A) := a = b ∨ Path r a b
def Acyclic (r : Rel A) := ∀ a, ¬ Path r a a
def rev (r : Rel A) : Rel A := fun a b => r b a

theorem Path.join (ab : Path r a b) (bc : Path r b c) : Path r a c := by
  induction bc with
  | one e => exact ab.snoc e
  | snoc _ e ih => exact ih.snoc e

theorem Path.left (ab : Weak r a b) (bc : Path r b c) : Path r a c :=
  ab.elim (fun eq => eq.symm ▸ bc) (fun p => p.join bc)

theorem Path.right (ab : Path r a b) (bc : Weak r b c) : Path r a c :=
  bc.elim (fun eq => eq ▸ ab) ab.join

theorem Weak.join (ab : Weak r a b) (bc : Weak r b c) : Weak r a c :=
  bc.elim (fun eq => eq ▸ ab) (fun p => .inr (p.left ab))

theorem Path.reverse (ab : Path r a b) : Path (rev r) b a := by
  induction ab with
  | one e => exact .one e
  | snoc _ e ih => exact (Path.one (r := rev r) e).join ih

theorem Path.lift (f : A → B) (edges : ∀ x y, r x y → Path q (f x) (f y))
    (ab : Path r a b) : Path q (f a) (f b) := by
  induction ab with
  | one e => exact edges _ _ e
  | snoc _ e ih => exact ih.join (edges _ _ e)

theorem Path.implies {t : Rel A} (trans : ∀ x y z : A, t x y → t y z → t x z)
    (sub : ∀ x y, r x y → t x y) (p : Path r a b) : t a b := by
  induction p with
  | one e => exact sub _ _ e
  | snoc _ e ih => exact trans _ _ _ ih (sub _ _ e)

def quotient (r : Rel A) (f : A → B) : Rel B :=
  fun x y => x ≠ y ∧ ∃ a b, r a b ∧ f a = x ∧ f b = y

theorem map_path (f : A → B) (p : Path r a b) : Weak (quotient r f) (f a) (f b) := by
  have step (x y : A) (e : r x y) : Weak (quotient r f) (f x) (f y) := by
    by_cases eq : f x = f y
    · exact .inl eq
    · exact .inr (.one ⟨eq,x,y,e,rfl,rfl⟩)
  induction p with
  | one e => exact step _ _ e
  | snoc _ e ih => exact Weak.join ih (step _ _ e)

theorem map_strict_path (f : A → B) (p : Path r a b) (ne : f a ≠ f b) :
    Path (quotient r f) (f a) (f b) := (map_path f p).resolve_left ne

theorem path_scope {v : A → Prop} (scope : ∀ a b, r a b → v a ∧ v b)
    (p : Path r a b) : v a ∧ v b := by
  induction p with
  | one e => exact scope _ _ e
  | snoc _ e ih => exact ⟨ih.1,(scope _ _ e).2⟩

theorem quotient_converse (r : Rel A) (f : A → B) :
    quotient (rev r) f = rev (quotient r f) := by
  funext a b
  apply propext
  constructor
  · rintro ⟨ne,x,y,h,ex,ey⟩
    exact ⟨Ne.symm ne,y,x,h,ey,ex⟩
  · rintro ⟨ne,x,y,h,ex,ey⟩
    exact ⟨Ne.symm ne,y,x,h,ey,ex⟩

end Multicycle.Grouping
#audit_multicycle
