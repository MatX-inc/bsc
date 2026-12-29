import Multicycle.SymbolicScheme

namespace Multicycle.Symbolic

variable {S X : Type}

abbrev Time := Int × Int
abbrev Point (S X : Type) := Term S X × Term S X
abbrev Coords (S X E : Type) := E → Point S X

def earlier (a b : Time) := a.1 < b.1 ∨ a.1 = b.1 ∧ a.2 < b.2
def notLater (a b : Time) := a.1 < b.1 ∨ a.1 = b.1 ∧ a.2 ≤ b.2

def time (s : Val S) (x : Val X) (p : Point S X) : Time := (p.1.eval s x,p.2.eval s x)
def times (coords : Coords S X E) (s : Val S) (x : Val X) (e : E) := time s x (coords e)

namespace Formula

def lt (a b : Term S X) : Formula S X := .le (.add a (.lit 1)) b

def before (a b : Point S X) : Formula S X :=
  .disj (lt a.1 b.1) (.conj (.eq a.1 b.1) (lt a.2 b.2))

def byCut (a b : Point S X) : Formula S X :=
  .disj (.conj (.eq a.1 b.1) (.eq a.2 b.2)) (before a b)

@[simp] theorem before_exact (s : Val S) (x : Val X) (a b : Point S X) :
    holds s x (before a b) ↔ earlier (time s x a) (time s x b) := by
  simp only [before,lt,holds,Term.eval,earlier,time]
  omega

@[simp] theorem cut_exact (s : Val S) (x : Val X) (a b : Point S X) :
    holds s x (byCut a b) ↔ notLater (time s x a) (time s x b) := by
  simp only [byCut,holds,before_exact,earlier,notLater,time]
  omega

def checked (wf : Bool) (p : Formula S X) : Scheme S X :=
  .leaf (if wf then p else bot)

theorem checked_exact [DecidableEq S] (s : Val S) (wf : Bool) (p : Formula S X) :
    Scheme.admits s (checked wf p) ↔ wf = true ∧ ∀ x, holds s x p := by
  cases wf
  · simp only [checked,Bool.false_eq_true,↓reduceIte,Scheme.admits,bot,holds]
    exact ⟨fun h => (h (fun _ => 0) trivial).elim,fun h => h.1.elim⟩
  · simp [checked,Scheme.admits]

end Formula

inductive Clause (S X E : Type) where
  | before (guard : Formula S X) (a b : E)
  | delay (guard : Formula S X) (a b : E) (lo hi : Term S X)

namespace Clause

def staticDelays : Clause S X E → Bool
  | .before .. => true
  | .delay _ _ _ lo hi => lo.staticOnly && hi.staticOnly

def meaning (stamp : E → Time) (enabled : Formula S X → Prop) (bound : Term S X → Int) :
    Clause S X E → Prop
  | .before g a b => enabled g → earlier (stamp a) (stamp b)
  | .delay g a b lo hi => enabled g →
      bound lo ≤ (stamp b).1 - (stamp a).1 ∧ (stamp b).1 - (stamp a).1 ≤ bound hi

def constraints (stamp : E → Time) (enabled : Formula S X → Prop) (bound : Term S X → Int)
    (cs : List (Clause S X E)) := ∀ c ∈ cs, meaning stamp enabled bound c

def lower (coords : Coords S X E) : Clause S X E → Formula S X
  | .before g a b => .implies g (.before (coords a) (coords b))
  | .delay g a b lo hi =>
    let d := Term.add (coords b).1 (.neg (coords a).1)
    .implies g (.conj (.le lo d) (.le d hi))

def lowerAll (coords : Coords S X E) (cs : List (Clause S X E)) :=
  Formula.all (cs.map (lower coords))

def compile (coords : Coords S X E) (cs : List (Clause S X E)) :=
  Formula.checked (cs.all staticDelays) (lowerAll coords cs)

theorem lower_exact (coords : Coords S X E) (s : Val S) (x : Val X) (c : Clause S X E) :
    Formula.holds s x (lower coords c) ↔ meaning (times coords s x) (Formula.holds s x) (Term.eval s x) c := by
  cases c <;> simp only [lower,Formula.implies_exact,Formula.before_exact,Formula.holds,
    Term.eval,meaning,times,time,Int.sub_eq_add_neg]

theorem lowerAll_exact (coords : Coords S X E) (s : Val S) (x : Val X) (cs : List (Clause S X E)) :
    Formula.holds s x (lowerAll coords cs) ↔
      constraints (times coords s x) (Formula.holds s x) (Term.eval s x) cs := by
  simp only [lowerAll,Formula.all_exact,List.forall_mem_map,lower_exact,constraints]

theorem compile_exact [DecidableEq S] (coords : Coords S X E) (s : Val S) (cs : List (Clause S X E)) :
    Scheme.admits s (compile coords cs) ↔ cs.all staticDelays = true ∧
      ∀ x, constraints (times coords s x) (Formula.holds s x) (Term.eval s x) cs := by
  simp only [compile,Formula.checked_exact,lowerAll_exact]

theorem delay_bounds_fixed [DecidableEq S] {coords : Coords S X E} {s : Val S}
    {cs : List (Clause S X E)} {g a b lo hi} (ok : Scheme.admits s (compile coords cs))
    (mem : .delay g a b lo hi ∈ cs) (x y : Val X) :
    lo.eval s x = lo.eval s y ∧ hi.eval s x = hi.eval s y := by
  have both := List.all_eq_true.mp ((compile_exact _ _ _).mp ok).1 _ mem
  simp only [staticDelays,Bool.and_eq_true] at both
  exact ⟨lo.fixed s x y both.1,hi.fixed s x y both.2⟩

end Clause

inductive Ownership where | any | same | different | never
  deriving DecidableEq, Repr

namespace Ownership

def allows : Ownership → T → T → Prop
  | .any,_,_ => True
  | .same,a,b => a = b
  | .different,a,b => a ≠ b
  | .never,_,_ => False

def lower (a b : Term S X) : Ownership → Formula S X
  | .any => .top
  | .same => .eq a b
  | .different => .neg (.eq a b)
  | .never => .bot

theorem lower_exact (s : Val S) (x : Val X) (a b : Term S X) (p : Ownership) :
    Formula.holds s x (lower a b p) ↔ p.allows (a.eval s x) (b.eval s x) := by
  cases p <;> simp [lower,Formula.holds,allows,Formula.bot]

end Ownership
end Multicycle.Symbolic
#audit_multicycle
