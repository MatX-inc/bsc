import Multicycle.SymbolicTiming

/-! Physical timing for one clock domain. Event names can denote any
    public landmarks, including validity endpoints. A cycle constraint
    leaves the phase free. A cut comparison includes both coordinates.
    Logical serialization and signal causality have separate judgments. -/
namespace Multicycle.Annotations.TimingSyntax
open Symbolic
variable {S X E : Type}

inductive Test (S X : Type) where
  | before
  | byCut
  | atMost (upper : Term S X)

structure Row (S X E : Type) where
  guard : Formula S X
  lhs : E
  rhs : E
  test : Test S X

def Test.static : Test S X → Bool
  | .atMost n => n.staticOnly
  | _ => true

def Test.holds (s : Val S) (x : Val X) (a b : Time) : Test S X → Prop
  | .before => earlier a b
  | .byCut => notLater a b
  | .atMost n => b.1 - a.1 ≤ n.eval s x

def Row.holds (stamp : E → Time) (s : Val S) (x : Val X) (r : Row S X E) :=
  r.guard.holds s x → r.test.holds s x (stamp r.lhs) (stamp r.rhs)

def Holds (stamp : E → Time) (s : Val S) (x : Val X) (rows : List (Row S X E)) :=
  ∀ r ∈ rows, r.holds stamp s x

def Static (rows : List (Row S X E)) := rows.all fun r => r.test.static

def Test.lower (a b : Point S X) : Test S X → Formula S X
  | .before => .before a b
  | .byCut => .byCut a b
  | .atMost n => .le (.add b.1 (.neg a.1)) n

def Row.lower (coords : Coords S X E) (r : Row S X E) :=
  Formula.implies r.guard (r.test.lower (coords r.lhs) (coords r.rhs))

def compile (coords : Coords S X E) (rows : List (Row S X E)) :=
  Formula.checked (Static rows) (Formula.all (rows.map (Row.lower coords)))

theorem lower_exact (coords : Coords S X E) (s : Val S) (x : Val X) (r : Row S X E) :
    (r.lower coords).holds s x ↔ r.holds (times coords s x) s x := by
  rcases r with ⟨g,a,b,t⟩
  cases t <;> simp only [Row.lower,Formula.implies_exact,Row.holds,Test.lower,
    Test.holds,Formula.before_exact,Formula.cut_exact,Formula.holds,times,time,
    Term.eval,Int.sub_eq_add_neg]

/-- One static valuation applies across all runtime observations. -/
theorem compile_exact [DecidableEq S] (coords : Coords S X E) (s : Val S)
    (rows : List (Row S X E)) :
    Scheme.admits s (compile coords rows) ↔ Static rows = true ∧
      ∀ x, Holds (times coords s x) s x rows := by
  simp only [compile,Formula.checked_exact,Formula.all_exact,List.forall_mem_map,lower_exact,Holds]

theorem bound_fixed [DecidableEq S] {coords : Coords S X E} {s : Val S}
    {rows : List (Row S X E)} {g a b n} (ok : Scheme.admits s (compile coords rows))
    (included : Row.mk g a b (.atMost n) ∈ rows) (x y : Val X) :
    n.eval s x = n.eval s y :=
  n.fixed s x y (List.all_eq_true.mp ((compile_exact _ _ _).mp ok).1 _ included)

variable (g : Formula S X) (a b : E)

def coincident : List (Row S X E) := [⟨g,a,b,.byCut⟩,⟨g,b,a,.byCut⟩]

def atLeast (lo : Term S X) : Row S X E := ⟨g,b,a,.atMost (.neg lo)⟩

def within (lo hi : Term S X) : List (Row S X E) :=
  [atLeast g a b lo,⟨g,a,b,.atMost hi⟩]

def gap (n : Term S X) := within g a b n n

variable (stamp : E → Time) (s : Val S) (x : Val X)

theorem coincident_iff :
    Holds stamp s x (coincident g a b) ↔ (g.holds s x → stamp a = stamp b) := by
  by_cases h : g.holds s x <;>
    simp [coincident,Holds,Row.holds,Test.holds,notLater,Prod.ext_iff,h] <;> omega

theorem within_iff (lo hi : Term S X) :
    Holds stamp s x (within g a b lo hi) ↔
      (g.holds s x → lo.eval s x ≤ (stamp b).1 - (stamp a).1 ∧
        (stamp b).1 - (stamp a).1 ≤ hi.eval s x) := by
  by_cases h : g.holds s x <;>
    simp [within,atLeast,Holds,Row.holds,Test.holds,Term.eval,h] <;> omega

theorem gap_iff (n : Term S X) :
    Holds stamp s x (gap g a b n) ↔
      (g.holds s x → (stamp b).1 - (stamp a).1 = n.eval s x) := by
  rw [gap,within_iff]
  exact imp_congr_right fun _ => by omega

/-- A zero cycle gap leaves both within-cycle orders and exact
    coincidence available. -/
theorem zero_gap (p q : Int) :
    let atPhase : Bool → Time := fun side => (0,if side then q else p)
    Holds atPhase s x (gap .top false true (.lit 0)) ∧
    (Holds atPhase s x (coincident .top false true) ↔ p = q) ∧
    (Holds atPhase s x [⟨.top,false,true,.before⟩] ↔ p < q) := by
  simp only [gap_iff,coincident_iff]
  simp [Holds,Row.holds,Test.holds,Formula.holds,Term.eval,earlier]

private def boundary (closed : Bool) : Test S X := if closed then .byCut else .before

def inside (closed : Bool) (p q : Time) : Prop :=
  if closed then notLater p q else earlier p q

/-- A producer promises availability between a and b. The entire
    nonempty, closed consumer window must fit. The two flags describe
    the producer endpoints. A tied end is legal only if inclusive. -/
def window (useStart useEnd : E) (leftClosed rightClosed : Bool) : List (Row S X E) :=
  [⟨g,a,useStart,boundary leftClosed⟩, ⟨g,useStart,useEnd,.byCut⟩,
   ⟨g,useEnd,b,boundary rightClosed⟩]

private theorem check_boundary (closed : Bool) (p q : Time) :
    (boundary closed).holds s x p q ↔ inside closed p q := by
  cases closed <;> rfl

theorem window_iff (first last : E) (lc rc : Bool) :
    Holds stamp s x (window g a b first last lc rc) ↔
    (g.holds s x → notLater (stamp first) (stamp last) ∧
      ∀ z, notLater (stamp first) z → notLater z (stamp last) →
        inside lc (stamp a) z ∧ inside rc z (stamp b)) := by
  by_cases h : g.holds s x
  · simp [window,Holds,Row.holds,check_boundary s x,h,-Prod.forall]
    constructor
    · rintro ⟨l,mid,r⟩
      refine ⟨mid,fun z f t => ⟨?_,?_⟩⟩
      · cases lc <;> simp [inside,notLater,earlier] at l f ⊢ <;> omega
      · cases rc <;> simp [inside,notLater,earlier] at r t ⊢ <;> omega
    · rintro ⟨mid,all⟩
      have refl (z : Time) : notLater z z := .inr ⟨rfl,Int.le_refl _⟩
      exact ⟨(all _ (refl _) mid).1,mid,(all _ mid (refl _)).2⟩
  · simp [window,Holds,Row.holds,h]

/-- Every previous symbolic clause is represented without changing guards,
    the event space, or the static versus runtime parameter split. -/
def embed : Clause S X E → List (Row S X E)
  | .before guard l r => [⟨guard,l,r,.before⟩]
  | .delay guard l r lo hi => within guard l r lo hi

theorem embed_static (c : Clause S X E) :
    Static (embed c) = c.staticDelays := by
  cases c <;> simp [Static,embed,within,atLeast,Test.static,Clause.staticDelays,Term.staticOnly]

theorem embed_iff (c : Clause S X E) :
    Holds stamp s x (embed c) ↔ Clause.meaning stamp (Formula.holds s x) (Term.eval s x) c := by
  cases c with
  | before => simp [embed,Holds,Row.holds,Test.holds,Clause.meaning]
  | delay => exact within_iff _ _ _ _ _ _ _ _

theorem legacy_static (cs : List (Clause S X E)) :
    Static (cs.flatMap embed) = cs.all Clause.staticDelays := by
  induction cs with
  | nil => rfl
  | cons c cs ih =>
    rw [List.flatMap_cons,Static,List.all_append,List.all_cons]
    change (Static (embed c) && Static (cs.flatMap embed)) = _
    rw [embed_static,ih]

theorem legacy_iff (cs : List (Clause S X E)) :
    Holds stamp s x (cs.flatMap embed) ↔
      Clause.constraints stamp (Formula.holds s x) (Term.eval s x) cs := by
  constructor
  · intro h c hc
    exact (embed_iff stamp s x c).mp (fun r hr => h r (List.mem_flatMap.mpr ⟨c,hc,hr⟩))
  · intro h r hr
    obtain ⟨c,hc,mem⟩ := List.mem_flatMap.mp hr
    exact (embed_iff stamp s x c).mpr (h c hc) r mem

theorem legacy_admits [DecidableEq S] (coords : Coords S X E)
    (cs : List (Clause S X E)) :
    Scheme.admits s (compile coords (cs.flatMap embed)) ↔
      Scheme.admits s (Clause.compile coords cs) := by
  simp only [compile_exact,Clause.compile_exact,legacy_static,legacy_iff]

end Multicycle.Annotations.TimingSyntax
#audit_multicycle
