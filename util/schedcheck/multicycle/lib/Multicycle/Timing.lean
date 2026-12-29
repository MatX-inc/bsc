import Multicycle.Projection

namespace Multicycle.Timing
open Projection

inductive Axis where | clock | phase deriving DecidableEq, Repr
abbrev Val (V : Type) := V × Axis → Int
abbrev Profile (V : Type) := List (Graph (V × Axis))
def Admits (s : Val V) (p : Profile V) := ∃ g ∈ p, Sat s g

inductive Clause (V : Type) where
  | before (a b : V)
  | notAfter (a b : V)
  | cycles (a b : V) (lo hi : Int)

def lePhase (s : Val V) (a b : V) (slack : Int) :=
  s (a,.clock) < s (b,.clock) ∨
    (s (a,.clock) = s (b,.clock) ∧ s (a,.phase) ≤ s (b,.phase) + slack)

def Meaning (s : Val V) : Clause V → Prop
  | .before a b => lePhase s a b (-1)
  | .notAfter a b => lePhase s a b 0
  | .cycles a b lo hi => lo ≤ s (b,.clock) - s (a,.clock) ∧ s (b,.clock) - s (a,.clock) ≤ hi

def edge (a b : V) (axis : Axis) (k : Int) : Edge (V × Axis) := ⟨(a,axis),(b,axis),k⟩

def order (a b : V) (slack : Int) : Profile V :=
  [⟨true,[edge b a .clock (-1)]⟩,
   ⟨true,[edge b a .clock 0,edge a b .clock 0,edge b a .phase slack]⟩]

def compile : Clause V → Profile V
  | .before a b => order a b (-1)
  | .notAfter a b => order a b 0
  | .cycles a b lo hi => [⟨true,[edge b a .clock (-lo),edge a b .clock hi]⟩]

theorem compile_exact (s : Val V) (c : Clause V) :
    Admits s (compile c) ↔ Meaning s c := by
  cases c <;> simp [compile, Admits, Meaning, order, lePhase, Sat, holds, edge] <;> omega

def both (p q : Profile V) : Profile V :=
  p.flatMap fun a => q.map fun b => ⟨a.ok && b.ok,a.edges ++ b.edges⟩

theorem both_exact (s : Val V) (p q : Profile V) :
    Admits s (both p q) ↔ Admits s p ∧ Admits s q := by
  simp only [Admits, both, List.mem_flatMap, List.mem_map]
  constructor
  · rintro ⟨_,⟨a,ha,b,hb,rfl⟩,ok,all⟩
    rw [Bool.and_eq_true] at ok
    rw [List.forall_mem_append] at all
    exact ⟨⟨a,ha,ok.1,all.1⟩,⟨b,hb,ok.2,all.2⟩⟩
  · rintro ⟨⟨a,ha,oa,ea⟩,⟨b,hb,ob,eb⟩⟩
    exact ⟨_,⟨a,ha,b,hb,rfl⟩,(by simp [oa,ob]),List.forall_mem_append.mpr ⟨ea,eb⟩⟩

def clauses : List (Clause V) → Profile V
  | [] => [⟨true,[]⟩]
  | c :: cs => both (compile c) (clauses cs)

theorem clauses_exact (s : Val V) (cs : List (Clause V)) :
    Admits s (clauses cs) ↔ ∀ c ∈ cs, Meaning s c := by
  induction cs with
  | nil => simp [Admits, Sat, clauses]
  | cons c cs ih => simp [clauses,both_exact,compile_exact,ih]

def reindex (f : A → B) (g : Graph A) : Graph B :=
  ⟨g.ok, g.edges.map fun e => ⟨f e.src,f e.dst,e.weight⟩⟩

theorem reindex_exact (s : B → Int) (f : A → B) (g : Graph A) :
    Sat s (reindex f g) ↔ Sat (s ∘ f) g := by simp [Sat,holds,reindex]

def coordinates : Option V × Axis → Option (Option (V × Axis))
  | (none,.clock) => none
  | (none,.phase) => some none
  | (some v,a) => some (some (v,a))

def extend (s : Val V) (clock phase : Int) : Val (Option V) :=
  assign (assign s phase) clock ∘ coordinates

def hideEvent (p : Profile (Option V)) : Profile V :=
  p.map fun g => hide (hide (reindex coordinates g))

theorem hideEvent_exact (s : Val V) (p : Profile (Option V)) :
    Admits s (hideEvent p) ↔ ∃ clock phase, Admits (extend s clock phase) p := by
  constructor
  · rintro ⟨_, h, hs⟩
    obtain ⟨g,hg,rfl⟩ := List.mem_map.mp h
    obtain ⟨phase,hp⟩ := (hide_exact _ _).mp hs
    obtain ⟨clock,hc⟩ := (hide_exact _ _).mp hp
    exact ⟨clock,phase,g,hg,(reindex_exact _ _ _).mp hc⟩
  · rintro ⟨clock,phase,g,hg,h⟩
    exact ⟨_,List.mem_map_of_mem hg,(hide_exact _ _).mpr
      ⟨phase,(hide_exact _ _).mpr ⟨clock,(reindex_exact _ _ _).mpr h⟩⟩⟩

theorem principal_export (cs : List (Clause (Option V))) (candidate : Val V → Prop)
    (sound : ∀ s, candidate s → ∃ c p, ∀ k ∈ cs, Meaning (extend s c p) k) :
    ∀ s, candidate s → Admits s (hideEvent (clauses cs)) := by
  intro s h
  obtain ⟨c,p,w⟩ := sound s h
  exact (hideEvent_exact _ _).mpr ⟨c,p,(clauses_exact _ _).mpr w⟩

/-- Using one timing assignment for both contexts preserves correlations. -/
theorem uniform_context (s : Val V) (x y : Profile (Option V)) :
    Admits s (hideEvent (both x y)) ↔
      ∃ c p, Admits (extend s c p) x ∧ Admits (extend s c p) y := by
  simp only [hideEvent_exact,both_exact]

end Multicycle.Timing
