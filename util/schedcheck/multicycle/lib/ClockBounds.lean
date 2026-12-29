import Multicycle.ProofAudit

/-! Lower bounds on a finite set of clocks. An edge gives a signed
minimum separation. Synchronous Bellman–Ford relaxation computes the
least feasible clocks without enumerating any clock domains. -/
namespace Multicycle.ClockSearch

structure Edge (I : Type) where
  src : I
  dst : I
  delay : Int
  deriving Repr, DecidableEq

namespace Edge
variable {I : Type}

def Holds (p : I → Nat) (e : Edge I) : Prop :=
  (p e.src : Int) + e.delay ≤ p e.dst

variable [DecidableEq I] (names : List I) (es : List (Edge I)) (lo : I → Nat)

/-- Materialize one round so that reading a predecessor in the next
round does not recursively reevaluate earlier rounds. -/
private def save (p : I → Nat) : I → Nat :=
  let cells := names.map fun x => (x,p x)
  fun i => (cells.lookup i).getD 0

private theorem read (p : I → Nat) (i : I) (mem : i ∈ names) :
    save names p i = p i := by
  induction names with
  | nil => contradiction
  | cons x xs ih =>
    by_cases eq : i = x
    · subst i; simp [save]
    simpa [save,List.lookup_cons,beq_eq_false_iff_ne.mpr eq] using ih ((List.mem_cons.mp mem).resolve_left eq)

private def incoming (p : I → Nat) (i : I) : List Nat :=
  p i :: es.map fun e => if e.dst = i then ((p e.src : Int) + e.delay).toNat else 0

private def relax (p : I → Nat) (i : I) : Nat :=
  (incoming es p i).max?.getD 0

private theorem maximum (p : I → Nat) (i : I) :
    relax es p i ∈ incoming es p i ∧ ∀ v ∈ incoming es p i, v ≤ relax es p i := by
  unfold relax
  cases h : (incoming es p i).max? with
  | none => simp [incoming] at h
  | some n => exact List.max?_eq_some_iff.mp h

private def rounds : Nat → I → Nat
  | 0 => lo
  | n+1 => save names (relax es (rounds n))

variable (full : ∀ i, i ∈ names)
include full

private theorem step (n : Nat) (i : I) :
    rounds names es lo (n+1) i = relax es (rounds names es lo n) i :=
  read names _ i (full i)

private theorem rises (n : Nat) (i : I) :
    rounds names es lo n i ≤ rounds names es lo (n+1) i := by
  rw [step names es lo full]
  exact (maximum es _ _).2 _ List.mem_cons_self

private theorem propagated (n : Nat) (e : Edge I) (h : e ∈ es) :
    (rounds names es lo n e.src : Int) + e.delay ≤ rounds names es lo (n+1) e.dst := by
  rw [step names es lo full]
  have le := (maximum es (rounds names es lo n) e.dst).2 _
    (List.mem_cons_of_mem _ (List.mem_map_of_mem (f := fun a : Edge I =>
      if a.dst = e.dst then ((rounds names es lo n a.src : Int) + a.delay).toNat else 0) h))
  simp only [ite_true] at le
  omega

/-- A rise must come from a tight incoming edge. -/
private theorem predecessor (n : Nat) (i : I)
    (rise : rounds names es lo n i < rounds names es lo (n+1) i) :
    ∃ e ∈ es, e.dst = i ∧
      (rounds names es lo n e.src : Int) + e.delay = rounds names es lo (n+1) i := by
  have mem := (maximum es (rounds names es lo n) i).1
  rw [← step names es lo full] at mem
  obtain ⟨e,he,eq⟩ := List.mem_map.mp ((List.mem_cons.mp mem).resolve_left (by omega))
  split at eq
  next dst => exact ⟨e,he,dst,by omega⟩
  next => omega

variable {q : I → Nat} (feasible : ∀ e ∈ es, Holds q e)
include feasible

/-- Trace a strict increase backwards. Relative to a feasible schedule
q, slack cannot increase while following tight predecessors backwards.
A repeated method would have *greater* slack at its earlier visit. -/
private theorem path (n : Nat) (i : I)
    (rise : rounds names es lo n i < rounds names es lo (n+1) i) :
    ∃ xs : List I, xs.Nodup ∧ xs.length = n+1 ∧
      ∀ j ∈ xs, (q j : Int) - rounds names es lo n j ≤
        (q i : Int) - rounds names es lo (n+1) i := by
  induction n generalizing i with
  | zero =>
    obtain ⟨e,he,rfl,tight⟩ := predecessor names es lo full 0 i rise
    have fit := feasible e he
    unfold Holds at fit
    exact ⟨[e.src],by simp,rfl,by simpa using
      (show (q e.src : Int) - rounds names es lo 0 e.src ≤
        (q e.dst : Int) - rounds names es lo (0+1) e.dst by omega)⟩
  | succ n ih =>
    obtain ⟨e,he,rfl,tight⟩ := predecessor names es lo full (n+1) i rise
    have fit := feasible e he
    unfold Holds at fit
    have prev := propagated names es lo full n e he
    have up : rounds names es lo n e.src < rounds names es lo (n+1) e.src := by omega
    obtain ⟨xs,nd,len,bound⟩ := ih e.src up
    have fresh : e.src ∉ xs := by
      intro mem
      have := bound _ mem
      omega
    refine ⟨e.src :: xs,List.nodup_cons.mpr ⟨fresh,nd⟩,by simp [len],?_⟩
    intro j hj
    rcases List.mem_cons.mp hj with rfl | mem
    · omega
    have := bound _ mem
    have := rises names es lo full n j
    omega

/-- Each feasible assignment bounds all intermediate clocks. -/
private theorem limits (init : ∀ i, lo i ≤ q i) (n : Nat) (i : I) :
    lo i ≤ rounds names es lo n i ∧ rounds names es lo n i ≤ q i := by
  induction n generalizing i with
  | zero => exact ⟨Nat.le_refl _,init i⟩
  | succ n ih =>
    have le := rises names es lo full n i
    refine ⟨Nat.le_trans (ih i).1 le,?_⟩
    by_cases up : rounds names es lo n i < rounds names es lo (n+1) i
    · obtain ⟨e,he,rfl,tight⟩ := predecessor names es lo full n i up
      have fit := feasible e he
      unfold Holds at fit
      have := (ih e.src).2
      omega
    have := (ih i).2
    omega

omit full feasible in
def propagate : I → Nat := rounds names es lo names.length

/-- After one round per name every edge holds. Another strict increase
would require more distinct predecessors than there are names. -/
theorem least (init : ∀ i, lo i ≤ q i) :
    (∀ e ∈ es, Holds (propagate names es lo) e) ∧
      ∀ i, lo i ≤ propagate names es lo i ∧ propagate names es lo i ≤ q i := by
  refine ⟨?_,limits names es lo full feasible init names.length⟩
  intro e he
  have le := propagated names es lo full names.length e he
  unfold Holds propagate
  apply Int.le_trans le
  apply Int.ofNat_le.mpr
  apply Nat.le_of_not_gt
  intro rise
  obtain ⟨xs,nd,len,_⟩ := path names es lo full feasible _ _ rise
  have := nd.length_le_of_subset (l₂ := names) fun {i} _ => full i
  omega

end Edge
end Multicycle.ClockSearch
#audit_multicycle
