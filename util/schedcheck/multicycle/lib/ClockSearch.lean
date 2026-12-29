import Multicycle.ProofAudit

/-! Optional publication deadlines and finite diagnostic enumeration.
The limit on an enumeration is separate from the timing requirements. -/

namespace Multicycle.ClockSearch

structure Window where
  lo : Nat := 0
  hi : Option Nat := none
  deriving Repr, DecidableEq

def Window.atClock (n : Nat) : Window := ⟨n,some n⟩

def Window.Contains (w : Window) (n : Nat) : Prop := w.lo ≤ n ∧ n ≤ w.hi.getD n

def Window.values (w : Window) (limit : Nat) :=
  List.range' w.lo (min limit (w.hi.getD limit) + 1 - w.lo)

theorem Window.mem (w : Window) (limit n : Nat) :
    n ∈ w.values limit ↔ w.Contains n ∧ n ≤ limit := by
  simp only [values, Contains, List.mem_range',Nat.one_mul]
  cases w.hi <;> simp only [Option.getD_some,Option.getD_none] <;> constructor
  all_goals first | rintro ⟨i,h,rfl⟩; omega | intro h; exact ⟨n - w.lo,by omega,by omega⟩

variable {I A : Type}

section
variable [DecidableEq I] (limit : Nat)

def assignments (limit : Nat) (bounds : I → Window) : List I → List (I → Nat)
  | [] => [fun _ => 0]
  | x :: xs =>
    let rest := assignments limit bounds xs
    ((bounds x).values limit).flatMap fun n =>
      rest.map fun later i => if i = x then n else later i

private theorem enumerated (bounds : I → Window) (xs : List I) (c : I → Nat) :
    c ∈ assignments limit bounds xs ↔
      (∀ i ∈ xs, c i ∈ (bounds i).values limit) ∧ ∀ i, i ∉ xs → c i = 0 := by
  induction xs generalizing c with
  | nil =>
    simp [assignments,funext_iff]
  | cons x xs ih =>
    simp only [assignments,List.mem_flatMap,List.mem_map,ih]
    constructor
    · rintro ⟨n,hn,r,⟨ok,absent⟩,rfl⟩
      refine ⟨?_,?_⟩
      · intro i mem
        dsimp only
        split
        next eq => subst i; exact hn
        next ne => exact ok i ((List.mem_cons.mp mem).resolve_left ne)
      · intro i missing
        simp only [List.mem_cons,not_or] at missing
        exact (ite_eq_right missing.1).trans (absent i missing.2)
    · rintro ⟨ok,absent⟩
      refine ⟨c x,ok x List.mem_cons_self,fun i => if i ∈ xs then c i else 0,⟨?_,?_⟩,?_⟩
      · intro i mem
        simp only [ite_eq_left mem]
        exact ok i (List.mem_cons_of_mem _ mem)
      · intro i missing
        simp only [ite_eq_right missing]
      · funext i
        dsimp only
        by_cases same : i = x
        · subst i; simp
        by_cases hit : i ∈ xs
        · simp [same,hit]
        · simp [same,hit,absent i (by simp [same,hit])]

theorem assignments_iff (bounds : I → Window) {xs : List I} (full : ∀ i, i ∈ xs)
    (c : I → Nat) :
    c ∈ assignments limit bounds xs ↔
      (∀ i, (bounds i).Contains (c i)) ∧ ∀ i, c i ≤ limit := by
  simp [enumerated,full,Window.mem,forall_and]

end

/-- A value is forced only if at least one assignment survives. -/
def forced? (get : A → Nat) : List A → Option Nat
  | [] => none
  | a :: rest => if rest.all (fun x => get x == get a) then some (get a) else none

theorem forced_iff (get : A → Nat) (xs : List A) (n : Nat) :
    forced? get xs = some n ↔ xs ≠ [] ∧ ∀ x ∈ xs, get x = n := by
  cases xs with
  | nil => simp [forced?]
  | cons a xs =>
    simp only [forced?,List.all_eq_true,beq_iff_eq,List.forall_mem_cons]
    split <;> simp_all <;> grind

end Multicycle.ClockSearch
#audit_multicycle
