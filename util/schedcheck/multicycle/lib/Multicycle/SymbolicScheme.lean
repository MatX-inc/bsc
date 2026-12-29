import Multicycle.ProofAudit

namespace Multicycle.Symbolic

variable {S X : Type}

/-- Static names are fixed by specialization. Runtime names are supplied
by the public context. The two name types can be different. -/
inductive Term (S X : Type) where
  | lit (n : Int)
  | param (name : S)
  | run (name : X)
  | add (a b : Term S X)
  | neg (a : Term S X)

abbrev Val (S : Type) := S → Int

def Term.eval (s : Val S) (x : Val X) : Term S X → Int
  | .lit n => n
  | .param k => s k
  | .run k => x k
  | .add a b => eval s x a + eval s x b
  | .neg a => - eval s x a

def Term.staticOnly : Term S X → Bool
  | .lit _ | .param _ => true
  | .run _ => false
  | .add a b => a.staticOnly && b.staticOnly
  | .neg a => a.staticOnly

def Term.runtimeOnly : Term S X → Bool
  | .lit _ | .run _ => true
  | .param _ => false
  | .add a b => a.runtimeOnly && b.runtimeOnly
  | .neg a => a.runtimeOnly

theorem Term.fixed (s : Val S) (x y : Val X) (a : Term S X) (h : a.staticOnly) :
    eval s x a = eval s y a := by
  induction a <;> simp_all [staticOnly,eval]

theorem Term.independent (s t : Val S) (x : Val X) (a : Term S X) (h : a.runtimeOnly) :
    eval s x a = eval t x a := by
  induction a <;> simp_all [runtimeOnly,eval]

inductive Formula (S X : Type) where
  | top
  | le (a b : Term S X)
  | eq (a b : Term S X)
  | conj (a b : Formula S X)
  | disj (a b : Formula S X)
  | neg (a : Formula S X)

namespace Formula

def holds (s : Val S) (x : Val X) : Formula S X → Prop
  | .top => True
  | .le a b => a.eval s x ≤ b.eval s x
  | .eq a b => a.eval s x = b.eval s x
  | .conj a b => holds s x a ∧ holds s x b
  | .disj a b => holds s x a ∨ holds s x b
  | .neg a => ¬holds s x a

def runtimeOnly : Formula S X → Bool
  | .top => true
  | .le a b | .eq a b => a.runtimeOnly && b.runtimeOnly
  | .conj a b | .disj a b => a.runtimeOnly && b.runtimeOnly
  | .neg a => a.runtimeOnly

theorem independent (s t : Val S) (x : Val X) (p : Formula S X) (h : p.runtimeOnly) :
    holds s x p ↔ holds t x p := by
  induction p with
  | top => rfl
  | le a b | eq a b =>
    simp only [runtimeOnly,Bool.and_eq_true] at h
    simp only [holds,Term.independent s t x a h.1,Term.independent s t x b h.2]
  | conj a b ha hb | disj a b ha hb =>
    simp only [runtimeOnly,Bool.and_eq_true] at h
    simp only [holds,ha h.1,hb h.2]
  | neg a ih => exact not_congr (ih h)

def bot : Formula S X := .neg .top
def implies (a b : Formula S X) : Formula S X := .disj (.neg a) b

def all : List (Formula S X) → Formula S X
  | [] => .top
  | p::ps => .conj p (all ps)

def any : List (Formula S X) → Formula S X
  | [] => bot
  | p::ps => .disj p (any ps)

@[simp] theorem all_exact (s : Val S) (x : Val X) (ps : List (Formula S X)) :
    holds s x (all ps) ↔ ∀ p ∈ ps, holds s x p := by
  induction ps <;> simp [all,holds, *]

@[simp] theorem any_exact (s : Val S) (x : Val X) (ps : List (Formula S X)) :
    holds s x (any ps) ↔ ∃ p ∈ ps, holds s x p := by
  induction ps <;> simp [any,bot,holds, *]

@[simp] theorem implies_exact (s : Val S) (x : Val X) (p q : Formula S X) :
    holds s x (implies p q) ↔ (holds s x p → holds s x q) := by
  simp only [implies,holds]
  by_cases h : holds s x p <;> simp [h]

end Formula

inductive Scheme (S X : Type) where
  | leaf (p : Formula S X)
  | conj (a b : Scheme S X)
  | choice (a b : Scheme S X)
  | hide (name : S) (body : Scheme S X)

def Agrees (hidden : List S) (s t : Val S) := ∀ k, k ∉ hidden → s k = t k

namespace Scheme

def combine : List (Scheme S X) → Scheme S X
  | [] => .leaf .top
  | p::ps => .conj p (combine ps)

def hideAll (names : List S) (p : Scheme S X) := names.foldr Scheme.hide p

def infer (hidden : List S) (children : List (Scheme S X)) (parent : Scheme S X) :=
  hideAll hidden (combine (children ++ [parent]))

variable [DecidableEq S]

def set (s : Val S) (k : S) (v : Int) : Val S := fun j => if j = k then v else s j

def admits (s : Val S) : Scheme S X → Prop
  | .leaf p => ∀ x, p.holds s x
  | .conj a b => admits s a ∧ admits s b
  | .choice a b => admits s a ∨ admits s b
  | .hide k p => ∃ v, admits (set s k v) p

theorem combine_exact (s : Val S) (ps : List (Scheme S X)) :
    admits s (combine ps) ↔ ∀ p ∈ ps, admits s p := by
  induction ps <;> simp [combine,admits,Formula.holds, *]

theorem hiding_exact (s : Val S) (hidden : List S) (p : Scheme S X) :
    admits s (hideAll hidden p) ↔ ∃ t, Agrees hidden s t ∧ admits t p := by
  induction hidden generalizing s with
  | nil =>
    constructor
    · exact fun ok => ⟨s,fun _ _ => rfl,ok⟩
    · rintro ⟨t,same,ok⟩
      exact (show s = t from funext fun k => same k (by simp)) ▸ ok
  | cons k ks ih =>
    change (∃ v, admits (set s k v) (hideAll ks p)) ↔ _
    simp only [ih]
    constructor
    · rintro ⟨v,t,ok,sat⟩
      refine ⟨t,?_,sat⟩
      intro j mem
      simp only [List.mem_cons,not_or] at mem
      simpa [set,mem.1] using ok j mem.2
    · rintro ⟨t,ok,sat⟩
      refine ⟨t k,t,?_,sat⟩
      intro j mem
      by_cases eq : j = k
      · simp [set,eq]
      · simp [set,eq,ok j (by simp [mem,eq])]

theorem inference_exact (s : Val S) (hidden : List S) (children : List (Scheme S X)) (parent : Scheme S X) :
    admits s (infer hidden children parent) ↔
      ∃ t, Agrees hidden s t ∧ (∀ c ∈ children, admits t c) ∧ admits t parent := by
  simp only [infer,hiding_exact,combine_exact,List.forall_mem_append]
  simp

theorem principal (candidate : Val S → Prop) (hidden : List S) (children : List (Scheme S X))
    (parent : Scheme S X) :
    (∀ s, candidate s → ∃ t, Agrees hidden s t ∧ (∀ c ∈ children, admits t c) ∧ admits t parent) ↔
    ∀ s, candidate s → admits s (infer hidden children parent) := by
  simp only [inference_exact]

end Scheme
end Multicycle.Symbolic
#audit_multicycle
