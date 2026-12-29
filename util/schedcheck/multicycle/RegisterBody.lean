import MethodUse
import Scan

/-! One adapter for register-only schedcheck modules. The static list
    comes from the emitted site keys. The locality and semantic proofs
    inspect the actual program for each method, including continuations. -/

open Modular Multicycle.Annotations Multicycle.ProtectedCut

namespace Schedcheck.Multicycle.MethodBody.Register

variable {K V I : Type} {CM : I → Type}

inductive Touch (K : Type) where
  | read (i : K)
  | write (i : K)
  deriving DecidableEq, Repr

def access (sites : List (Touch K)) : Horizon.Access K where
  reads := sites.filterMap fun | .read i => some i | .write _ => none
  writes := sites.filterMap fun | .write i => some i | .read _ => none

abbrev Ports (CM : I → Type) (K : Type) := (Σ j, CM j) → Touch K

def walk (port : Ports CM K) (reply : Nat → V) (n : Nat) : Prog I CM V → List (Touch K)
  | .ret _ | .fail => []
  | .call j m _ k => port ⟨j,m⟩ :: walk port reply (n+1) (k (reply n))

variable [DecidableEq K]

def put (s : File K V) (i : K) (x : V) : File K V
  | none => s none
  | some j => if j = i then x else s (some j)

def finish (s : File K V) (v : V) : File K V
  | none => v
  | some i => s (some i)

/- Writes have an unspecified return. Use the argument as a
representative only where the continuation ignores that return. -/
variable (port : Ports CM K)

def execute : Prog I CM V → File K V → Option (File K V)
  | .ret v, s => some (finish s v)
  | .fail, _ => none
  | .call j m x k, s =>
    match port ⟨j,m⟩ with
    | .read i => execute (k (s (some i))) s
    | .write i => execute (k x) (put s i x)

/-- A is the set whose current values are known to agree. A write
extends it. On each successful path every advertised write must be
known, including a skipped write whose old value must then be read. -/
inductive Valid (port : Ports CM K) (W : K → Prop) : (K → Prop) → Prog I CM V → Prop where
  | ret {A : K → Prop} {v : V} (known : ∀ i, W i → A i) : Valid port W A (.ret v)
  | fail {A : K → Prop} : Valid port W A .fail
  | read {A : K → Prop} {j : I} {m : CM j} {i : K} {x : V} {k : V → Prog I CM V}
      (site : port ⟨j,m⟩ = .read i) (use : A i) (next : ∀ v, Valid port W A (k v)) :
      Valid port W A (.call j m x k)
  | write {A : K → Prop} {j : I} {m : CM j} {i : K} {x : V} {k : V → Prog I CM V}
      (site : port ⟨j,m⟩ = .write i) (use : W i) (ignore : ∀ v, k v = k x) (next : Valid port W (fun j => j = i ∨ A j) (k x)) :
      Valid port W A (.call j m x k)

def input (known : K → Prop) : Option K → Prop
  | none => False
  | some i => known i

def output (wr : K → Prop) : Option K → Prop
  | none => True
  | some i => wr i

variable {port}

theorem Valid.locality {W A : K → Prop} {p : Prog I CM V} (valid : Valid port W A p) :
    Local (input A) (output W) (execute port p) := by
  induction valid with
  | ret known =>
    constructor
    · intro s u eq j untouched
      cases Option.some.inj eq
      cases j with
      | none => exact False.elim (untouched trivial)
      | some i => rfl
    · intro s t same
      refine ⟨by simp [execute], ?_⟩
      intro u v left right j writes
      cases Option.some.inj left
      cases Option.some.inj right
      cases j with
      | none => rfl
      | some i => exact same (some i) (known i writes)
  | fail =>
    constructor
    · intro s u eq; contradiction
    · intro s t _; exact ⟨Iff.rfl, by intro _ _ h; contradiction⟩
  | @read A j m i x k site use next ih =>
    constructor
    · intro s u eq
      rw [execute,site] at eq
      exact (ih (s (some i))).frame eq
    · intro s t same
      have value := same (some i) use
      simp only [execute,site,value]
      exact (ih (t (some i))).reads same
  | @write A j m i x k site use ignore next ih =>
    constructor
    · intro s u eq j untouched
      rw [execute,site] at eq
      have frame := ih.frame (s := put s i x) eq j untouched
      rw [frame]
      cases j with
      | none => rfl
      | some a =>
        have diff : a ≠ i := by intro e; subst a; exact untouched use
        simp [put,diff]
    · intro s t same
      simp only [execute,site]
      apply ih.reads (s := put s i x) (t := put t i x)
      intro j known
      cases j with
      | none => exact False.elim known
      | some a =>
        by_cases e : a = i
        · simp [put,e]
        · have old := (show a = i ∨ A a from known).resolve_left e
          simp [put,e,same (some a) old]


/-- Construct one method from an emitted program. Each proof is local
    to a single dispatch case, for arbitrary arguments and register files. -/
def method (port : Ports CM K) (a : Horizon.Access K) (body : V → Prog I CM V)
    (valid : ∀ x, Valid port (· ∈ a.writes) (· ∈ a.reads) (body x))
    (total : ∀ x s, ∃ out, execute port (body x) s = some out) : Method a V where
  exec x := execute port (body x)
  total := total
  locality x := (valid x).locality

section
variable {P : Parent V} {impl : (j : P.I) → Modular.Module V (P.CI j)}

abbrev Registers (P : Parent V) (impl : (j : P.I) → Modular.Module V (P.CI j)) :=
  (j : P.I) → (impl j).S

/-- The only facts required of the register leaves. A write has an
    unconstrained return, which the program must ignore. -/
structure Bank (P : Parent V) (impl : (j : P.I) → Modular.Module V (P.CI j))
    (port : Ports (fun j => (P.CI j).M) K) where
  pack : File K V → Registers P impl
  done : ∀ s x, pack (finish s x) = pack s
  read : ∀ j m i, port ⟨j,m⟩ = .read i → ∀ x s v t,
    (∃ y, (impl j).meth m x (pack s j) v y ∧ @upd P.I P.decI _ (pack s) j y = t) ↔
      v = s (some i) ∧ pack s = t
  write : ∀ j m i, port ⟨j,m⟩ = .write i → ∀ x s v t,
    (∃ y, (impl j).meth m x (pack s j) v y ∧ @upd P.I P.decI _ (pack s) j y = t) ↔
      pack (put s i x) = t

variable {keys : Ports (fun j => (P.CI j).M) K} (bank : Bank P impl keys)

private theorem call_iff {j : P.I} {m : (P.CI j).M} {x : V}
    {k : V → Prog P.I (fun j => (P.CI j).M) V} {s t : Registers P impl} {r : V} :
    RunP P impl (.call j m x k) s r t ↔ ∃ v next,
      (∃ y, (impl j).meth m x (s j) v y ∧ @upd P.I P.decI _ s j y = next) ∧
      RunP P impl (k v) next r t := by
  constructor
  · intro run
    cases run with
    | call h rest => exact ⟨_,_,⟨_,h,rfl⟩,rest⟩
  · rintro ⟨v,_,⟨_,h,rfl⟩,rest⟩
    exact .call h rest

/-- The register interpreter and the emitted atomic method have the
    same possible results and post-states, in both directions. -/
theorem run_iff {W A : K → Prop} {p : Prog P.I (fun j => (P.CI j).M) V}
    (valid : Valid keys W A p) (s : File K V) (v : V) (final : Registers P impl) :
    RunP P impl p (bank.pack s) v final ↔
      ∃ out, execute keys p s = some out ∧ out none = v ∧ bank.pack out = final := by
  induction valid generalizing s v final with
  | ret known =>
    constructor
    · intro run; cases run; exact ⟨_,rfl,rfl,bank.done _ _⟩
    · rintro ⟨out,ran,rfl,rfl⟩
      cases Option.some.inj ran
      rw [bank.done]
      exact .ret ..
  | fail =>
    constructor
    · intro run; cases run
    · rintro ⟨_,eq,_⟩; contradiction
  | @read A j m i x k site use next ih =>
    rw [call_iff,execute,site]
    simp only [bank.read j m i site]
    constructor
    · rintro ⟨_,_,⟨rfl,rfl⟩,tail⟩
      exact (ih _ _ _ _).mp tail
    · intro eq
      exact ⟨_,_,⟨rfl,rfl⟩,(ih _ _ _ _).mpr eq⟩
  | @write A j m i x k site use ignore next ih =>
    rw [call_iff,execute,site]
    simp only [bank.write j m i site]
    constructor
    · rintro ⟨v',_,rfl,tail⟩
      rw [ignore] at tail
      exact (ih _ _ _).mp tail
    · intro eq
      exact ⟨x,_,rfl,(ih _ _ _).mpr eq⟩

end
end Schedcheck.Multicycle.MethodBody.Register
