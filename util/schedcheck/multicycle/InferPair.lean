import GeneratedPair

/-! Decode the generated register sites and place them in time using
a chosen PhaseSchedule. Check the method bodies structurally and
relate their local execution to the emitted module relation. -/

open Modular Emit Multicycle.ProtectedCut Multicycle.SparseSchedule
namespace Schedcheck.Multicycle.InferPair
open GeneratedPair (Port plan)
variable {V A M : Type} {span : Nat}

abbrev Cell := Fin (MkPair.nk .reg)

inductive Touch where
  | read (i : Cell)
  | write (i : Cell)
  deriving DecidableEq, Repr

/-- The two ports of a given Reg share one cell. -/
def decode : Port → Touch
  | ⟨⟨.reg,i⟩,.rd _⟩ => .read i
  | ⟨⟨.reg,i⟩,.wr _⟩ => .write i

def accesses (s : MkPair.St) : List Touch :=
  (GeneratedPair.emitted s).map decode

theorem matches_fp (ops : MkPair.Ops V) (E : EqC V) (s : MkPair.St) :
    accesses s = (MkPair.fp ops E s).map decode := by
  rw [GeneratedPair.emitted_eq]
  rfl

theorem rule_idle (r : Fin MkPair.nR) : accesses (.inr r) = [] := by revert r; decide

/-- Preserve site order and multiplicity. Each outer list represents
one owner. A read is the pre-state access of a one-port register. -/
def atOwner (p : PhaseSchedule MkPair.X M A V span) (owner : List (Launch M A)) :
    List (Nat × Touch) :=
  owner.flatMap fun l => (p.body l.method).flatMap fun site =>
    (accesses (.inl site.site.1)).map fun a => (l.start + site.phase.val,a)

def infer (p : PhaseSchedule MkPair.X M A V span) (owners : Launches M A) :=
  owners.map (atOwner p)

theorem atOwner_iff (p : PhaseSchedule MkPair.X M A V span) (owner : List (Launch M A))
    (t : Nat) (a : Touch) :
    (t,a) ∈ atOwner p owner ↔
      ∃ c ∈ owner.flatMap (actual t p.body), a ∈ accesses (.inl c.1) := by
  simp only [atOwner, actual, List.mem_flatMap, List.mem_map, List.mem_filter,
    Prod.mk.injEq, decide_eq_true_eq]
  constructor
  · rintro ⟨l,hl,site,hs,z,hz,time,rfl⟩
    exact ⟨_,⟨l,hl,site,⟨hs,time⟩,rfl⟩,hz⟩
  · rintro ⟨_,⟨l,hl,site,⟨hs,time⟩,rfl⟩,ha⟩
    exact ⟨l,hl,site,hs,a,ha,time,rfl⟩

/-- Every child call in the generated trace is covered at its actual
scheduled clock, for all wires, operands and skipped values. -/
theorem covers (p : PhaseSchedule MkPair.X M A V span) (owner : List (Launch M A))
    (ops : MkPair.Ops V) (E : EqC V) (u : MkPair.St → Nat → V)
    (oc : MkPair.OC V) (w : Wires MkPair.X.M V) (t : Nat)
    (c : MkPair.X.M × V) (issued : c ∈ owner.flatMap (actual t p.body)) :
    ∀ d ∈ trS (MkPair.P ops E u) oc w (.inl c.1),
      (t,decode ⟨d.1,d.2.1⟩) ∈ atOwner p owner := by
  intro d hd
  refine (atOwner_iff p owner t _).mpr ⟨c,issued,?_⟩
  rw [matches_fp ops E]
  exact List.mem_map.mpr ⟨_,MkPair.fpOk ops E u oc w (.inl c.1) d hd,rfl⟩

theorem sample : infer (plan Bool) (GeneratedPair.two 1) =
    [[(0,.read 0),(0,.read 1),(2,.write 0)],[(1,.read 0),(1,.write 1),(1,.write 0)]] := by
  decide

def shifted (d : Fin 3) : PhaseSchedule MkPair.X Bool Bool Bool 3 :=
  { plan Bool with body := fun late => if late then
      [⟨0,(GeneratedPair.total,id)⟩,⟨d,(GeneratedPair.put,id)⟩] else (plan Bool).body false }

def solo : Launches Bool Bool := [[⟨true,false,0⟩]]

/-- The generated module is identical. Both placements pass on the
same solo request. A second owner at +1 distinguishes the two. -/
theorem two_placements :
    checkTimedCalls (shifted 1).rows solo 3 = true ∧
    checkTimedCalls (shifted 2).rows solo 3 = true ∧
    infer (shifted 1) solo ≠ infer (shifted 2) solo ∧
    checkTimedCalls (shifted 1).rows (GeneratedPair.two 1) 3 = false ∧
    checkTimedCalls (shifted 2).rows (GeneratedPair.two 1) 3 = true := by decide

/- The result cell is local to this invocation. For a multi-operation
trace it must be indexed by the producing occurrence. -/
abbrev File (V : Type) := Store (Option Cell) V
abbrev Program (V : Type) := Prog MkPair.I (fun j => (MkPair.CI j).M) V

def put (s : File V) (i : Cell) (x : V) : File V
  | none => s none
  | some j => if j = i then x else s (some j)

def finish (s : File V) (v : V) : File V
  | none => v
  | some i => s (some i)

/-- Writes have an unspecified return. Use the argument as a
representative only where the continuation ignores that return. -/
def execute : Program V → File V → Option (File V)
  | .ret v, s => some (finish s v)
  | .fail, _ => none
  | .call j m x k, s =>
    match decode ⟨j,m⟩ with
    | .read i => execute (k (s (some i))) s
    | .write i => execute (k x) (put s i x)

/-- A is the set whose current values are known to agree. A write
extends it. On each successful path every advertised write must be
known, including a skipped write whose old value must then be read. -/
inductive Valid (W : Cell → Prop) : (Cell → Prop) → Program V → Prop where
  | ret {A : Cell → Prop} {v : V} (known : ∀ i, W i → A i) : Valid W A (.ret v)
  | fail {A : Cell → Prop} : Valid W A .fail
  | read {A : Cell → Prop} {i : Cell} {x : V} {k : V → Program V}
      (use : A i) (next : ∀ v, Valid W A (k v)) :
      Valid W A (.call ⟨.reg,i⟩ Reg.read x k)
  | write {A : Cell → Prop} {i : Cell} {x : V} {k : V → Program V}
      (use : W i) (ignore : ∀ v, k v = k x) (next : Valid W (fun j => j = i ∨ A j) (k x)) :
      Valid W A (.call ⟨.reg,i⟩ Reg.write x k)

def input (known : Cell → Prop) : Option Cell → Prop
  | none => False
  | some i => known i

def output (wr : Cell → Prop) : Option Cell → Prop
  | none => True
  | some i => wr i

theorem Valid.locality {W A : Cell → Prop} {p : Program V} (valid : Valid W A p) :
    Local (input A) (output W) (execute p) := by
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
  | @read A i x k use next ih =>
    constructor
    · intro s u eq
      exact (ih (s (some i))).frame eq
    · intro s t same
      have value := same (some i) use
      simp only [execute,decode,Reg.read,value]
      exact (ih (t (some i))).reads same
  | @write A i x k use ignore next ih =>
    constructor
    · intro s u eq j untouched
      have frame := ih.frame (s := put s i x) eq j untouched
      rw [frame]
      cases j with
      | none => rfl
      | some a =>
        have diff : a ≠ i := by intro e; subst a; exact untouched use
        simp [put,diff]
    · intro s t same
      apply ih.reads (s := put s i x) (t := put t i x)
      intro j known
      cases j with
      | none => exact False.elim known
      | some a =>
        by_cases e : a = i
        · simp [put,e]
        · have old := (show a = i ∨ A a from known).resolve_left e
          simp [put,e,same (some a) old]

abbrev reads (m : MkPair.X.M) (i : Cell) := Touch.read i ∈ accesses (.inl m)
abbrev writes (m : MkPair.X.M) (i : Cell) := Touch.write i ∈ accesses (.inl m)

variable (ops : MkPair.Ops V) (E : EqC V) (u : MkPair.St → Nat → V)

/-- Inspect the actual monadic body with arbitrary replies from
the children. A data-dependent branch need not give the same list
for all replies. The equality below is specific to this module. -/
def walk (reply : Nat → V) (n : Nat) : Program V → List Touch
  | .ret _ | .fail => []
  | .call j m _ k => decode ⟨j,m⟩ :: walk reply (n+1) (k (reply n))

theorem program_accesses (m : MkPair.X.M) (x : V) (reply : Nat → V) :
    walk reply 0 ((MkPair.P ops E u).body m x) = accesses (.inl m) := by
  have all : m = 0 ∨ m = 1 ∨ m = 2 := by revert m; decide
  rcases all with rfl | rfl | rfl <;> rfl

/-- Check availability, write coverage and unused write replies
structurally. The method cases only reduce the emitted dispatch. -/
theorem checked (m : MkPair.X.M) (x : V) :
    Valid (writes m) (reads m) ((MkPair.P ops E u).body m x) := by
  have all : m = 0 ∨ m = 1 ∨ m = 2 := by revert m; decide
  rcases all with rfl | rfl | rfl
  all_goals
    repeat' first
      | exact .ret (by decide)
      | refine .read (by decide) ?_; intro v
      | refine .write (by decide) (fun _ => rfl) ?_

theorem succeeds (m : MkPair.X.M) (x : V) (s : File V) :
    ∃ out, execute ((MkPair.P ops E u).body m x) s = some out := by
  have all : m = 0 ∨ m = 1 ∨ m = 2 := by revert m; decide
  rcases all with rfl | rfl | rfl <;> exact ⟨_,rfl⟩

theorem inferred_local (m : MkPair.X.M) (x : V) :
    Local (input (reads m)) (output (writes m)) (execute ((MkPair.P ops E u).body m x)) :=
  (checked ops E u m x).locality

variable (lv : MkPair.Leaves V ops.toB) (sub : MkPair.Subs V)

abbrev Registers := (j : MkPair.I) → (MkPair.implK ops lv sub j).S

def pack (s : File V) : Registers ops lv sub
  | ⟨.reg,i⟩ => s (some i)

private theorem pack_finish (s : File V) (v : V) :
    pack ops lv sub (finish s v) = pack ops lv sub s := by
  funext j
  rcases j with ⟨κ,i⟩
  cases κ
  rfl

private theorem pack_write (s : File V) (i : Cell) (x : V) :
    upd (pack ops lv sub s) ⟨.reg,i⟩ x = pack ops lv sub (put s i x) := by
  funext j
  rcases j with ⟨κ,j⟩
  cases κ
  by_cases eq : j = i
  · subst j
    erw [upd_same]
    change x = if i = i then x else s (some i)
    simp
  · have diff : (⟨.reg,j⟩ : MkPair.I) ≠ ⟨.reg,i⟩ :=
      fun e => eq (eq_of_heq (Sigma.mk.inj e).2)
    erw [upd_ne _ _ diff]
    change s (some j) = if j = i then x else s (some j)
    simp [eq]

private theorem pack_read (s : File V) (i : Cell) :
    upd (pack ops lv sub s) ⟨.reg,i⟩ (s (some i)) = pack ops lv sub s := by
  rw [pack_write]
  congr 1
  funext j
  cases j with
  | none => rfl
  | some a => by_cases eq : a = i <;> simp [put,eq]

variable (sk : (j : MkPair.I) → (MkPair.implK ops lv sub j).U)

section
variable {P : Parent V} {impl : (j : P.I) → Modular.Module V (P.CI j)}
  {s t : (j : P.I) → (impl j).S} {r : V}

private theorem ret_inv {x : V} (h : RunP P impl (.ret x) s r t) : r = x ∧ t = s := by
  cases h
  exact ⟨rfl,rfl⟩

private theorem fail_inv (h : RunP P impl .fail s r t) : False := by cases h

private theorem call_inv {j : P.I} {m : (P.CI j).M} {x : V}
    {k : V → Prog P.I (fun j => (P.CI j).M) V}
    (h : RunP P impl (.call j m x k) s r t) :
    ∃ v next, (impl j).meth m x (s j) v next ∧
      RunP P impl (k v) (@upd P.I P.decI _ s j next) r t := by
  cases h with
  | call h rest => exact ⟨_,_,h,rest⟩
end

/-- All children are registers, whose state survives clock cleanup. -/
theorem clean_eq (st : Registers ops lv sub) :
    (MkPair.modU ops E lv sub).clean st = st := by
  funext j
  rcases j with ⟨κ,i⟩
  cases κ
  rfl

/-- The only parent rule returns immediately and the register
children have no rules. No register access is hidden by their erasure. -/
theorem rule_unchanged (r : (MkPair.modU ops E lv sub).R) (st out : Registers ops lv sub)
    (ran : (MkPair.modU ops E lv sub).rule (u,sk) r st out) : out = st := by
  rcases r with r | ⟨⟨κ,i⟩,r⟩
  · have zero : r = (0 : Fin MkPair.nR) := MkPair.fin1 r
    subst r
    obtain ⟨v,exec⟩ := ran
    change RunP (MkPair.P ops E u) (fun j => (MkPair.implK ops lv sub j).at (sk j))
      (.ret ops.z) st v out at exec
    exact (ret_inv exec).2
  · cases κ
    exact nomatch r

theorem run_iff {W A : Cell → Prop} {p : Program V} (valid : Valid W A p)
    (s : File V) (v : V) (final : Registers ops lv sub) :
    RunP (MkPair.P ops E u) (fun j => (MkPair.implK ops lv sub j).at (sk j))
      p (pack ops lv sub s) v final ↔
    ∃ out, execute p s = some out ∧ out none = v ∧ pack ops lv sub out = final := by
  induction valid generalizing s v final with
  | ret known =>
    constructor
    · intro run
      obtain ⟨rfl,rfl⟩ := ret_inv run
      exact ⟨_,rfl,rfl,pack_finish ops lv sub _ _⟩
    · rintro ⟨out,ran,rfl,rfl⟩
      cases Option.some.inj ran
      rw [pack_finish]
      exact .ret ..
  | fail =>
    constructor
    · intro run; exact False.elim (fail_inv run)
    · rintro ⟨out,eq,_⟩; contradiction
  | @read A i x k use next ih =>
    constructor
    · intro run
      obtain ⟨r,nextState,meth,tail⟩ := call_inv run
      change r = s (some i) ∧ nextState = s (some i) at meth
      obtain ⟨rfl,rfl⟩ := meth
      erw [pack_read] at tail
      exact (ih (s (some i)) s v final).mp tail
    · intro eq
      refine .call (s1 := s (some i)) (v := s (some i)) ⟨rfl,rfl⟩ ?_
      erw [pack_read]
      exact (ih (s (some i)) s v final).mpr eq
  | @write A i x k use ignore next ih =>
    constructor
    · intro run
      obtain ⟨r,nextState,meth,tail⟩ := call_inv run
      change nextState = x at meth
      subst nextState
      erw [ignore, pack_write] at tail
      exact (ih (put s i x) v final).mp tail
    · intro eq
      refine .call (s1 := x) (v := x) (by change x = x; rfl) ?_
      erw [pack_write]
      exact (ih (put s i x) v final).mpr eq

/-- Relate the local transition to exactly the emitted module's
method relation, including its result and both final registers. -/
theorem method_iff (m : MkPair.X.M) (x : V) (s : File V) (v : V) (final : Registers ops lv sub) :
    (MkPair.modU ops E lv sub).meth (u,sk) m x (pack ops lv sub s) v final ↔
    ∃ out, execute ((MkPair.P ops E u).body m x) s = some out ∧
      out none = v ∧ pack ops lv sub out = final :=
  run_iff ops E u lv sub sk (checked ops E u m x) s v final

end Schedcheck.Multicycle.InferPair
