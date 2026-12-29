import GeneratedPair
import MkPairMethods

/-! Decode the generated register sites and place them in time using
a chosen PhaseSchedule. Check the method bodies structurally and
relate their local execution to the emitted module relation. -/

open Modular Emit Multicycle.ProtectedCut Multicycle.SparseSchedule
namespace Schedcheck.Multicycle.InferPair
open GeneratedPair (Port plan)
variable {V A M : Type} {span : Nat}

abbrev Cell := Fin (MkPair.nk .reg)

abbrev Touch := MethodBody.Register.Touch Cell
abbrev Touch.read := MethodBody.Register.Touch.read (K := Cell)
abbrev Touch.write := MethodBody.Register.Touch.write (K := Cell)
abbrev decode : Port → Touch := MkPairMethods.decode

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
  (GeneratedPair.program Bool).schedule d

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

/- The timed-call development uses predicates over individual touches.
    Share the interpreter and its simulation proof with every supplier. -/
abbrev put := MethodBody.Register.put (K := Cell) (V := V)
abbrev finish := MethodBody.Register.finish (K := Cell) (V := V)
abbrev execute := MethodBody.Register.execute (V := V) decode
abbrev Valid := MethodBody.Register.Valid (V := V) decode
export MethodBody.Register (input output)

abbrev reads (m : MkPair.X.M) (i : Cell) := Touch.read i ∈ accesses (.inl m)
abbrev writes (m : MkPair.X.M) (i : Cell) := Touch.write i ∈ accesses (.inl m)

variable (ops : MkPair.Ops V) (E : EqC V) (u : MkPair.St → Nat → V)

abbrev walk := MethodBody.Register.walk (V := V) decode

theorem program_accesses (m : MkPair.X.M) (x : V) (reply : Nat → V) :
    walk reply 0 ((MkPair.P ops E u).body m x) = accesses (.inl m) :=
  MkPairMethods.program ops E u m x reply

theorem checked (m : MkPair.X.M) (x : V) :
    Valid (writes m) (reads m) ((MkPair.P ops E u).body m x) := by
  have same : ∀ m : MkPair.X.M, ∀ i : Cell,
      (reads m i ↔ i ∈ (MethodBody.Register.access (MkPairMethods.sites m)).reads) ∧
      (writes m i ↔ i ∈ (MethodBody.Register.access (MkPairMethods.sites m)).writes) := by decide
  rw [show writes m = _ from funext (fun i => propext (same m i).2),
      show reads m = _ from funext (fun i => propext (same m i).1)]
  exact MkPairMethods.valid ops E u m x

theorem succeeds (m : MkPair.X.M) (x : V) (s : File V) :
    ∃ out, execute ((MkPair.P ops E u).body m x) s = some out :=
  (MkPairMethods.bodies ops E u (fun _ => {}) (fun _ => {}) m).total x s

theorem inferred_local (m : MkPair.X.M) (x : V) :
    Local (input (reads m)) (output (writes m)) (execute ((MkPair.P ops E u).body m x)) :=
  (checked ops E u m x).locality

variable (lv : MkPair.Leaves V ops.toB) (sub : MkPair.Subs V)

abbrev Registers := (j : MkPair.I) → (MkPair.implK ops lv sub j).S

abbrev pack := MkPairMethods.pack ops lv sub

variable (sk : (j : MkPair.I) → (MkPair.implK ops lv sub j).U)

theorem clean_eq (st : Registers ops lv sub) :
    (MkPair.modU ops E lv sub).clean st = st :=
  MkPairMethods.clean ops E lv sub st

theorem rule_unchanged (r : (MkPair.modU ops E lv sub).R) (st out : Registers ops lv sub)
    (ran : (MkPair.modU ops E lv sub).rule (u,sk) r st out) : out = st :=
  MkPairMethods.idle ops E u lv sub sk r st out ran

theorem run_iff {W A : Cell → Prop} {p : Program V} (valid : Valid W A p)
    (s : File V) (v : V) (final : Registers ops lv sub) :
    RunP (MkPair.P ops E u) (fun j => (MkPair.implK ops lv sub j).at (sk j))
      p (pack ops lv sub s) v final ↔
    ∃ out, execute p s = some out ∧ out none = v ∧ pack ops lv sub out = final :=
  MethodBody.Register.run_iff (MkPairMethods.bank ops E u lv sub sk) valid s v final

theorem method_iff (m : MkPair.X.M) (x : V) (s : File V) (v : V) (final : Registers ops lv sub) :
    (MkPair.modU ops E lv sub).meth (u,sk) m x (pack ops lv sub s) v final ↔
    ∃ out, execute ((MkPair.P ops E u).body m x) s = some out ∧
      out none = v ∧ pack ops lv sub out = final :=
  run_iff ops E u lv sub sk (checked ops E u m x) s v final

end Schedcheck.Multicycle.InferPair
