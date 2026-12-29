import PairNative

/-! One launch history, checked at three different spacings. The first
owner calls total then put two clocks later. The second calls copy
then put immediately. -/

open Modular Emit Multicycle.ProtectedCut Multicycle.Annotations
namespace Schedcheck.Multicycle.PairFootprints.Example
open GeneratedPair (plan two)

def sample (d : Nat) : Sample Bool Bool Empty :=
  ⟨fun _ => true, id, fun h => ⟨if h then 0 else d,0⟩, fun _ _ g => nomatch g⟩

def inventory (d : Nat) : Inventory (sample d) :=
  ⟨[true,false], by decide, by intro h; cases h <;> simp [sample]⟩

theorem launches (d : Nat) :
    [[launch (sample d) Bool.not true],[launch (sample d) Bool.not false]] = two d := rfl

def accepts (d : Nat) (q : List Bool) :=
  check (sample d) (rows reference) (inventory d).ids id q

/-- All clocks through the end of both bodies, including the two
otherwise idle clocks after the immediate operation. -/
theorem boundaries :
    checkTimedCalls (plan Bool).rows (two 1) 4 = true ∧
    accepts 1 [true,false] = false ∧ accepts 1 [false,true] = false ∧
    checkTimedCalls (plan Bool).rows (two 2) 5 = false ∧
    accepts 2 [true,false] = false ∧ accepts 2 [false,true] = false ∧
    checkTimedCalls (plan Bool).rows (two 3) 6 = true ∧
    accepts 3 [true,false] = true ∧ accepts 3 [false,true] = false := by decide

/-- With two distinct owners the reverse orientation adds no
additional condition beyond the forward decision. -/
theorem check_pair (d : Nat) (rs : List (Interaction Bool Empty)) :
    check (sample d) rs (inventory d).ids id [true,false] = true ↔
      ¬ Forbids (sample d) rs true false .forward := by
  have nd : [true,false].Nodup := by decide
  rw [check_iff _ _ _ (fun h => ((inventory d).full h).mp),and_iff_right nd,
    satisfies_iff_not_forbids _ _ _ nd]
  constructor
  · exact fun ok => ok.2 true false rfl rfl .forward (by simp [At])
  · intro allowed
    refine ⟨fun h _ => by cases h <;> decide,?_⟩
    intro a b _ _ p atPos
    by_cases eq : a = b
    · subst b
      exact MethodRows.not_self _ _ _ _
    cases a <;> cases b <;> cases p <;>
      simp [At,forbids_reverse_eq_forward] at eq atPos ⊢ <;> exact allowed

/-- The first legal forward spacing is three. Decide the finite
window and use the verified tail for all remaining spacings. -/
theorem forward_iff (d : Nat) : accepts d [true,false] = true ↔ 3 ≤ d := by
  by_cases late : 3 ≤ d
  · rw [accepts,check_pair]
    refine iff_of_true ?_ late
    have hit := (pattern reference).check_exact methods (depth reference) full checked (sample d)
      (h := true) (k := false) rfl rfl (by decide)
    change ¬ Forbids _ ((pattern reference).generate methods (depth reference)) true false .forward
    simp only [Forbids,Horizon.Pattern.generate,checked,ite_true,hit]
    change ¬ ((pattern reference).mask true false
      (Horizon.bin (depth reference) ((d:Int)-0))).permits .forward = false
    have tail : Horizon.bin (depth reference) ((d:Int)-0) = .late := by
      rw [depth_eq]
      unfold Horizon.bin
      split
      · omega
      split
      · rfl
      omega
    rw [tail]
    decide
  · have small : ∀ k : Fin 3, accepts k.val [true,false] = false := by decide
    rw [small ⟨d,by omega⟩]
    simp [late]

/-- Strict ordering fails in both directions at +1. Grouping the
calls is possible chronologically but their native cuts differ. -/
theorem crossed (ops : MkPair.Ops Bool) (E : EqC Bool) (u : MkPair.St → Nat → Bool) :
    let m := model reference Bool.not ops E u (inventory 1)
    checkTimedCalls (plan Bool).rows (two 1) 4 = true ∧
    ¬ m.Supports true false .forward ∧ ¬ m.Supports true false .reverse ∧
    m.Supports true false .joint ∧ publish reference (sample 1) true ≠ publish reference (sample 1) false := by
  have exactMask := exact_rows reference Bool.not ops E u (inventory 1)
    (h := true) (k := false) rfl rfl (by decide)
  refine ⟨boundaries.1,(exactMask .forward).mp (by decide),
    (exactMask .reverse).mp (by decide),?_,by decide⟩
  exact Classical.byContradiction fun no =>
    (by decide : ¬ Forbids (sample 1) (rows reference) true false .joint) ((exactMask .joint).mpr no)

/-- Run every passing forward spacing through the bridge for arbitrary
operators, initial registers, skipped values and publication cuts. -/
theorem accepted (d : Nat) (late : 3 ≤ d) (ops : MkPair.Ops Bool) (E : EqC Bool) (u : MkPair.St → Nat → Bool)
    (lv : MkPair.Leaves Bool ops.toB) (sub : MkPair.Subs Bool)
    (sk : (j : MkPair.I) → (MkPair.implK ops lv sub j).U) :
    Publishes reference Bool.not ops E u lv sub sk (inventory d) id [true,false] (publish reference (sample d)) :=
  publishes reference Bool.not ops E u lv sub sk (inventory d) id [true,false] (publish reference (sample d))
    ((forward_iff d).mpr late) (fun _ _ => rfl)

/-- Concrete Boolean operators for a witness. total computes xor,
copy preserves its input, and both action results are false. -/
private def ops : MkPair.Ops Bool :=
  ⟨false,Bool.xor,fun _ => false,fun _ => id,fun _ _ => false,id,id⟩

private def eqC : EqC Bool where
  eqc x n := decide (n = x.toNat)
  law := by simp; grind

private def skipped : MkPair.St → Nat → Bool := fun _ _ => false

private def child : (j : MkPair.I) → (MkPair.implK ops {} {} j).U
  | ⟨.reg,_⟩ => ()

private def initial : Store (Key Bool) Bool
  | .inl i => decide (i = 0)
  | .inr _ => false

/-- The first result and the two final registers, in that order. -/
private def observe (st : Store (Key Bool) Bool) :=
  (st (.inr (true,false)),st (.inl 0),st (.inl 1))

private noncomputable def outcome (d : Nat) (es : List (Event Bool)) :=
  (run (step (sample d) Bool.not ops eqC skipped) es initial).map observe

private def trace (d : Nat) := (inventory d).trace events (stamp reference (sample d))

private theorem trace_eq (d : Nat) :
    let le := fun a b => decide (stamp reference (sample d) a ≤ stamp reference (sample d) b)
    trace d = ((events true).mergeSort le).merge ((events false).mergeSort le) le :=
  List.mergeSort_append (events true) (events false) (by decide) (by decide)

private theorem order_three :
    (inventory 3).trace events (stamp reference (sample 3)) =
      [(true,false),(true,true),(false,false),(false,true)] := by
  change trace 3 = _
  rw [trace_eq]
  simp +decide [events]

theorem aligned_three : aligned reference Bool.not (inventory 3) (two 3) 6 = true := by
  simp only [aligned,atClock,order_three]
  decide

/-- The generated Built certificate and the two Boolean checks now
explain actual output wires at every boundary of the six-clock run. -/
theorem hardware_three (ops : MkPair.Ops Bool) (E : EqC Bool) (u : MkPair.St → Nat → Bool)
    (lv : MkPair.Leaves Bool ops.toB) (sub : MkPair.Subs Bool)
    (sk : (j : MkPair.I) → (MkPair.implK ops lv sub j).U)
    (hw : (plan Bool).Run (MkPair.modU ops E lv sub) (two 3) 6)
    (log : Event Bool → Bool) (k : Nat) (hk : k ≤ 6) :
    Explains reference ops E lv sub u sk Bool.not (inventory 3) hw id [true,false]
      (publish reference (sample 3)) log k := by
  obtain ⟨_,_,_,_,_,_,ticks,_,_⟩ := boundaries
  exact hardware reference ops E lv sub u sk Bool.not (inventory 3) hw id [true,false]
    (publish reference (sample 3))
    ticks aligned_three ((forward_iff 3).mpr (by decide)) (fun _ _ => rfl) log k hk

theorem outcomes :
    outcome 1 (trace 1) = some (true,false,true) ∧
    outcome 1 (serial reference (inventory 1) id [true,false]) = some (true,true,false) ∧
    outcome 1 (serial reference (inventory 1) id [false,true]) = some (false,false,true) ∧
    outcome 3 (trace 3) = some (true,true,false) := by
  have first : trace 1 = [(true,false),(false,false),(false,true),(true,true)] := by
    rw [trace_eq]
    simp +decide [events]
  unfold serial
  unfold trace at first ⊢
  rw [first,order_three]
  exact ⟨rfl,rfl,rfl,rfl⟩

private abbrev exec (d : Nat) :=
  Executes (sample d) Bool.not ops eqC skipped {} {} child

/-- A real difference under the emitted method relation. In one
serialization a final register differs, in the other total differs. -/
theorem different :
    ∃ out, exec 1 (trace 1) initial out ∧
      ¬ exec 1 (serial reference (inventory 1) id [true,false]) initial out ∧
      ¬ exec 1 (serial reference (inventory 1) id [false,true]) initial out := by
  obtain ⟨out,ran⟩ := progress (sample 1) Bool.not ops eqC skipped {} {} child (trace 1) initial
  have value (es : List (Event Bool)) (ok : exec 1 es initial out) :
      outcome 1 es = some (observe out) := by
    rw [outcome, (executes_iff _ _ _ _ _ _ _ _ _ _ _).mp ok]
    rfl
  have actual := (value _ ran).symm.trans outcomes.1
  refine ⟨out,ran,?_,?_⟩
  · intro other
    have impossible := actual.symm.trans ((value _ other).symm.trans outcomes.2.1)
    contradiction
  · intro other
    have impossible := actual.symm.trans ((value _ other).symm.trans outcomes.2.2.1)
    contradiction

theorem same :
    ∃ out, exec 3 (trace 3) initial out ∧
      exec 3 (serial reference (inventory 3) id [true,false]) initial out ∧
      observe out = (true,true,false) := by
  obtain ⟨out,ran⟩ := progress (sample 3) Bool.not ops eqC skipped {} {} child (trace 3) initial
  refine ⟨out,ran,(accepted 3 (by decide) ops eqC skipped {} {} child).drained _ _ ran,?_⟩
  have value := outcomes.2.2.2
  rw [outcome, (executes_iff _ _ _ _ _ _ _ _ _ _ _).mp ran] at value
  exact Option.some.inj value

private def initialRegs : InferPair.Registers ops {} {}
  | ⟨.reg,i⟩ => initial (.inl i)

private noncomputable def circuit (d : Nat) :=
  Circuit.witness reference ops eqC {} {} (two d) initialRegs 6

/-- The actual output of total at clock zero and the register state
after six clocks, read from the generated hardware witness. -/
noncomputable def pins (d : Nat) : Bool × Bool × Bool :=
  let hw := circuit d
  ((hw.outputs 0).ret GeneratedPair.total,
    hw.state 6 (MkPair.iReg 0),hw.state 6 (MkPair.iReg 1))

theorem wire_values :
    pins 1 = (true,false,true) ∧ pins 3 = (true,true,false) ∧
    outcome 1 (trace 1) = some (pins 1) ∧ outcome 3 (trace 3) = some (pins 3) := by
  rw [outcomes.1,outcomes.2.2.2]
  exact ⟨rfl,rfl,rfl,rfl⟩

/-- A closed instance of the native-to-atomic theorem. Even the run,
its initial state and the skipped values are supplied here. -/
theorem verified_circuit (k : Nat) (hk : k ≤ 6) :
    Explains reference ops eqC {} {} skipped child Bool.not (inventory 3) (circuit 3) id [true,false]
      (publish reference (sample 3)) (fun e => initial (.inr e)) k :=
  hardware_three ops eqC skipped {} {} child (circuit 3) _ k hk

/-- Run the full-state version on the same hardware, including
the two idle clocks following the last operation. -/
theorem verified_drain :
    Drained reference ops eqC {} {} skipped child Bool.not (inventory 3) (circuit 3) id [true,false]
      (fun e => initial (.inr e)) := by
  obtain ⟨_,_,_,_,_,_,ticks,_,_⟩ := boundaries
  exact hardware_drained reference ops eqC {} {} skipped child Bool.not (inventory 3) (circuit 3) id
    [true,false] (publish reference (sample 3)) ticks aligned_three ((forward_iff 3).mpr (by decide))
    (fun _ _ => rfl) (by intro h _; cases h <;> decide) _

/-- Any explanation of the wire and the two registers must match
this observable projection of the serial execution. -/
private theorem serial_pins (d : Nat) (q : List Bool)
    (ran : Drained reference ops eqC {} {} skipped child Bool.not (inventory d) (circuit d) id q
      (fun e => initial (.inr e))) :
    outcome d (serial reference (inventory d) id q) = some (pins d) := by
  obtain ⟨saved,executes,seen⟩ := ran
  have mem : (true,false) ∈ (inventory d).trace events (stamp reference (sample d)) :=
    ((inventory d).mem_trace _ _ _).mpr ⟨true,rfl,List.mem_cons_self⟩
  obtain ⟨t,time,wire⟩ := seen _ mem
  change (0 : Int) = t.val at time
  have zero : t = 0 := Fin.ext (by change t.val = 0; omega)
  subst t
  have start : store ops {} {} ((circuit d).state 0) (fun e => initial (.inr e)) = initial := by
    funext k
    cases k <;> rfl
  rw [start] at executes
  rw [outcome,(executes_iff _ _ _ _ _ _ _ _ _ _ _).mp executes]
  change some (saved (true,false),_,_) = some (pins d)
  rw [← wire]
  rfl

/-- At +1 the actual hardware observations rule out both orders,
even after enough idle clocks for every call to finish. -/
theorem no_serial_drain :
    let explains := fun q => Drained reference ops eqC {} {} skipped child Bool.not
      (inventory 1) (circuit 1) id q (fun e => initial (.inr e))
    ¬ explains [true,false] ∧ ¬ explains [false,true] := by
  constructor <;> intro bad
  · have impossible := serial_pins _ _ bad
    rw [outcomes.2.1,wire_values.1] at impossible
    contradiction
  · have impossible := serial_pins _ _ bad
    rw [outcomes.2.2.1,wire_values.1] at impossible
    contradiction

end Schedcheck.Multicycle.PairFootprints.Example
