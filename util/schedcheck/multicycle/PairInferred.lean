import PairTiming
import PairExample

/-! The output of timing inference drives both the generated circuit
and its atomic explanation. No row table or issue calendar is copied
from the fixed example. -/
open Modular Emit Multicycle.Annotations Multicycle.ProtectedCut
namespace Schedcheck.Multicycle.PairTiming
open PairFootprints
open PairFootprints.Example (inventory sample launches check_pair)
open GeneratedPair (two)
variable {r : TimingInference.Requirements Bool} {d : Nat} {s : Solution}

private theorem stamp_eq (τ : Timing) (d : Nat) (h j : Bool) :
    stamp τ (sample d) (h,j) =
      ⟨(if h then 0 else (d:Int)) + (if h && j then (τ.choice.1.val:Int) else 0),j.toNat⟩ := by
  cases h <;> cases j <;> rfl

private theorem ordered_trace (τ : Timing) (early : τ.choice.1.val < d) :
    (inventory d).trace events (stamp τ (sample d)) = events true ++ events false := by
  apply List.mergeSort_of_pairwise
  have le (a b c e : Int) :
      (⟨a,b⟩ : CutTime) ≤ ⟨c,e⟩ ↔ a < c ∨ (a = c ∧ b ≤ e) := Iff.rfl
  simp [inventory,events,stamp_eq,Bool.toNat,le] <;> omega

/-- At every clock, including idle clocks, the generated invocation
sequence agrees with the chronological inventory, operands included. -/
theorem aligned_all (τ : Timing) (early : τ.choice.1.val < d) (n : Nat) :
    aligned τ Bool.not (inventory d) (two d) n = true := by
  have cycle (e : Event Bool) (t : Nat) :
      decide ((stamp τ (sample d) e).cycle = t) =
        decide ((stamp τ (sample d) e).cycle.toNat = t) := by
    rw [Bool.eq_iff_iff,decide_eq_true_eq,decide_eq_true_eq]
    simp only [stamp,Horizon.Offset.atTime]
    omega
  rw [aligned,List.all_eq_true]
  intro t _
  rw [decide_eq_true_eq,← launches]
  simp only [PhaseSchedule.groupsAt,List.map_cons,List.map_nil,List.flatten_cons,
    List.flatten_nil,List.flatMap_cons,List.flatMap_nil,List.append_nil,
    atClock,ordered_trace τ early,List.filter_append,List.map_append,cycle]
  rw [PairFootprints.scheduled τ (sample d) Bool.not true t,
    PairFootprints.scheduled τ (sample d) Bool.not false t]
  rfl

/-- Move from an inferred order bit to the actual executable row
check. The evaluation here is independent of the traffic used for
the native test. -/
theorem forward_passes (τ : Timing)
    (ok : (g.pattern τ.choice).test true false (.lag d) .forward = true)
    (ops : MkPair.Ops Bool) (E : EqC Bool) (u : MkPair.St → Nat → Bool) :
    check (sample d) (rows τ) (inventory d).ids id [true,false] = true := by
  rw [check_pair]
  intro bad
  have unsupported := (g.test_rows (s := τ.choice)
    (describes τ Bool.not ops E u (inventory d)) (a := true) (b := false)
    rfl rfl (by decide) .forward).mp bad
  change ¬ (g.pattern τ.choice).test true false (.lag ((d:Int)-0)) .forward = true at unsupported
  rw [Int.sub_zero] at unsupported
  exact unsupported ok

/-- A concrete run from the generated combinational circuit for every
choice of operators, initial registers, skipped values and initial log.
The observer sees each result at its site's hardware clock. -/
def Verified (τ : Timing) (d : Nat) : Prop :=
  ∀ (ops : MkPair.Ops Bool) (E : EqC Bool)
    (lv : MkPair.Leaves Bool ops.toB) (sub : MkPair.Subs Bool)
    (u : MkPair.St → Nat → Bool) (sk : (j : MkPair.I) → (MkPair.implK ops lv sub j).U)
    (init : InferPair.Registers ops lv sub) (log : Event Bool → Bool),
    let hw := Circuit.witness τ ops E lv sub (two d) init (d+3)
    let pub := publish τ (sample d)
    Publishes τ Bool.not ops E u lv sub sk (inventory d) id [true,false] pub ∧
    (∀ k ≤ d+3, Explains τ ops E lv sub u sk Bool.not (inventory d) hw id [true,false] pub log k) ∧
    Drained τ ops E lv sub u sk Bool.not (inventory d) hw id [true,false] log

/-- The solver provides native legality, including the idle tail.
The requested forward bit supplies the public order. The remaining
conditions on clocks follow from the same footprint comparisons. -/
theorem bridge (found : Found r d s)
    (fwd : (g.pattern s).test true false (.lag d) .forward = true)
    (immediate : s.2 false = 0) : Verified (timing found) d := by
  intro ops E lv sub u sk init log
  let τ := timing found
  let hw := Circuit.witness τ ops E lv sub (two d) init (d+3)
  let pub := publish τ (sample d)
  have native := (g.selected candidates r (traffic d) found).1.2.1 (two d) List.mem_cons_self
  have ticks := ((τ.schedule Bool).check_exact (two d) (d+3)).mpr (fun t _ => native t)
  have ok := forward_passes (d := d) τ fwd ops E u
  obtain ⟨early,latest⟩ := (cross_forward s d).mp fwd
  have aligned := aligned_all (d := d) τ early (d+3)
  have due : ∀ h, (sample d).live h = true → pub h ≤ boundary (d+3) := by
    intro h _
    left
    change ((if h then 0 else d : Nat) : Int) + (s.2 h : Int) < ((d+3:Nat):Int)
    cases h <;> simp <;> omega
  exact ⟨publishes τ Bool.not ops E u lv sub sk (inventory d) id [true,false] pub ok
      (fun _ _ => rfl),
    hardware τ ops E lv sub u sk Bool.not (inventory d) hw id [true,false] pub
      ticks aligned ok (fun _ _ => rfl) log,
    hardware_drained τ ops E lv sub u sk Bool.not (inventory d) hw id [true,false] pub
      ticks aligned ok (fun _ _ => rfl) due log⟩

theorem by_spacing (found : Found (spacing d) d s) : Verified (timing found) d := by
  have fits := (g.selected candidates _ _ found).1.2.2
  have fwd := fits.2.2.1 ⟨true,false,d,.forward,true⟩ (by simp [spacing,forward])
  have immediate : s.2 false ≤ 0 := (fits.2.1 false).2
  exact bridge found (beq_iff_eq.mp fwd) (by omega)

theorem inferred_circuit : Verified (timing standard) 3 := by_spacing standard
theorem faster_circuit : Verified (timing faster) 2 := by_spacing faster
theorem unanchored_circuit : Verified (timing unanchored) 3 := bridge unanchored (by decide) rfl
theorem rows_circuit : Verified (timing from_rows) 3 := bridge from_rows (by decide) rfl
theorem held_circuit : Verified (timing held) 3 := bridge held (by decide) rfl

/-- The run type itself mentions the issue schedule. Equality of the
write clock identifies both the run type and its circuit witness. -/
theorem same_circuit {a b : Timing} (eq : a.choice.1 = b.choice.1)
    {V : Type} (ops : MkPair.Ops V) (E : EqC V)
    (lv : MkPair.Leaves V ops.toB) (sub : MkPair.Subs V)
    (owners : Launches Bool V) (init : InferPair.Registers ops lv sub) (n : Nat) :
    HEq (Circuit.witness a ops E lv sub owners init n)
      (Circuit.witness b ops E lv sub owners init n) := by
  unfold Circuit.witness Timing.schedule
  rw [eq]

/-- Identical physical runs and order tables can expose different
sets of completed owners at the boundary following clock two. -/
theorem same_wires (ops : MkPair.Ops Bool) (E : EqC Bool)
    (lv : MkPair.Leaves Bool ops.toB) (sub : MkPair.Subs Bool)
    (init : InferPair.Registers ops lv sub) :
    HEq (Circuit.witness (timing from_rows) ops E lv sub (two 3) init 6)
      (Circuit.witness (timing held) ops E lv sub (two 3) init 6) ∧
    rows (timing from_rows) = rows (timing held) ∧
    completed [true,false] (publish (timing from_rows) (sample 3)) (boundary 3) = [true] ∧
    completed [true,false] (publish (timing held) (sample 3)) (boundary 3) = [] :=
  ⟨same_circuit (a := timing from_rows) (b := timing held) (Eq.trans (b := 2) rfl rfl)
      ops E lv sub (two 3) init 6,
    regenerated.1.trans regenerated.2.symm,by decide,by decide⟩

end Schedcheck.Multicycle.PairTiming
