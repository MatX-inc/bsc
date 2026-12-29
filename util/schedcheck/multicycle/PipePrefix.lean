import PipeFootprints
import RowAdmission

/-! Interpret the accepted pins as a finite call inventory. A clock
owns its accepted method. Refusals and idle clocks own no events. -/

open Multicycle.Annotations Multicycle.ProtectedCut Multicycle.PrincipalSource
open Multicycle.ValueFlow Multicycle.ValueFlow.Composition
namespace Schedcheck.Multicycle.PipeRows
open Contract_Pipe (Method)

variable {H : Type} [DecidableEq H] {s : Sample H Method String}
  (i : Inventory s) (delta : H → Nat) (factor : Nat)

def through (cut : CutTime) :=
  (model i delta factor).phys.filter (fun e => decide (stamp s e ≤ cut))

def completed (s : Sample H Method String) (q : List H) (cut : CutTime) :=
  q.filter (fun h => decide (publish s h ≤ cut))

def action (s : Sample H Method String) (h : H) :=
  run (step s delta factor) (if s.live h then events s h else [])

/-- The two child placements, the original occurrence-level Acc
table and the combined event trace all certify the same order. -/
structure Enclosed (q : List H) : Prop where
  accumulator : Satisfies (acc s) Contract_Acc.contract.rows id q
  scaler : Satisfies (scale s) Contract_Scale.contract.rows id q
  canonical : Satisfies (OrderExport.sample i.ids s.accept)
    ((AccRows.physical (accCalls i) delta).canonicalRows i.ids) id q
  supported : (model i delta factor).PlacementSupported id q
  atomic : ∀ cut st, ∃ out ref,
    run (step s delta factor) (through i delta factor cut) st = some out ∧
    run (action delta factor s) (completed s q cut) st = some ref ∧
    Agree (Observed (recordOwner id) (completed s q cut)) out ref

theorem enclose {q : List H} (nd : q.Nodup) (sat : Satisfies s Contract_Pipe.contract.rows id q) :
    Enclosed i delta factor q := by
  obtain ⟨left,right⟩ := (children_iff s id q).mp sat
  refine ⟨left, right, (AccRows.native_iff (accCalls i) delta id nd
    (AccRows.physical (accCalls i) delta).callPublish (fun _ _ => rfl)).mpr left,
    FootprintModel.rows_support_placement (cover i delta factor) nd sat, ?_⟩
  intro cut st
  obtain ⟨out,ran⟩ := run_total delta factor s (through i delta factor cut) st
  obtain ⟨ref,exec,agree⟩ := publishes i delta factor id nd sat (publish s)
    (fun _ _ => rfl) cut st out ran
  refine ⟨out,ref,ran,?_,agree⟩
  simp only [block_eq] at exec
  exact exec

variable (ys : Delay.Stream Method) (n : Nat)

def snapshot := RowGate.sample (fun _ : String => false) .m_step ys n

def inventory : Inventory (snapshot ys n) where
  ids := (List.range n).filter (fun h => (ys h).isSome)
  unique := List.nodup_range.filter _
  full := by intro h; simp [snapshot,RowGate.sample]

theorem checked (passed : RowAdmission.passes ys n = true) :
    Satisfies (snapshot ys n) Contract_Pipe.contract.rows id (List.range n) := by
  have live : ∀ h, (snapshot ys n).live h = true → h ∈ List.range n := by
    intro h active
    exact List.mem_range.mpr (of_decide_eq_true (Bool.and_eq_true_iff.mp active).1)
  exact ((check_iff _ _ _ live id (List.range n)).mp passed).2

theorem checked_prefix (input : Nat → Nat) (passed : RowAdmission.passes ys n = true) :
    Enclosed (inventory ys n) input factor (List.range n) :=
  enclose _ _ _ List.nodup_range (checked ys n passed)

private theorem later (s : Sample H Method String) (h : H) (tail : List H) (fresh : h ∉ tail)
    {st out} (ran : run (action delta factor s) tail st = some out) :
    out (result h) = st (result h) := by
  induction tail generalizing st with
  | nil => cases Option.some.inj ran; rfl
  | cons a tail ih =>
    have ⟨ne,rest⟩ : h ≠ a ∧ h ∉ tail := by simpa using fresh
    have one : ∃ u, action delta factor s a st = some u ∧ u (result h) = st (result h) := by
      cases l : s.live a <;> cases m : s.method a <;>
        simp [action, l, events, m, run, step, sumStep, RowFootprintExamples.accStep,
          acc, accName, Scaler.apply, result, slot, ne]
    obtain ⟨u,eq,unchanged⟩ := one
    rw [run, eq, Option.bind_some] at ran
    exact (ih rest ran).trans unchanged

/-- At a step's due cut all earlier clock slots have retired, even if
the cut also includes a later clear. -/
private theorem by_due {h : Nat} (lt : h < n) {cut : CutTime}
    (due : (⟨(h+5 : Nat),1⟩ : CutTime) ≤ cut) :
    ∃ tail, completed (snapshot ys n) (List.range n) cut = List.range h ++ h :: tail ∧ h ∉ tail := by
  let s := snapshot ys n
  have dueBefore (j : Nat) (le : j ≤ h) : publish s j ≤ cut := by
    refine CutTime.le_trans ?_ due
    change ((j + (Contract_Pipe.clock (s.method j)).publish : Nat) : Int) < (↑(h+5 : Nat) : Int) ∨
      (((j + (Contract_Pipe.clock (s.method j)).publish : Nat) : Int) = ↑(h+5 : Nat) ∧ (1:Int) ≤ 1)
    cases m : s.method j <;> simp [Contract_Pipe.clock] <;> omega
  obtain ⟨d,eq⟩ : ∃ d, n = h + 1 + d := ⟨n-(h+1), by omega⟩
  change ∃ tail, completed s (List.range n) cut = _ ∧ _
  have first : completed s (List.range (h+1)) cut = List.range (h+1) :=
    List.filter_eq_self.mpr fun j mem => decide_eq_true (dueBefore j (by
      have := List.mem_range.mp mem
      omega))
  let laterSlots := (List.range d).map (fun j => h+1+j)
  have split : List.range n = List.range (h+1) ++ laterSlots := by
    rw [eq, List.range_add]
  refine ⟨completed s laterSlots cut, ?_, ?_⟩
  · rw [split, completed, List.filter_append]
    unfold completed at first
    rw [first, List.range_succ, List.append_assoc]
    rfl
  · intro mem
    obtain ⟨j,_,eq⟩ := List.mem_map.mp (List.mem_filter.mp mem).1
    omega

/-- Derive the physical result from the front value just before this
step in the atomic execution. Later clears cannot erase the record. -/
theorem recorded (input : Nat → Nat) (ok : Enclosed (inventory ys n) input factor (List.range n))
    {h : Nat} (lt : h < n) (stepCall : ys h = some .m_step)
    {cut : CutTime} (due : (⟨(h+5 : Nat),1⟩ : CutTime) ≤ cut)
    {st pre} (before : run (action input factor (snapshot ys n)) (List.range h) st = some pre) :
    ∃ out, run (step (snapshot ys n) input factor) (through (inventory ys n) input factor cut)
        st = some out ∧
      out (result h) = factor * (pre (.inl (.inl false)) + input h) := by
  let s := snapshot ys n
  have live : s.live h = true := by simp [s,snapshot,RowGate.sample,lt,stepCall]
  have name : s.method h = .m_step := by simp [s,snapshot,RowGate.sample,stepCall]
  obtain ⟨out,ref,ran,exec,agree⟩ := ok.atomic cut st
  obtain ⟨tail,split,fresh⟩ := by_due ys n lt due
  obtain ⟨u,one,value,_⟩ := step_value input factor name pre
  have act : action input factor s h pre = some u := by rw [action,ite_eq_left live]; exact one
  have obs : Observed (recordOwner id) (completed s (List.range n) cut) (result h) :=
    ⟨h, by rw [split]; simp, rfl⟩
  rw [split, run_append, before, Option.bind_some, run, act, Option.bind_some] at exec
  exact ⟨out,ran,(agree _ obs).trans ((later input factor s h tail fresh exec).trans value)⟩

end Schedcheck.Multicycle.PipeRows
