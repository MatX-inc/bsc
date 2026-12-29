import MethodBody

/-! The same body supplies rows, a ready function, and the atomic
    interpretation of each granted prefix. All idle or refused clocks
    have empty blocks. Physical execution can still have work in flight. -/

open Multicycle.Annotations Multicycle.ProtectedCut Multicycle.ValueFlow
open Multicycle.ValueFlow.Composition

namespace Schedcheck.Multicycle.MethodBody.Contract
open Stage
variable {M K V : Type} (c : Contract M K)

def Due : Prop := ∀ m, (c.timing m).writeback ≤ c.publication m

def sample (xs : Delay.Stream M) (n : Nat) : Sample Nat M Empty :=
  RowGate.sample (fun _ => false) c.idle xs n

variable (b : c.Bodies V) (arg : Nat → V) (xs : Delay.Stream M) (n : Nat)

def inventory : Inventory (c.sample xs n) where
  ids := (List.range n).filter fun h => (xs h).isSome
  unique := List.nodup_range.sublist (List.filter_sublist)
  full h := by simp [sample,RowGate.sample]

def stamp (e : Event) := (c.atStage (c.methodAt xs e.1) e.2).atTime e.1

def publish (h : Nat) : CutTime := ⟨h + (c.publication (c.methodAt xs h) : Int),2⟩

def timeline := (c.inventory xs n).trace events (c.stamp xs)

def physical (cut : CutTime) := (c.timeline xs n).filter (fun e => decide (c.stamp xs e ≤ cut))

def completed (cut : CutTime) :=
  (List.range n).filter (fun h => decide (c.publish xs h ≤ cut))

private theorem owner (h : Nat) (e : Event) (mem : e ∈ events h) : e.1 = h := by
  simp [events] at mem
  rcases mem with rfl | rfl <;> rfl

private theorem internal (h : Nat) : ¬ c.stamp xs (h,writeback) ≤ c.stamp xs (h,issue) := by
  change ¬ ((h : Int) + ↑(c.timing (c.methodAt xs h)).writeback < h + (0 : Int) ∨
    ((h : Int) + ↑(c.timing (c.methodAt xs h)).writeback = h + (0 : Int) ∧ (1 : Int) ≤ 0))
  omega

variable [DecidableEq K] (due : c.Due)
omit [DecidableEq K] in
include due in
private theorem deadline (h : Nat) (e : Event) (mem : e ∈ events h) :
    c.stamp xs e ≤ c.publish xs h := by
  have d := due (c.methodAt xs h)
  have cmp (a b : CutTime) : a ≤ b ↔ a.cycle < b.cycle ∨
      a.cycle = b.cycle ∧ a.phase ≤ b.phase := Iff.rfl
  simp [events] at mem
  rcases mem with rfl | rfl <;> simp only [cmp,stamp,publish,atStage,Horizon.Offset.atTime] <;> omega

def model (valid : c.Due) : FootprintModel Nat M Empty Event (Key K) V CutTime where
  sample := c.sample xs n
  R := c.R xs
  W := c.W xs
  step := c.step b arg xs
  locality := c.step_local b arg xs
  phys := c.timeline xs n
  physNodup := (c.inventory xs n).nodup _ _ Prod.fst (by intro h; simp [events]) owner
  stamp := c.stamp xs
  chronological := (c.inventory xs n).chronological _ _
  callEvents := events
  eventCall := Prod.fst
  callOwned h _ := owner h
  callNodup _ _ := by simp [events]
  inventory := (c.inventory xs n).mem_trace _ _
  callPublish := c.publish xs
  callDeadline h _ := c.deadline xs valid h
  callInternal h _ := by simp [events]; exact fun _ => c.internal xs h

omit [DecidableEq K] in
private theorem access_exact (e : Event) :
    (c.shared (c.methodAt xs e.1) e.2).Describes (c.R xs e) (c.W xs e) Prod.fst e.1 := by
  refine ⟨fun _ => Iff.rfl, fun _ => Iff.rfl, ?_⟩
  rintro ⟨a,k⟩ (read | written)
  · exact read.1
  · exact written.1

include due in
theorem describes :
    c.pattern.Describes (c.model b arg xs n due) Prod.mk := by
  refine ⟨fun _ _ => rfl, fun _ _ _ _ => rfl, fun _ _ => rfl, ?_, ?_⟩
  · intro h k _ _ ne a _ d _
    exact Horizon.Access.conflicts_iff (R := c.R xs) (W := c.W xs)
      (c.access_exact xs (h,a)) (c.access_exact xs (k,d)) ne
  · intros; exact ⟨fun h => ⟨rfl,h⟩,And.right⟩

variable [DecidableEq M]

theorem coverage : (c.model b arg xs n due).RowsCoverFootprints c.rows :=
  (Horizon.Pattern.generate_cover c.full (Horizon.Pattern.bounded_depth c.full)
    (c.describes b arg xs n due)).toRowsCover

def blocks (h : Nat) := if (c.sample xs n).live h then events h else []

def atomic (h : Nat) (s : State K V) :=
  if (c.sample xs n).live h then c.invoke b arg xs h s else some s

def record : Key K → Option Nat
  | .inl _ => none
  | .inr (h,_) => some h

def realization : (c.model b arg xs n due).Realization id (List.range n) where
  blocks := c.blocks xs n
  blocksNodup h _ := by unfold blocks; split <;> simp [events]
  blocksMem h _ e := by
    change e ∈ c.blocks xs n h ↔ ∃ a, (c.sample xs n).live a = true ∧ a = h ∧ e ∈ events a
    cases hit : (c.sample xs n).live h <;> simp [blocks,hit] <;> grind
  withinCall h _ a d earlier _ _ := by
    change ¬ c.stamp xs d ≤ c.stamp xs a
    unfold blocks at earlier
    split at earlier
    · simp [events] at earlier
      obtain ⟨rfl,rfl⟩ := earlier
      exact c.internal xs h
    · simp at earlier
  withinOwner h _ a d earlier ne _ := by
    unfold blocks at earlier
    split at earlier
    · simp [events] at earlier
      obtain ⟨rfl,rfl⟩ := earlier
      exact False.elim (ne rfl)
    · simp at earlier
  publication := c.publish xs
  recordOwner := record
  records e _ k written := by
    rcases k with k | ⟨i,j⟩
    · exact .inl rfl
    · exact .inr (congrArg some written.1)
  method := c.atomic b arg xs n
  cert h _ s := by
    change run (c.step b arg xs) (c.blocks xs n h) s = _
    unfold blocks atomic
    split
    · exact c.one_method b arg xs h s
    · rfl

variable {g : Gate M}

/-- The only dynamic interface to the policy is readiness. -/
def ready (g : Gate M) (offers : Delay.Stream M) (t : Nat) (m : M) : Bool :=
  allows g (history g offers t) m

theorem selected (found : c.gate = some g) :
    (∀ t, grant g xs t = (xs t).filter (ready g xs t)) ∧
    (∀ len, RowGate.passes c.rows (fun _ => false) c.idle (grant g xs) len = true) ∧
    (grant g xs = xs ↔ ∀ len, RowGate.passes c.rows (fun _ => false) c.idle xs len = true) := by
  have h := (RowGate.infer_sound c.rows (fun _ => false) c.idle (g := g) found).1
  exact ⟨fun _ => rfl,(h _).mp (grant_legal _ _),(grant_fixed_iff _ _).trans (h _)⟩

structure Published : Prop where
  progress : ∀ cut s, ∃ out, run (c.step b arg xs) (c.physical xs n cut) s = some out
  atomic : ∀ cut s out, run (c.step b arg xs) (c.physical xs n cut) s = some out →
    ∃ ref, run (c.atomic b arg xs n) (c.completed xs n cut) s = some ref ∧
      ∀ h ∈ c.completed xs n cut, out (.inr (h,none)) = ref (.inr (h,none))
  drained : ∀ s out, run (c.step b arg xs) (c.timeline xs n) s = some out →
    run (c.atomic b arg xs n) (List.range n) s = some out

include due in
theorem publishes (found : c.gate = some g) : c.Published b arg (grant g xs) n := by
  let ys := grant g xs
  let m := c.model b arg ys n due
  have ok := (c.selected xs found).2.1 n
  have covered : ∀ i, (c.sample ys n).live i = true → i ∈ List.range n :=
    fun _ h => List.mem_range.mpr (of_decide_eq_true (Bool.and_eq_true_iff.mp h).1)
  obtain ⟨nd,sat⟩ := (check_iff (c.sample ys n) c.rows (List.range n) covered id (List.range n)).mp ok
  let real := c.realization b arg ys n due
  have cover := c.coverage b arg ys n due
  refine ⟨fun cut s => c.progress b arg ys _ s,?_,?_⟩
  · intro cut s out ran
    obtain ⟨ref,serial,agree⟩ := rows_publish_atomically m CutTime.le_refl CutTime.le_trans
      cover nd sat real (fun _ _ => rfl) cut s out ran
    exact ⟨ref,serial,fun h done => agree (.inr (h,none)) ⟨h,done,rfl⟩⟩
  · intro s out ran
    have final := rows_final_state m cover nd sat real s out ran
    exact (collapse (f := m.step) (method := real.method) (List.range n) real.blocks real.cert s).symm.trans final

end Schedcheck.Multicycle.MethodBody.Contract
