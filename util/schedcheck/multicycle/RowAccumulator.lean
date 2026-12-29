import RowRefinement
import RowFootprintExamples
import Initiation

/-! The mac port of Acc with one optional input per tick. The source
adds a delta in one step. The implementation forwards the preceding
delta, returns the result at +3 and completes at +4. A finite history
at a publication cut includes younger launches, even on a busy port. -/

open Multicycle.ValueFlow Multicycle.ValueFlow.Composition
open Multicycle.Annotations Multicycle.ProtectedCut
namespace Schedcheck.Multicycle.RowAccumulator
open RowFootprintExamples

variable {w : Nat}

def source (w : Nat) : Spec (Fin w) Nat Nat where
  init := 0
  step s x := (s + x.val, s + x.val)

def timing : Timing :=
  let clk := Contract_Acc.clock .m_mac
  ⟨clk.result.getD clk.publish, clk.publish⟩

def sample (xs : Delay.Stream (Fin w)) (len : Nat) :
    Sample Nat Contract_Acc.Method String where
  live i := decide (i < len) && (xs i).isSome
  method _ := .m_mac
  accept i := ⟨i, 0⟩
  observe _ _ _ := false

private def delta (xs : Delay.Stream (Fin w)) (i : Nat) := ((xs i).map Fin.val).getD 0

private theorem covered (xs : Delay.Stream (Fin w)) (len : Nat) :
    ∀ i, (sample xs len).live i = true → i ∈ List.range len := by
  intro i live
  exact List.mem_range.mpr (of_decide_eq_true (Bool.and_eq_true_iff.mp live).1)

private abbrev Event := AccEv Nat
private abbrev State := Store (AccKey Nat) Nat
private def initial : State := fun _ => 0

private def clock (e : Event) : Nat := if e.2 then e.1 + 4 else e.1

/-- Launch and writeback use disjoint cells when both occur on one tick. -/
private def tick (xs : Delay.Stream (Fin w)) (len t : Nat) : List Event :=
  (if t < len ∧ (xs t).isSome then [(t, false)] else []) ++
  (if 4 ≤ t ∧ t - 4 < len ∧ (xs (t - 4)).isSome then [(t - 4, true)] else [])

private theorem mem_tick (xs : Delay.Stream (Fin w)) (len t : Nat) (e : Event) :
    e ∈ tick xs len t ↔ (sample xs len).live e.1 = true ∧ clock e = t := by
  have slot (p : Prop) [Decidable p] (a : Event) :
      e ∈ (if p then [a] else []) ↔ p ∧ e = a := by
    by_cases h : p <;> simp [h]
  rw [tick, List.mem_append, slot, slot]
  rcases e with ⟨i, _ | _⟩ <;> simp [clock, sample]
  · by_cases h : i = t <;> simp [h]
  · by_cases h : i + 4 = t
    · subst t; simp
    · simp [h]; omega

private def historyEvents (xs : Delay.Stream (Fin w)) (len : Nat) :=
  (List.range (len + 4)).flatMap (tick xs len)

private theorem tick_nodup (xs : Delay.Stream (Fin w)) (len t : Nat) :
    (tick xs len t).Nodup := by
  unfold tick
  split <;> split <;> simp

private theorem unique (xs : Delay.Stream (Fin w)) (len : Nat) :
    (historyEvents xs len).Nodup := by
  exact flatMap_blocks_nodup (eventOwner := clock) List.nodup_range (fun t _ => tick_nodup xs len t)
    (fun t _ e mem => ((mem_tick xs len t e).mp mem).2)

private theorem at_tick {xs : Delay.Stream (Fin w)} {len t : Nat} {e : Event}
    (mem : e ∈ tick xs len t) : accStamp (sample xs len) e = ⟨t, 0⟩ := by
  rw [← ((mem_tick xs len t e).mp mem).2]
  rcases e with ⟨_, _ | _⟩ <;> rfl

private theorem chronological (xs : Delay.Stream (Fin w)) (len : Nat) :
    (historyEvents xs len).Pairwise (fun a b => accStamp (sample xs len) a ≤ accStamp (sample xs len) b) := by
  apply List.pairwise_flatMap.mpr
  constructor
  · intro t _
    exact (tick_nodup xs len t).imp_of_mem fun ha hb _ => by
      rw [at_tick ha, at_tick hb]; exact CutTime.le_refl _
  · refine List.pairwise_lt_range.imp ?_
    intro i j lt a ha b hb
    rw [at_tick ha, at_tick hb]
    exact .inl (Int.ofNat_lt.mpr lt)

private theorem inventory (xs : Delay.Stream (Fin w)) (len : Nat) (e : Event) :
    e ∈ historyEvents xs len ↔
      ∃ i, (sample xs len).live i = true ∧ e ∈ accEvents (sample xs len) i := by
  simp only [historyEvents, List.mem_flatMap, List.mem_range, mem_tick]
  constructor
  · rintro ⟨_, _, live, rfl⟩
    exact ⟨e.1, live, by rcases e with ⟨_, _ | _⟩ <;> simp [accEvents, sample]⟩
  · rintro ⟨i, live, mem⟩
    have hi := List.mem_range.mp (covered xs len i live)
    simp [accEvents, sample] at mem
    rcases mem with rfl | rfl <;> exact ⟨_, by simp [clock]; omega, live, rfl⟩

private def model (xs : Delay.Stream (Fin w)) (len : Nat) :=
  accModel (sample xs len) (delta xs) (historyEvents xs len)
    (unique xs len) (chronological xs len) (inventory xs len)

/-- Forwarding permits a mac every clock, including the clock of
an older mac's writeback to the other shared cell. -/
theorem mac_interval : (AccHorizon.pattern true).minII .m_mac = 1 := by decide

/-- The schedule takes every present offer. Empty owner slots have no events. -/
theorem checked (xs : Delay.Stream (Fin w)) (len : Nat) :
    check (sample xs len) Contract_Acc.contract.rows (List.range len) id (List.range len) = true := by
  rw [← AccHorizon.exported]
  have real := AccHorizon.describes (sample xs len) (delta xs) (historyEvents xs len)
    (unique xs len) (chronological xs len) (inventory xs len) true
  refine ((AccHorizon.pattern true).check_minII_iff .m_mac AccHorizon.full
    (AccHorizon.bounded true) real List.nodup_range (covered xs len) (fun _ _ => rfl)
    (fun _ _ _ _ ab => pairwise_at _ List.pairwise_lt_range ab)).mpr ?_
  intro a b _ _ ab
  rw [mac_interval]
  change a < b
  exact pairwise_at _ List.pairwise_lt_range ab

private def block (xs : Delay.Stream (Fin w)) (i : Nat) : List Event :=
  if (xs i).isSome then [(i, false), (i, true)] else []

private def owners (xs : Delay.Stream (Fin w)) (len : Nat) :
    (model xs len).Realization id (List.range len) where
  blocks := block xs
  blocksNodup i _ := by unfold block; split <;> simp
  blocksMem i hi e := by
    have lt := List.mem_range.mp hi
    cases h : (xs i).isSome <;>
      simp [model, accModel, sample, accEvents, block, h] <;> grind
  withinCall i _ a b before _ _ := by
    cases h : (xs i).isSome <;> simp [block, h] at before
    obtain ⟨rfl, rfl⟩ := before
    change ¬ ((⟨(i + 4 : Nat), 0⟩ : CutTime) ≤ ⟨i, 0⟩)
    rw [CutTime.not_le_iff_strict]
    exact .inl (show (i : Int) < (↑(i+4 : Nat) : Int) by omega)
  withinOwner i _ a b before ne _ := by
    cases h : (xs i).isSome <;> simp [block, h] at before
    obtain ⟨rfl, rfl⟩ := before
    exact (ne rfl).elim
  publication i := ⟨(i + 4 : Nat), 1⟩
  recordOwner k := match k with | .inl _ => none | .inr i => some i
  records e _ k wrote := by
    rcases e with ⟨i, _ | _⟩ <;> simp [model, accModel, accW, sample] at wrote
    · rcases wrote with rfl | rfl
      · exact .inl rfl
      · exact .inr rfl
    · subst k; exact .inl rfl
  method i := run (accStep (sample xs len) (delta xs)) (block xs i)
  cert _ _ _ := rfl

/-- Collapse one isolated launch and writeback. The abstract state is
the sum, independent of the representation of the forwarding path. -/
private def steps (xs : Delay.Stream (Fin w)) (len : Nat) :
    SourceSteps (source w) xs initial (owners xs len).method where
  key := Sum.inr
  decode := id
  rel s st := st (.inl false) = s
  start := rfl
  idle i empty s st u prev ran := by
    simp [owners, block, empty, run] at ran
    exact ran ▸ prev
  fire i x hit s st u prev ran := by
    simp [owners, block, hit, run, accStep, sample] at ran
    subst u
    simp [source, delta, hit, prev]

private def forward (s : Nat × Nat) := s.1 + s.2

/-- Keep the previous delta separately and forward it on the next clock. -/
private def issue (w : Nat) : Circuit (Option (Fin w)) (Option Nat) where
  State := Nat × Nat
  init := (0, 0)
  tick s x := (x.map (fun a => forward s + a.val), (forward s, (x.map Fin.val).getD 0))

private def writeback : Circuit (Option Nat) Nat where
  State := Nat
  init := 0
  tick s x := (x.getD s, x.getD s)

private def commits (xs : Delay.Stream (Fin w)) := Delay.line 4 ((issue w).run xs)

/-- This invariant only relates the clocked data path and its event
trace. It makes no reference to the source or a serialization. -/
private theorem physical (xs : Delay.Stream (Fin w)) (len k : Nat) (bound : k ≤ len) :
    ∃ st, run (accStep (sample xs len) (delta xs)) ((List.range k).flatMap (tick xs len))
        initial = some st ∧
      st (.inl false) = forward ((issue w).state xs k) ∧
      st (.inl true) = writeback.state (commits xs) k ∧
      ∀ i < k, (issue w).run xs i = (xs i).map (fun _ => st (.inr i)) := by
  induction k with
  | zero => exact ⟨initial, rfl, rfl, rfl, fun i hi => by omega⟩
  | succ k ih =>
    obtain ⟨st, prev, front, back, saved⟩ := ih (by omega)
    have next : forward ((issue w).state xs (k+1)) = st (.inl false) + delta xs k := by
      rw [front, Circuit.state]; rfl
    have now : (issue w).run xs k = (xs k).map (fun x => st (.inl false) + x.val) := by
      rw [front]; rfl
    have late : writeback.state (commits xs) (k+1) =
        (if 4 ≤ k then (xs (k-4)).map (fun _ => st (.inr (k-4))) else none).getD (st (.inl true)) := by
      rw [back, Circuit.state]
      change (Delay.line 4 ((issue w).run xs) k).getD _ = _
      rw [Delay.exact_delay]
      split
      · rw [saved _ (by omega : k-4 < k)]
      · rfl
    rw [List.range_succ, List.flatMap_append, List.flatMap_singleton, run_append, prev, next, late]
    have active : k < len := bound
    have old : k-4 < len := by omega
    by_cases due : 4 ≤ k
    case' pos =>
      have distinct : k-4 ≠ k := by omega
      cases h : xs k <;> cases g : xs (k-4) <;>
        simp [tick, active, due, old, distinct, h, g, run, accStep, sample, delta]
    case' neg =>
      cases h : xs k <;> simp [tick, active, due, h, run, accStep, sample, delta]
    all_goals
      intro i hi
      rcases Nat.lt_or_eq_of_le (Nat.le_of_lt_succ hi) with lt | rfl
      · first | exact saved i lt | simpa [Nat.ne_of_lt lt] using saved i lt
      · simp [now, h]

private def cut (n : Nat) : CutTime := ⟨(n + 4 : Nat), 1⟩

private theorem due_iff (n t : Nat) {phase : Int} (le : phase ≤ 1) :
    (⟨t, phase⟩ : CutTime) ≤ cut n ↔ t < n+1+4 := by
  change ((t : Int) < (↑(n+4 : Nat) : Int) ∨
    (t : Int) = (↑(n+4 : Nat) : Int) ∧ phase ≤ 1) ↔ _
  omega

private theorem filter_slots {α : Type} (k : Nat) (slots : Nat → List α) (keep : α → Bool)
    (test : ∀ i e, e ∈ slots i → (keep e = true ↔ i < k)) :
    ((List.range (k+4)).flatMap slots).filter keep = (List.range k).flatMap slots := by
  rw [List.range_add, List.flatMap_append, List.filter_append]
  have pre : ((List.range k).flatMap slots).filter keep = (List.range k).flatMap slots := by
    apply List.filter_eq_self.mpr
    intro e he
    obtain ⟨i, hi, mem⟩ := List.mem_flatMap.mp he
    exact (test i e mem).mpr (List.mem_range.mp hi)
  rw [pre]
  refine (congrArg (List.append _) ?_).trans (List.append_nil _)
  apply List.filter_eq_nil_iff.mpr
  intro e he kept
  obtain ⟨i, hi, mem⟩ := List.mem_flatMap.mp he
  obtain ⟨j, _, rfl⟩ := List.mem_map.mp hi
  have := (test _ e mem).mp kept
  omega

private theorem prefix_events (xs : Delay.Stream (Fin w)) (n : Nat) :
    let m := model xs (n+1+4)
    m.phys.filter (fun e => decide (m.stamp e ≤ cut n)) =
      (List.range (n+1+4)).flatMap (tick xs (n+1+4)) := by
  dsimp only
  refine filter_slots _ _ _ ?_
  intro t e he
  change decide (accStamp (sample xs (n+1+4)) e ≤ cut n) = true ↔ _
  rw [at_tick he, decide_eq_true_iff, due_iff n t (by decide : (0 : Int) ≤ 1)]

private theorem published (xs : Delay.Stream (Fin w)) (n : Nat) :
    (List.range (n+1+4)).filter
      (fun i => decide ((owners xs (n+1+4)).publication i ≤ cut n)) = List.range (n+1) := by
  let keep := fun i => decide ((owners xs (n+1+4)).publication i ≤ cut n)
  have test (i j : Nat) (mem : j ∈ [i]) : keep j = true ↔ i < n+1 := by
    obtain rfl := List.mem_singleton.mp mem
    change decide ((⟨(j+4 : Nat), 1⟩ : CutTime) ≤ cut n) = true ↔ _
    rw [decide_eq_true_iff, due_iff n (j+4) (by decide : (1 : Int) ≤ 1)]
    omega
  simpa using filter_slots (n+1) (fun i => [i]) keep test

def ann (w : Nat) : Annotation (Fin w) := ⟨Gate.free, timing⟩

/-- The physical answer indexed by launch time, before transport to the pins. -/
def law (xs : Delay.Stream (Fin w)) : Delay.Stream Nat := (issue w).run xs

/-- All streams, including bubbles and sustained one-per-clock traffic.
The simulation of the physical prefix and the proof of an isolated
source step meet at the result record owned by clock n. -/
theorem atomic (w : Nat) : Atomic (ann w) law (source w) := by
  intro xs _
  funext n
  rw [run_at]
  cases hit : xs n with
  | none => simp [law, Circuit.run, issue, hit]
  | some x =>
    let len := n+1+4
    let m := model xs len
    obtain ⟨st, ran, _, _, saved⟩ := physical xs len len (Nat.le_refl _)
    have exec : run m.step (m.phys.filter (fun e => decide (m.stamp e ≤ cut n))) initial = some st := by
      rw [prefix_events xs n]
      exact ran
    have cover : m.RowsCoverFootprints Contract_Acc.contract.rows :=
      (acc_rows_cover_footprints (sample xs len) (delta xs) (historyEvents xs len)
        (unique xs len) (chronological xs len) (inventory xs len)).toRowsCover
    have result : st (.inr n) = ((source w).step ((source w).state xs n) x).1 :=
      checked_row_result m CutTime.le_refl CutTime.le_trans cover (List.range len)
        (covered xs len) (checked xs len) (owners xs len) (fun _ _ => rfl)
        (cut n) st exec (steps xs len) n x hit (published xs n) rfl
    unfold law
    rw [saved n (by unfold len; omega), hit, result]
    rfl

/-- The final value leaves the data path one tick before writeback. -/
def stages (w : Nat) : Circuit (Option (Fin w)) (Option Nat × Nat) :=
  (issue w).thenC ((Circuit.line Nat timing.result).both
    ((Circuit.line Nat timing.publish).thenC writeback))

def hw (w : Nat) : Realization (Fin w) Nat where
  machine := wrap timing ((stages w).thenC (Circuit.arr Prod.fst))
  obligations xs := ∀ len,
    check (sample xs len) Contract_Acc.contract.rows (List.range len) id (List.range len) = true

theorem compliant (w : Nat) : Compliant (ann w) (hw w) law := by
  intro xs _
  apply wrap_correct
  simp only [stages, Circuit.run_thenC, Circuit.run_both, Circuit.run_line, Circuit.run_arr]
  rfl

def supplier (w : Nat) : Certified (source w) where
  ann := ann w
  hw := hw w
  valid := by change 3 ≤ 4; decide
  safe xs _ := checked xs
  correct := refine _ _ _ _ (compliant w) (atomic w)

theorem writeback_value (xs : Delay.Stream (Fin w)) (n : Nat) (x : Fin w) (hit : xs n = some x) :
    ((stages w).run xs (n+4)).2 = ((source w).step ((source w).state xs n) x).1 := by
  simp only [stages, Circuit.run_thenC, Circuit.run_both, Circuit.run_line]
  change writeback.run (Delay.line 4 (law xs)) (n+4) = _
  rw [atomic w xs (free_legal _), Circuit.run, Delay.due, run_at, hit]
  rfl

end Schedcheck.Multicycle.RowAccumulator
