import RowPipeline
import Contract_Shared

/-! One pipelined scaler, shared by the accumulator and two direct
clients. The public order uses one owner per call, in launch order.
Private uses are at +3 for step and +0 for either direct client. -/

open Multicycle.ValueFlow Multicycle.ValueFlow.Composition
open Multicycle.Annotations Multicycle.ProtectedCut
namespace Schedcheck.Multicycle.Shared
open Contract_Shared (Method)

def methods : List Method := [.m_step, .m_applyA, .m_applyB]

theorem full (m : Method) : m ∈ methods := by cases m <;> decide

def slots (l : Layout) : Reservation.Plan Method Unit :=
  fun m => [((), if m = .m_step then l.right else 0)]

def plan := slots ⟨0, 3, RowPipeline.stepTime⟩

def batch : List Method := [.m_step, .m_applyA]

/-- Interval three repeatedly collides with the preceding step.
Interval two interleaves the two uses on opposite phases. -/
theorem intervals (l : Layout) (n : Nat) :
    Reservation.checkPeriod (slots l) batch n = true ↔ 0 < n ∧ l.right % n ≠ 0 := by
  simp [Reservation.checkPeriod, slots, batch, Reservation.phase]

def options (d period : Nat) (recipe : SerialRecipe := {}) :=
  Reservation.layouts batch period recipe RowAccumulator.timing RowPipeline.scaleTime ⟨d,d⟩ slots

theorem options_iff (d period : Nat) (r : SerialRecipe) (l : Layout) :
    l ∈ options d period r ↔
      r.Fits RowAccumulator.timing RowPipeline.scaleTime l ∧ l.out = ⟨d,d⟩ ∧
        0 < period ∧ l.right % period ≠ 0 := by
  rw [options, Reservation.layouts_iff, Reservation.Feasible, ← Reservation.modulo_iff,
    ← intervals, Reservation.checkPeriod, decide_eq_true_iff]

def dates (ls : List Layout) := ls.map fun l => (l.left, l.right)

/-- One extra cycle restores interval three. Both placements meet
the deadline, but only a late launch needs no interstage register. -/
theorem alternatives :
    dates (options 5 2) = [(0,3)] ∧
    dates (options 5 3) = [] ∧
    dates (options 5 4) = [(0,3)] ∧
    dates (options 6 3) = [(0,4),(1,4)] ∧
    dates (options 6 3 { maxGap := some 0 }) = [(1,4)] := by
  decide

variable {H : Type} [DecidableEq H] (s : Sample H Method String)

private def useTime (i : H) :=
  (s.accept i).cycle + if s.method i = .m_step then 3 else 0

omit [DecidableEq H] in
private theorem apart_iff :
    Reservation.Apart plan s ↔
      ∀ i j, i ≠ j → s.live i = true → s.live j = true → useTime s i ≠ useTime s j := by
  simp [Reservation.Apart, plan, slots, useTime]

private theorem cons_iff {α : Type} {x : α} {xs : List α} {p : α → Prop} :
    (∃ a ∈ x :: xs, p a) ↔ p x ∨ ∃ a ∈ xs, p a := by
  simp only [List.mem_cons]
  grind

/-- The three conflict rows are written in one orientation. Testing
both orders of a pair also catches a direct call listed first. -/
private theorem collision (i j : H) (ne : i ≠ j) (li : s.live i = true) (lj : s.live j = true) :
    (.after ∈ selected s Contract_Shared.contract.rows i j ∨
     .after ∈ selected s Contract_Shared.contract.rows j i) ↔ useTime s i = useTime s j := by
  simp only [selected_iff, Contract_Shared.contract, cons_iff]
  cases hi : s.method i <;> cases hj : s.method j <;>
    simp [useTime, Interaction.matches, li, lj, ne, Ne.symm ne, hi, hj,
      Multicycle.Calendar.lag, Span.contains, Span.any, Option.all, CalendarSyntax.Guard.eval] <;>
    grind

private theorem exact_rows (q : List H) (nd : q.Nodup)
    (covered : ∀ i, s.live i = true → i ∈ q)
    (earlier : ∀ i j, s.live i = true → s.live j = true →
      (s.accept i).cycle < (s.accept j).cycle → Before i j q) :
    Satisfies s Contract_Shared.contract.rows id q ↔ Reservation.Apart plan s := by
  rw [apart_iff]
  constructor
  · intro ok
    have no (i j : H) (h : .after ∈ selected s Contract_Shared.contract.rows i j) : False := by
      obtain ⟨row, mem, hit, after⟩ := (selected_iff ..).mp h
      have both : .before ∈ row.restrictions ∧ .separate ∈ row.restrictions := by
        simp only [Contract_Shared.contract, List.mem_cons, List.not_mem_nil, or_false] at mem
        rcases mem with rfl | rfl | rfl | rfl | rfl <;> simp at after ⊢
      have holds := ok.2 i j row mem hit
      have ne := holds .separate both.2
      exact before_asymm nd (holds .before both.1 ne) (holds .after after ne)
    intro i j ne li lj eq
    exact ((collision s i j ne li lj).mpr eq).elim (no i j) (no j i)
  · intro apart
    refine ⟨covered, ?_⟩
    intro i j row mem hit k use
    have facts : i ≠ j ∧ s.live i = true ∧ s.live j = true := by
      simp only [Interaction.matches, Bool.and_eq_true, decide_eq_true_eq] at hit
      grind
    obtain ⟨ne, li, lj⟩ := facts
    have no : .after ∉ row.restrictions := fun h =>
      apart i j ne li lj ((collision s i j ne li lj).mp
        (.inl ((selected_iff ..).mpr ⟨row, mem, hit, h⟩)))
    simp only [Contract_Shared.contract, List.mem_cons, List.not_mem_nil, or_false] at mem
    rcases mem with rfl | rfl | rfl | rfl | rfl <;> simp at no use
    · subst k
      exact ne
    · subst k
      intro _
      simp [Interaction.matches, Multicycle.Calendar.lag, Span.contains, Span.any,
        Option.all, CalendarSyntax.Guard.eval] at hit
      exact earlier i j li lj (by grind)

variable (issued : Nat → List Method)

def passes (n : Nat) :=
  let ids := Reservation.inventory issued n
  check (Reservation.sample .m_step issued n) Contract_Shared.contract.rows ids id ids

/-- In chronological order the handwritten rows accept exactly the
same prefixes as the rows projected from the private binding. -/
theorem public_prefix (n : Nat) :
    passes issued n = true ↔ Reservation.passes plan methods .m_step issued n = true := by
  have covered := Reservation.covered .m_step issued n
  have nd := Reservation.unique issued n
  have sorted : (Reservation.inventory issued n).Pairwise (fun i j => i.1 ≤ j.1) := by
    apply List.pairwise_flatMap.mpr
    constructor
    · intro t _
      apply List.pairwise_map.mpr
      exact List.nodup_range.imp (by simp)
    · apply List.pairwise_lt_range.imp
      intro i j lt a left b right
      obtain ⟨_, _, rfl⟩ := List.mem_map.mp left
      obtain ⟨_, _, rfl⟩ := List.mem_map.mp right
      exact Nat.le_of_lt lt
  unfold passes
  rw [check_iff _ _ _ covered, and_iff_right nd, Reservation.passes_at _ _ _ _ full,
    exact_rows _ _ nd covered]
  · simp [plan, slots]
  · intro i j li lj lt
    change i.1 < j.1 at lt
    have ne : i ≠ j := fun eq => Nat.ne_of_lt lt (congrArg Prod.fst eq)
    exact (before_total ne (covered i li) (covered j lj)).resolve_right
      (fun rev => Nat.not_le_of_lt lt
        (pairwise_at (fun a b : Nat × Nat => a.1 ≤ b.1) sorted rev))

theorem public_iff :
    (∀ n, passes issued n = true) ↔ Reservation.CollisionFree plan issued := by
  simp only [public_prefix, Reservation.passes_iff _ _ _ _ full]

theorem service (n : Nat) (pos : 0 < n) :
    (∀ k, passes (Reservation.recurring batch n) k = true) ↔ 3 % n ≠ 0 := by
  have exactPeriod := Reservation.checkPeriod_iff plan batch n
  rw [plan, intervals, and_iff_right pos, and_iff_right pos] at exactPeriod
  rw [public_iff, ← Reservation.faithful_iff]
  exact exactPeriod.symm

/-- Refusing the second offer leaves its other resource available
to the third. A double booking within one offer also reserves nothing.
Accepted reservations persist through their due tick and then expire. -/
theorem indivisible :
    let offers : Nat → List (List (Reservation.Slot Nat))
      | 0 => [[(0,2)], [(1,1),(0,2)], [(1,1)], [(2,0),(2,0)], [(2,0)]]
      | 1 => [[(1,0)], [(0,1)], [(0,0)]]
      | _ => [[(0,0)], [(1,0)]]
    (List.range 4).map (fun t => ((Reservation.arbiter id).run offers t).map Option.isSome) =
      [[true,false,true,false,true], [false,false,true], [false,true], [true,true]] := by
  decide

end Schedcheck.Multicycle.Shared
