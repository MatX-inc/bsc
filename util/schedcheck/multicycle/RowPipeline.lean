import SchedcheckMulticycle
import RowAccumulator
import Contract_Scale
import Contract_Pipe

/-! Scheduling the step port of Pipe. The accumulator and scaler are
private to this operation. Both can take one input per clock. The
argument alphabet is finite, while the running sum is unbounded. -/

open Multicycle.ValueFlow Multicycle.ValueFlow.Composition
namespace Schedcheck.Multicycle.RowPipeline
open RowAccumulator (timing)

def scaleTime : Timing :=
  let clk := Contract_Scale.clock .m_apply
  ⟨clk.result.getD clk.publish, clk.publish⟩

def stepTime : Timing :=
  let clk := Contract_Pipe.clock .m_step
  ⟨clk.result.getD clk.publish, clk.publish⟩

def scale (factor : Nat) : Spec Nat Nat Unit := ⟨(), fun _ x => (factor * x, ())⟩

def scalePasses (xs : Delay.Stream Nat) :=
  Multicycle.Annotations.RowGate.passes Contract_Scale.contract.rows (fun _ => false) .m_apply
    (fun i => (xs i).map (fun _ => .m_apply))

/-- The scaler's conflict applies only within a tick. Its one-call
port can therefore accept every stream, even at full throughput. -/
theorem scale_rows (xs : Delay.Stream Nat) : ∀ n, scalePasses xs n = true := by
  let rows := Contract_Scale.contract.rows
  let solve := Multicycle.Annotations.RowGate.infer rows (fun _ => false)
  let g := solve.get (by decide)
  have found : solve = some g := (Option.some_get _).symm
  have exactRows := (Multicycle.Annotations.RowGate.infer_sound rows (fun _ => false)
    .m_apply (g := g) found).1
  apply (exactRows (fun i => (xs i).map (fun _ => .m_apply))).mp
  refine ⟨fun _ _ _ => rfl, ?_⟩
  intro i j _ _ lt _ _ bound
  change j-i ≤ 0 at bound
  omega

def scaler (factor : Nat) : Certified (scale factor) :=
  let c := registers (scale factor) scaleTime 0 (Nat.zero_le _) (by change 2 ≤ 2; decide)
  { c with
    hw := { c.hw with obligations := fun xs => c.hw.obligations xs ∧ ∀ n, scalePasses xs n = true }
    safe := fun xs ok => ⟨c.safe xs ok, scale_rows xs⟩ }

def source (w factor : Nat) := (RowAccumulator.source w).seq (scale factor)

def design (w factor : Nat) : Design (source w factor) (Gate.free.meet Gate.free) :=
  .series (.fixed (RowAccumulator.supplier w)) (.fixed (scaler factor))
    (unguarded (RowAccumulator.supplier w) (scaler factor) rfl)

def target (w : Nat) (tm : Timing) : Annotation (Fin w) := ⟨Gate.free, tm⟩

def layout (w factor : Nat) (l : Layout) : Schedule (design w factor).shape :=
  (l, timing, scaleTime)

private theorem traffic {w : Nat} (xs : Delay.Stream (Fin w)) :
    Legal (Gate.free.meet Gate.free) xs :=
  (legal_meet _ _ _).mpr ⟨free_legal xs, free_legal xs⟩

/-- A physical run exists for every offer stream. Every such run has
the exact pins, including bubbles, and retires the original source. -/
def Implements {w factor : Nat} (c : Certified (source w factor)) (tm : Timing) : Prop :=
  let b := RegisterMachine.binding (controller c)
  ∀ xs, (∃ ys states, b.Run xs ys states) ∧
    ∀ ys states, b.Run xs ys states →
      ys = trace tm xs ((source w factor).run xs) ∧
      (observer Nat tm).run ys = (source w factor).run (Delay.line tm.publish xs)

private theorem observes {w factor : Nat} {c : Certified (source w factor)}
    {tm : Timing} {xs : Delay.Stream (Fin w)} {ys : Nat → Pins Nat}
    (ann : c.ann = target w tm) (ok : Agreement c xs ys) :
    ys = trace tm xs ((source w factor).run xs) ∧
      (observer Nat tm).run ys = (source w factor).run (Delay.line tm.publish xs) := by
  have pins := ok.external
  have retired := ok.atomic
  simp only [ann, target, grant_identity _ xs (free_legal xs)] at pins retired
  exact ⟨pins, retired⟩

/-- The inferred offsets go through the ordinary supplied-schedule
checker, including its traffic check. The same installed circuit works
for all streams, with no assumed supplier or run. -/
theorem scheduled (w factor : Nat) (r : SerialRecipe) (l : Layout)
    (found : r.infer timing scaleTime = some l) :
    ∃ c, build? (design w factor) (layout w factor l) (target w l.out)
        (List.finRange w) List.mem_finRange = some c ∧ Implements c l.out := by
  have fit := (r.infer_sound timing scaleTime found).1.1
  have ok : qualify (design w factor) (layout w factor l) (target w l.out)
      (List.finRange w) = true := by
    refine (qualify_iff _ _ _ _ List.mem_finRange).mpr ⟨⟨?_, rfl⟩, fun xs _ => traffic xs⟩
    change (Shape.series (.fixed timing) (.fixed scaleTime)).check
      (l, timing, scaleTime) = true
    simp [Shape.check, Shape.time, checkSerial_iff, fit]
  refine ⟨install _ _ _ _ List.mem_finRange ok, by simp [build?, ok], ?_⟩
  intro xs
  obtain ⟨ann, live, sound, _⟩ := checked_schedule _ _ _ _ List.mem_finRange ok xs
  exact ⟨live, fun ys states run => observes ann (sound ys states run)⟩

/-- With only a public target, the existing synthesis procedure may
choose its own private offsets. The lower bound is exact for this design. -/
theorem synthesized_iff (w factor : Nat) (tm : Timing) :
    (∃ c, synthesize (design w factor) (target w tm) (List.finRange w)
        List.mem_finRange = .ok c ∧ Implements c tm) ↔
      5 ≤ tm.result ∧ tm.result ≤ tm.publish := by
  have feasible : Feasible (design w factor) (target w tm) ↔
      5 ≤ tm.result ∧ tm.result ≤ tm.publish := by
    rw [feasible_iff]
    have accepts : ∀ xs, Legal (target w tm).gate xs → Legal (Gate.free.meet Gate.free) xs :=
      fun xs _ => traffic xs
    rw [and_iff_left accepts]
    change checkTarget (.series (.fixed ⟨3,4⟩) (.fixed ⟨2,2⟩)) tm = true ↔ _
    simp [checkTarget, checkDeadline, Shape.earliest, earliestSerial]
    omega
  rw [← feasible, ← synthesize_iff _ _ (List.finRange w) List.mem_finRange]
  constructor
  · exact fun ⟨c, found, _⟩ => ⟨c, found⟩
  · rintro ⟨c, found⟩
    refine ⟨c, found, ?_⟩
    intro xs
    obtain ⟨ann, live, sound, _⟩ := checked_target _ _ _ List.mem_finRange c found xs
    exact ⟨live, fun ys states run => observes ann (sound ys states run)⟩

/-- With a common result and publication deadline d these inequalities
describe all the freedom in the two launch offsets. -/
theorem offsets (d x y : Nat) :
    ({result := some d, publish := some d} : SerialRecipe).Fits timing scaleTime
      ⟨x, y, ⟨d,d⟩⟩ ↔ x + 3 ≤ y ∧ y + 2 ≤ d := by
  change SerialRecipe.Fits _ ⟨3,4⟩ ⟨2,2⟩ _ ↔ _
  simp [SerialRecipe.Fits, ← checkSerial_iff, checkSerial]
  omega

theorem alternatives :
    let solve := fun r : SerialRecipe => r.infer timing scaleTime
    solve {} = some ⟨0,3,stepTime⟩ ∧
    solve {publish := some 4} = none ∧
    solve {minGap := 1} = some ⟨0,4,⟨6,6⟩⟩ ∧
    solve {right := some 4, maxGap := some 0} = some ⟨1,4,⟨6,6⟩⟩ ∧
    solve {left := some 0, right := some 4, maxGap := some 0} = none := by decide

section Clear
open Multicycle.Annotations

private def pair (x t : Nat) : Sample Bool Contract_Acc.Method String where
  live _ := true
  method i := if i then .m_clear else .m_mac
  accept i := ⟨if i then t else x, 0⟩
  observe _ _ _ := false

/-- Require the step before a separate, directly delegated clear. -/
def childOrder (x t : Nat) :=
  RowOrder.infer (pair x t) Contract_Acc.contract.rows [false,true] id [false,true] []

theorem child_order_iff (x t : Nat) :
    childOrder x t = some [false,true] ↔ x + 5 ≤ t := by
  have test : childOrder x t = some [false,true] ↔
      check (pair x t) Contract_Acc.contract.rows [false,true] id [false,true] = true :=
    ⟨fun found => (RowOrder.infer_sound _ _ _ _ _ _ found).2.1,
     fun ok => RowOrder.keep_priority _ _ _ _ _ _ ok (by simp [RowOrder.Respects])⟩
  rw [test]
  simp [check, pair, Contract_Acc.contract, selected, Interaction.matches,
    Multicycle.Calendar.lag, Span.contains, Span.any, Option.all, CalendarSyntax.Guard.eval,
    obeys, Multicycle.PrincipalSource.pairs]
  constructor
  · rintro ⟨conflict, _⟩
    have no := conflict .after
    simp at no
    omega
  · intro h
    exact ⟨fun _ _ _ _ => by omega, by omega⟩

/-- This is a pair placement and visibility requirement. It is separate
from the service policy that decides when to grant competing offers. -/
def allowsClear (l : Layout) (t : Nat) : Bool :=
  decide (childOrder l.left t = some [false,true] ∧ l.out.publish ≤ t)

theorem allows_clear_iff {l : Layout} (fit : SerialOK timing scaleTime l) (t : Nat) :
    allowsClear l t = true ↔ l.out.publish ≤ t := by
  change SerialOK ⟨3,4⟩ ⟨2,2⟩ l at fit
  obtain ⟨valid, handoff, ready, _, _⟩ := fit
  simp only [Timing.Valid] at valid
  simp only at handoff ready
  rw [allowsClear, decide_eq_true_iff, child_order_iff]
  omega

def withClear (r : SerialRecipe) (t : Nat) : Option Layout :=
  (r.infer timing scaleTime).filter (fun l => allowsClear l t)

theorem with_clear_iff (r : SerialRecipe) (t : Nat) :
    (withClear r t).isSome = true ↔ ∃ l, r.Fits timing scaleTime l ∧ allowsClear l t = true := by
  rw [Option.isSome_iff_exists]
  constructor
  · rintro ⟨l, hit⟩
    obtain ⟨found, visible⟩ := Option.filter_eq_some_iff.mp hit
    exact ⟨l, (r.infer_sound _ _ found).1, visible⟩
  · rintro ⟨l, fit, visible⟩
    obtain ⟨best, found⟩ := Option.isSome_iff_exists.mp
      ((r.infer_iff timing scaleTime).mpr ⟨l, fit⟩)
    obtain ⟨valid, least⟩ := r.infer_sound _ _ found
    exact ⟨best, Option.filter_eq_some_iff.mpr ⟨found, (allows_clear_iff valid.1 t).mpr
      (Nat.le_trans (least l fit).2.2.2 ((allows_clear_iff fit.1 t).mp visible))⟩⟩

theorem clear_at_five (l : Layout) :
    SerialOK timing scaleTime l ∧ allowsClear l 5 = true ↔ l = ⟨0,3,stepTime⟩ := by
  rcases l with ⟨x, y, ⟨z, p⟩⟩
  rw [show timing = ⟨3,4⟩ from rfl, show scaleTime = ⟨2,2⟩ from rfl,
    show stepTime = ⟨5,5⟩ from rfl, ← checkSerial_iff]
  simp [checkSerial, allowsClear, child_order_iff]
  omega

theorem delayed_clear :
    childOrder 0 5 = some [false,true] ∧
    withClear {result := some 6} 5 = none ∧
    withClear {result := some 6} 6 = some ⟨0,3,⟨6,6⟩⟩ := by decide

end Clear

/-- The empty recipe meets the step port's advertised timing. Every
present input is accepted, even on consecutive clocks. At +5 the
result and the retained publication are the scaled running sum. -/
theorem step (w factor : Nat) :
    ∃ c, build? (design w factor) (layout w factor ⟨0,3,stepTime⟩) (target w stepTime)
        (List.finRange w) List.mem_finRange = some c ∧
      let b := RegisterMachine.binding (controller c)
      ∀ xs, (∃ ys states, b.Run xs ys states) ∧
        ∀ ys states, b.Run xs ys states → ∀ n,
          let answer := (xs n).map (fun x => factor * ((RowAccumulator.source w).state xs n + x.val))
          (ys n).accepted = (xs n).isSome ∧
          (ys (n+5)).done = (xs n).isSome ∧
          (ys (n+5)).value = answer ∧
          (observer Nat stepTime).run ys (n+5) = answer := by
  obtain ⟨c, installed, correct⟩ := scheduled w factor {} _ alternatives.1
  refine ⟨c, installed, fun xs => ⟨(correct xs).1, ?_⟩⟩
  intro ys states run n
  obtain ⟨pins, retired⟩ := (correct xs).2 ys states run
  rw [retired, run_delay, pins]
  have value : (source w factor).run xs n =
      (xs n).map (fun x => factor * ((RowAccumulator.source w).state xs n + x.val)) := by
    rw [source, run_at, state_seq]
    rfl
  change (trace ⟨5,5⟩ xs _ n).accepted = _ ∧ _
  simp only [trace, show stepTime = ⟨5,5⟩ from rfl, Delay.due, value, and_self]

end Schedcheck.Multicycle.RowPipeline
