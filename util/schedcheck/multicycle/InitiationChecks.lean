import PairInitiation
import RowFootprintExamples
import SharedSchedule

/-! Executable boundary cases and a complete choice of placement,
publication vector and initiation interval. -/

open Multicycle.Annotations Multicycle.ValueFlow.Composition.Reservation
namespace Schedcheck.Multicycle.InitiationChecks
open PairTiming

/-- Shift both sites well past zero. Only their relative times matter.
The last phase of the first call may precede the first phase of the next. -/
private def shifted (phase : Int) (hit : Bool := true) : Horizon.Pattern Unit Bool where
  sites _ := [false,true]
  time _ j := if j then ⟨12,phase⟩ else ⟨9,0⟩
  publish _ := ⟨1000000,3⟩
  interferes _ _ _ _ := hit

theorem boundaries :
    (shifted (-1)).minII () = 3 ∧ (shifted 0).minII () = 4 ∧
    (shifted 1).minII () = 4 ∧ (shifted 1 false).minII () = 1 ∧
    ({ shifted 1 with sites := fun _ => [] }).minII () = 1 ∧
    (shifted 1 false).test () () (.lag 0) .forward = true := by decide

/-- Front and back use distinct shared cells. The private result does
not induce a cross-call dependence at the +4 writeback clock. -/
theorem accumulator :
    let f := RowFootprintExamples.AccHorizon.pattern true
    (f.publish .m_mac).cycle = 4 ∧ f.minII .m_mac = 1 ∧ f.minII .m_clear = 1 := by decide

theorem pair :
    g.minII (timing standard).choice.1 true = 3 ∧
    g.minII (timing held).choice.1 true = 3 ∧
    g.minII (timing faster).choice.1 true = 2 ∧
    g.minII (timing standard).choice.1 false = 1 := by decide

theorem limiting_sites :
    (g.pattern (choose 2 3)).blockers true 2 = [(true,false)] ∧
    (g.pattern (choose 2 3)).blockers true 3 = [] := by decide

/-- Reuse the emitted total port at +0 and +3. Both accesses are
reads. Simultaneous calls share one argument wire, so permitting
different arguments can still exclude a period. -/
private def twiceOn (port : MkPair.X.M) :=
  { family 3 with child := fun _ _ => port }

private def repeatPort (port : MkPair.X.M) (k : Fin 4) (inputs : List Bool) :=
  ((twiceOn port).fastestStream? [k] {} [] true inputs (fun _ _ => ([] : List (Slot Unit)))).map
    Prod.snd

theorem shared_wire :
    let read := twiceOn GeneratedPair.total
    read.minII 3 true = 1 ∧ read.nativeGaps 3 true [false] = [] ∧
    read.nativeGaps 3 true [false,true] = [3] ∧
    repeatPort GeneratedPair.total 3 [false] = some 1 ∧
    repeatPort GeneratedPair.total 3 [false,true] = some 2 ∧
    repeatPort GeneratedPair.copy 0 [false,true] = none := by decide

theorem periods :
    [0,1,2,3,4,5,6].map (fun d => (twiceOn GeneratedPair.total).checkStream
      3 true [false,true] (fun _ _ => ([] : List (Slot Unit))) d) =
      [false,false,true,false,true,true,true] := by decide

private def twice (gap : Nat) : Plan Bool Unit := fun _ => [((),0),((),gap)]

/-- At period two the use at +6 collides three initiations later.
Even above the least legal period there can be holes. -/
theorem nonadjacent :
    minimumPeriod? (twice 6) [true] = some 4 ∧
    checkPeriod (twice 6) [true] 6 = false ∧
    checkPeriod (twice 6) [true] 7 = true ∧
    minimumPeriod? (twice 0) [true] = none ∧
    minimumPeriod? (twice 0) [] 0 = some 1 ∧
    minimumPeriod? (twice 6) [true] 1000000 = some 1000000 := by decide

/-- The state requires at least three clocks. The reservation plan
works at two but excludes three. The first common period is four. -/
theorem combined :
    let f := g.pattern (choose 2 2)
    f.minII true = 3 ∧ minimumPeriod? (twice 3) [true] = some 2 ∧
    f.minIIWith? true (twice 3) = some 4 ∧ f.minIIWith? true (twice 0) = none ∧
    minimumPeriod? Shared.plan Shared.batch = some 2 ∧
    minimumPeriod? Shared.plan Shared.batch 3 = some 4 := by decide

/-- Total and put share one issue port. Copy has its own hardware.
The dates are taken from the placement being considered. -/
def onePort := g.reservations fun m => if m = GeneratedPair.copy then [] else [((),0)]

private def result (x : Bool) (plan : Fin 3 → Plan Bool Unit) :=
  (g.fastestStream? candidates.reverse (forward 3) (traffic 3) x [false,true] plan).map
    fun (s,d) => (clocks s,d)

/-- Reverse the candidates to put the slowest first. Sharing the port
excludes k = 0. Binding copy to that same port rules out the immediate call.
Without a binding, ties on that method preserve candidate priority. -/
theorem selection :
    result true (fun _ _ => []) = some ((0,0,0),1) ∧
    result true onePort = some ((1,1,0),2) ∧
    result false (g.reservations fun _ => [((),0)]) = none ∧
    result false (fun _ _ => []) = some ((2,2,0),1) := by decide

theorem choice :
    g.fastestStream? candidates.reverse (forward 3) (traffic 3) true [false,true] onePort =
      some (choose 1 1,2) := by
  obtain ⟨⟨s,d⟩,pick,eq⟩ := Option.map_eq_some_iff.mp selection.2.1
  obtain ⟨a,b⟩ := Prod.mk.inj eq
  rw [pick, clocks_injective s (choose 1 1) a, b]

/-- Every finite prefix of the selected two-clock stream has a
hardware execution and an atomic explanation for every payload. -/
theorem circuit {V : Type} [Inhabited V] [DecidableEq V] (n : Nat) (arg : Fin n → V) :
    ∃ τ : PairFootprints.Timing, τ.choice = choose 1 1 ∧
      Repetition.Verified τ true 2 n arg ∧ Sustains (onePort 1) [true] 2 ∧
      ∀ s d, g.StreamII candidates.reverse (forward 3) (traffic 3) true [false,true] onePort s d →
        2 ≤ d :=
  Repetition.optimized true 2 n arg choice

end Schedcheck.Multicycle.InitiationChecks
