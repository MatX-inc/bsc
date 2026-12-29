import Boundary
import RowFootprintBridge

/-! One owner slot per input clock, including empty slots. A supplier
proves the effect of a single owner in isolation. The row check justifies
using that effect to explain an observation of the interleaved machine. -/

open Multicycle.ValueFlow Multicycle.ValueFlow.Composition
open Multicycle.Annotations Multicycle.ProtectedCut
namespace Schedcheck.Multicycle

variable {A B S K V : Type} {f : Spec A B S} {xs : Delay.Stream A}
    {initial : Store K V} {method : Step Nat K V}

/-- A local simulation of the original source. Each accepted clock
owns its result even when consecutive payloads are equal. -/
structure SourceSteps (f : Spec A B S) (xs : Delay.Stream A)
    (initial : Store K V) (method : Step Nat K V) where
  key : Nat → K
  decode : V → B
  rel : S → Store K V → Prop
  start : rel f.init initial
  idle : ∀ i, xs i = none → ∀ s st u, rel s st → method i st = some u → rel s u
  fire : ∀ i x, xs i = some x → ∀ s st u, rel s st → method i st = some u →
    rel (f.step s x).2 u ∧ decode (u (key i)) = (f.step s x).1

private theorem SourceSteps.prefix (p : SourceSteps f xs initial method) (n : Nat)
    (st : Store K V) (ran : run method (List.range n) initial = some st) :
    p.rel (f.state xs n) st := by
  induction n generalizing st with
  | zero =>
    have eq : initial = st := Option.some.inj ran
    exact eq ▸ p.start
  | succ n ih =>
    rw [List.range_succ, run_append] at ran
    obtain ⟨u, before, last⟩ := Option.bind_eq_some_iff.mp ran
    have step : method n u = some st := by simpa [run] using last
    rw [Spec.state]
    cases h : xs n with
    | none => exact p.idle n h _ _ _ (ih u before) step
    | some x => exact (p.fire n x h _ _ _ (ih u before) step).1

/-- At this cut precisely the slots through n are due. Later slots may
already have modified private state. Only the owned record is compared
with the independently specified source operation. -/
theorem checked_row_result {H M G E T : Type}
    [DecidableEq H] [DecidableEq M] [DecidableEq E] [LE T] [DecidableLE T]
    (m : FootprintModel H M G E K V T)
    (refl : ∀ x : T, x ≤ x) (trans : ∀ {x y z : T}, x ≤ y → y ≤ z → x ≤ z)
    {rows : List (Interaction M G)} (cover : m.RowsCoverFootprints rows)
    (ids : List H) (covered : ∀ h, m.sample.live h = true → h ∈ ids)
    {owner : H → Nat} {q : List Nat} (ok : check m.sample rows ids owner q = true)
    (real : m.Realization owner q)
    (native : ∀ h, m.sample.live h = true → real.publication (owner h) = m.callPublish h)
    (cut : T) (st : Store K V)
    (ran : run m.step (m.phys.filter (fun e => decide (m.stamp e ≤ cut))) initial = some st)
    (steps : SourceSteps f xs initial real.method) (n : Nat) (x : A) (fire : xs n = some x)
    (due : q.filter (fun i => decide (real.publication i ≤ cut)) = List.range (n+1))
    (owns : real.recordOwner (steps.key n) = some n) :
    steps.decode (st (steps.key n)) = (f.step (f.state xs n) x).1 := by
  obtain ⟨u, serial, agree⟩ := checked_rows_publish_atomically m refl trans cover
    ids covered ok real native cut initial st ran
  rw [due] at serial agree
  rw [agree _ ⟨n, List.self_mem_range_succ, owns⟩]
  rw [List.range_succ, run_append] at serial
  obtain ⟨v, before, last⟩ := Option.bind_eq_some_iff.mp serial
  exact (steps.fire n x fire _ _ _ (steps.prefix n v before) (by simpa [run] using last)).2

/-- A scheduler picks one order for the entire observation class.
For any actual member, instantiate that supplier's private realization
after the public choice has been made. -/
theorem common_order_atomicity {H M G E P T : Type}
    [DecidableEq H] [DecidableEq M] [DecidableEq E] [DecidableEq P] [LE T] [DecidableLE T]
    {first : Sample H M G} {others : List (Sample H M G)} {rows : List (Interaction M G)}
    {ids : List H} {owner : H → P} {priority q : List P} {required : List (P × P)}
    (found : RowOrder.common first rows ids owner priority required others = some q)
    (m : FootprintModel H M G E K V T) (member : m.sample ∈ first :: others)
    (refl : ∀ x : T, x ≤ x) (trans : ∀ {x y z : T}, x ≤ y → y ≤ z → x ≤ z)
    (cover : m.RowsCoverFootprints rows) (covered : ∀ h, m.sample.live h = true → h ∈ ids)
    (real : m.Realization owner q)
    (native : ∀ h, m.sample.live h = true → real.publication (owner h) = m.callPublish h)
    (cut : T) (st : Store K V)
    (ran : run m.step (m.phys.filter (fun e => decide (m.stamp e ≤ cut))) initial = some st) :
    let due := q.filter (fun i => decide (real.publication i ≤ cut))
    ∃ u, run real.method due initial = some u ∧ Agree (Observed real.recordOwner due) st u :=
  checked_rows_publish_atomically m refl trans cover ids covered
    ((RowOrder.common_sound _ _ _ _ _ _ _ found).2.2 _ member) real native cut initial st ran

end Schedcheck.Multicycle
