import SharedArbiter

/-! A single scaler with a two-clock return tag. The valid bit of the
accumulator result supplies the current reservation. Direct clients
share the remaining slots and have no access to accumulator state. -/

open Multicycle.ValueFlow Multicycle.ValueFlow.Composition
namespace Schedcheck.Multicycle.Shared
open Contract_Shared (Method)

abbrev Tagged := Option (Method × Nat)

def extract (m : Method) (z : Tagged) : Option Nat :=
  z.bind fun x => if x.1 = m then some x.2 else none

variable {w : Nat}

private def select (o : Offer w) (acc : Option Nat) (won : Option Side) : Tagged :=
  match acc with
  | some y => some (.m_step, y)
  | none => won.bind fun s => (o.direct s).map (s.method, ·)

def selector (w : Nat) (p : Policy) : Circuit (Offer w × Option Nat) (Bool × Tagged) where
  State := Side
  init := p.initial
  tick first x :=
    let won := pick first x.2.isNone x.1
    ((x.1.step.isSome, select x.1 x.2 won), p.next first won)

def router (w : Nat) (p : Policy) : Circuit (Offer w) (Bool × Tagged) :=
  let acc := (Circuit.arr Offer.step).thenC (RowAccumulator.supplier w).hw.values
  ((Circuit.arr id).both acc).thenC (selector w p)

private def join (m : Option Method) (v : Option Nat) : Tagged :=
  m.bind fun tag => v.map (tag, ·)

/-- The tag line and the single scaler see the very same input. -/
def taggedScaler (factor : Nat) : Circuit Tagged Tagged :=
  let tag := (Circuit.arr fun z : Tagged => z.map Prod.fst).thenC (Circuit.line Method 2)
  let data := (Circuit.arr fun z : Tagged => z.map Prod.snd).thenC (RowPipeline.scaler factor).hw.values
  (tag.both data).thenC (Circuit.arr fun pair => join pair.1 pair.2)

abbrev Outputs := Method → Pins Nat

def demux (step : Bool) (current returned : Tagged) (m : Method) : Pins Nat :=
  let grant := if m = .m_step then step else (extract m current).isSome
  let answer := extract m returned
  ⟨grant, answer, answer.isSome⟩

def machine (w factor : Nat) (p : Policy) : Circuit (Offer w) Outputs :=
  let scale := (Circuit.arr Prod.snd).thenC (taggedScaler factor)
  (router w p).thenC (((Circuit.arr id).both scale).thenC
    (Circuit.arr fun x => demux x.1.1 x.1.2 x.2))

variable (p : Policy) (factor : Nat) (xs : Nat → Offer w)

def front := Delay.line 3 ((RowAccumulator.source w).run (inputs xs))

theorem front_free (t : Nat) : (front xs t).isNone = freeAt xs t := by
  simp only [front, freeAt, Delay.exact_delay]
  split <;> simp [run_at]

def drive (t : Nat) := select (xs t) (front xs t) (winner p xs t)

theorem route :
    (router w p).run xs = fun t => ((xs t).step.isSome, drive p xs t) := by
  have acc : (RowAccumulator.supplier w).hw.values.run (inputs xs) = front xs :=
    values_correct (RowAccumulator.supplier w) _ (free_legal _)
  let pairs := fun t => (xs t, front xs t)
  have state (t : Nat) : (selector w p).state pairs t = turn p xs t := by
    induction t with
    | zero => rfl
    | succ t ih =>
      rw [Circuit.state, ih, turn]
      change p.next _ (pick _ (front xs t).isNone _) = _
      rw [front_free]
  simp only [router, Circuit.run_thenC, Circuit.run_both, Circuit.run_arr, id]
  change (selector w p).run (fun t => (xs t, (RowAccumulator.supplier w).hw.values.run (inputs xs) t)) = _
  rw [acc]
  funext t
  change ((selector w p).tick ((selector w p).state pairs t) (pairs t)).1 = _
  rw [state]
  simp only [selector, pairs, front_free, drive, winner]

theorem scale_slot (zs : Nat → Tagged) (m : Method) (t : Nat) :
    extract m ((taggedScaler factor).run zs t) =
      (Delay.line 2 (fun i => extract m (zs i)) t).map (factor * ·) := by
  let data := fun i => (zs i).map Prod.snd
  have scale : (RowPipeline.scaler factor).hw.values.run data =
      Delay.line 2 ((RowPipeline.scale factor).run data) :=
    values_correct (RowPipeline.scaler factor) data (free_legal _)
  simp only [taggedScaler, Circuit.run_thenC, Circuit.run_both, Circuit.run_line, Circuit.run_arr]
  change extract m (join _ ((RowPipeline.scaler factor).hw.values.run data t)) = _
  rw [scale]
  simp only [Delay.exact_delay]
  split
  · cases hit : zs (t-2) with
    | none => simp [run_at, data, hit, join, extract]
    | some z =>
      by_cases eq : z.1 = m <;> simp [run_at, data, hit, join, extract, eq, RowPipeline.scale]
  · rfl

def direct (s : Side) (t : Nat) : Option Nat :=
  if winner p xs t = some s then (xs t).direct s else none

theorem step_slot (t : Nat) :
    extract .m_step (drive p xs t) = front xs t := by
  unfold drive
  cases front xs t with
  | some => rfl
  | none =>
    cases winner p xs t with
    | none => rfl
    | some s =>
      cases s <;> simp [select, Side.method, extract, Option.bind_map]

theorem direct_slot (s : Side) (t : Nat) :
    extract s.method (drive p xs t) = direct p xs s t := by
  unfold drive direct winner
  rw [← front_free]
  cases front xs t with
  | some => cases s <;> rfl
  | none =>
    cases pick (turn p xs t) (Option.isNone (none : Option Nat)) (xs t) with
    | none => rfl
    | some r =>
      cases h : (xs t).direct r <;> cases s <;> cases r <;>
        simp [select, h, Side.method, extract]

/-- The reference state sees a launch for the first time at its
public completion clock. A direct application has no state effect. -/
def retire {A S : Type} (clock : MethodClock) (f : Spec A Nat S)
    (args : Delay.Stream A) (t : Nat) : Pins Nat :=
  let due := Delay.line clock.publish args
  ⟨(args t).isSome, f.run due t, (due t).isSome⟩

def publications (t : Nat) : Outputs
  | .m_step =>
    retire (Contract_Shared.clock .m_step) (RowPipeline.source w factor) (inputs xs) t
  | .m_applyA =>
    retire (Contract_Shared.clock .m_applyA) (RowPipeline.scale factor) (direct p xs .a) t
  | .m_applyB =>
    retire (Contract_Shared.clock .m_applyB) (RowPipeline.scale factor) (direct p xs .b) t

private theorem direct_publication (s : Side) (t : Nat) :
    publications p factor xs t s.method =
      retire (Contract_Shared.clock s.method) (RowPipeline.scale factor) (direct p xs s) t := by
  cases s <;> rfl

private theorem frame (t : Nat) :
    (machine w factor p).run xs t = demux (xs t).step.isSome (drive p xs t)
      ((taggedScaler factor).run (drive p xs) t) := by
  simp only [machine, Circuit.run_thenC, Circuit.run_both, Circuit.run_arr, id, route]

theorem step_pins (t : Nat) :
    (machine w factor p).run xs t .m_step = publications p factor xs t .m_step := by
  rw [frame, demux, scale_slot, funext (step_slot p xs), front, Delay.split, ← run_delay]
  simp only [publications, retire, Contract_Shared.clock, RowPipeline.source, run_seq, ite_true]
  simp only [run_at, Option.isSome_map]
  rfl

theorem direct_pins (s : Side) (t : Nat) :
    (machine w factor p).run xs t s.method = publications p factor xs t s.method := by
  have ne : s.method ≠ .m_step := by cases s <;> decide
  have delay : (Contract_Shared.clock s.method).publish = 2 := by cases s <;> rfl
  rw [frame, demux, scale_slot, funext (direct_slot p xs s), direct_slot, direct_publication]
  simp only [ite_eq_right ne, retire, delay, Option.isSome_map]
  rfl

theorem outputs : (machine w factor p).run xs = publications p factor xs := by
  funext t m
  cases m with
  | m_step => exact step_pins p factor xs t
  | m_applyA => exact direct_pins p factor xs .a t
  | m_applyB => exact direct_pins p factor xs .b t

theorem direct_grant (s : Side) (t : Nat) :
    (publications p factor xs t s.method).accepted = true ↔ winner p xs t = some s := by
  rw [direct_publication]
  change (direct p xs s t).isSome = true ↔ _
  by_cases h : winner p xs t = some s
  · simp [direct, h, (requested _ _ _ _ h).2]
  · simp [direct, h]

def observed (ys : Nat → Outputs) (t : Nat) :=
  methods.filter (fun m => (ys t m).accepted)

theorem grants_visible : observed (publications p factor xs) = issued p xs := by
  funext t
  rw [observed, ← grant_list]
  congr 1
  funext m
  cases m with
  | m_step => rfl
  | m_applyA => exact Bool.eq_iff_iff.mpr ((direct_grant p factor xs .a t).trans decide_eq_true_iff.symm)
  | m_applyB => exact Bool.eq_iff_iff.mpr ((direct_grant p factor xs .b t).trans decide_eq_true_iff.symm)

theorem fair_pins_iff (w : Nat) :
    (TwoSlotService w fun os t s => ((machine w factor p).run os t s.method).accepted = true) ↔
      ∃ first, p = .rotating first := by
  rw [← policy_iff p w]
  simp only [TwoSlotService, WithinTwo, outputs, direct_grant]

structure Correct (p : Policy) (factor : Nat) (xs : Nat → Offer w) (ys : Nat → Outputs) : Prop where
  values : ys = publications p factor xs
  reservations : observed ys = Reservation.grants plan (proposals p xs)
  legal : ∀ n, passes (observed ys) n = true
  unchanged : observed ys = proposals p xs ↔ ∀ n, passes (proposals p xs) n = true
  direct : ∀ t, (∃ s : Side, (ys t s.method).accepted = true) ↔
    freeAt xs t = true ∧ ((xs t).a.isSome = true ∨ (xs t).b.isSome = true)

structure Implements (w factor : Nat) (p : Policy) (c : Circuit (Offer w) Outputs) : Prop where
  clocks : ∀ m, let d := if m = Method.m_step then 5 else 2
                Contract_Shared.clock m = ⟨some 0, some d, none, d⟩
  children : ∀ xs, (RowAccumulator.supplier w).hw.obligations (inputs xs) ∧
    (RowPipeline.scaler factor).hw.obligations (fun i => ((router w p).run xs i).2.map Prod.snd)
  progress : ∀ xs, ∃ ys states, (RegisterMachine.binding c).Run xs ys states
  correct : ∀ xs ys states, (RegisterMachine.binding c).Run xs ys states → Correct p factor xs ys
  service : (TwoSlotService w fun os t s => (c.run os t s.method).accepted = true) ↔
    ∃ first, p = .rotating first

/-- One fixed circuit works for all offer streams. Every physical run
exposes the calendar's grants and the atomic source's publications. -/
theorem implements (w factor : Nat) (policy : Policy) :
    Implements w factor policy (machine w factor policy) := by
  refine ⟨?_, ?_, ?_, ?_, fair_pins_iff policy factor w⟩
  · intro m
    cases m <;> rfl
  · intro os
    exact ⟨(RowAccumulator.supplier w).safe _ (free_legal _),
      (RowPipeline.scaler factor).safe _ (free_legal _)⟩
  · intro os
    exact ⟨_, (RegisterMachine.exact_run _ os _).mpr rfl⟩
  · intro os ys states run
    have eq := (RegisterMachine.exact_run _ os ys).mp ⟨states, run⟩
    rw [outputs] at eq
    subst ys
    refine ⟨rfl, ?_, ?_, ?_, ?_⟩
    · rw [grants_visible, grants_eq]
    · rw [grants_visible]
      exact (traffic policy os).1
    · rw [grants_visible]
      exact unchanged policy os
    · intro t
      simpa only [direct_grant, direct_issued] using direct_service policy os t

/-- Every returned policy gives a correct machine. Within the four
policies, keep all solutions to the requested initial priority and
optional two-slot bound on actual grant pins. -/
theorem policies_iff (w : Nat) (withinTwo : Bool) (first : Option Side) :
    p ∈ policies withinTwo first ↔
      Implements w factor p (machine w factor p) ∧
      (∀ s, first = some s → s = p.initial) ∧
      (withinTwo = true →
        TwoSlotService w fun os t s => ((machine w factor p).run os t s.method).accepted = true) := by
  rw [and_iff_right (implements w factor p)]
  simp only [fair_pins_iff]
  cases withinTwo <;> cases first <;> cases p <;>
    simp [policies, Policy.initial, Option.all] <;> grind [Side]

def exampleOffers : Nat → Offer 4
  | 0 => { step := some 3, a := some 10, b := some 7 }
  | 1 => { a := some 4, b := some 7 }
  | 2 => { step := some 2, a := some 4, b := some 5 }
  | 3 | 4 => { a := some 6, b := some 5 }
  | 5 | 6 => { a := some 6 }
  | _ => {}

def examplePins :=
  let ys := (machine 4 7 (.rotating .a)).run exampleOffers
  (List.range 10).map fun t => (ys t .m_step, ys t .m_applyA, ys t .m_applyB)

/-- At ticks 3 and 5 reservations block both direct clients. A
refused offer can retry. The two 35s go to B and then to step. -/
theorem retry :
    let idle : Pins Nat := ⟨false, none, false⟩
    let launch : Pins Nat := ⟨true, none, false⟩
    let result (n : Nat) : Pins Nat := ⟨false, some n, true⟩
    examplePins = [
      (launch, launch, idle),
      (idle, idle, launch),
      (launch, ⟨true, some 70, true⟩, idle),
      (idle, idle, result 49),
      (idle, result 28, launch),
      (result 21, idle, idle),
      (idle, launch, result 35),
      (result 35, idle, idle),
      (idle, result 42, idle),
      (idle, idle, idle)] := by
  obtain ⟨states, run⟩ := (RegisterMachine.exact_run (machine 4 7 (.rotating .a))
    exampleOffers _).mpr rfl
  have eq := ((implements 4 7 (.rotating .a)).correct _ _ states run).values
  simp only [examplePins, eq]
  decide

end Schedcheck.Multicycle.Shared
