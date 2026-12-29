import TimingInference
import PeriodicInitiation
import CallInventory

/-! Infer steady-state spacing from the same sites that generate the
schedule and the rows. Each call has its own owner, and calls of the
method publish in acceptance order. -/

open Multicycle.Annotations Multicycle.ProtectedCut
open Multicycle.Annotations.TimingInference
namespace Schedcheck.Multicycle

namespace TimingProgram
open Multicycle.ValueFlow.Composition.Reservation
variable {X : Modular.Iface} {M D K A V P : Type} {span : Nat}
  (g : TimingProgram X M D K A V P span)

/-- The binding specifies each child's capacity-one reservations
relative to its issue. Derive their absolute offsets in the parent
from the selected placement, without a second table of clocks. -/
def reservations {R : Type} (bind : X.M → List (Slot R)) (k : P) : Plan M R :=
  fun x => (g.sites x).flatMap fun a =>
    (bind (g.child x a)).map fun slot => (slot.1,(g.clock k x a).val + slot.2)

theorem reservations_iff {R : Type} (bind : X.M → List (Slot R)) (k : P)
    (x : M) (r : R) (t : Nat) :
    (r,t) ∈ g.reservations bind k x ↔ ∃ a ∈ g.sites x, ∃ d,
      (r,d) ∈ bind (g.child x a) ∧ (g.clock k x a).val + d = t := by
  simp [reservations]
  grind

variable [DecidableEq K]

/-- Only the placement is needed. The common publication offset of
successive calls cancels, even if the solution has additional slack. -/
def minII (k : P) (x : M) : Nat := (g.pattern (k, fun _ => 0)).minII x

theorem minII_eq (s : Solution M P) (x : M) :
    (g.pattern s).minII x = g.minII s.1 x := rfl

variable [DecidableEq M]

/-- The II bound is both necessary and sufficient for the actual row
check on a strictly increasing stream of this method. Gaps may vary. -/
theorem check_minII_iff {H G E T W : Type} [DecidableEq H] {s : Solution M P}
    {m : FootprintModel H M G E T W CutTime} {event : H → D → E}
    (real : (g.pattern s).Describes m event) (i : Inventory m.sample) (x : M)
    (same : ∀ h, m.sample.live h = true → m.sample.method h = x)
    (increasing : ∀ a b, Before a b i.ids →
      (m.sample.accept a).cycle < (m.sample.accept b).cycle) :
    check m.sample (g.rows s) i.ids id i.ids = true ↔
      ∀ a b, Before a b i.ids →
        (m.sample.accept a).cycle + g.minII s.1 x ≤ (m.sample.accept b).cycle := by
  refine ((g.pattern s).check_minII_iff x g.full (Horizon.Pattern.bounded_depth g.full)
    real i.unique (fun h => (i.full h).mp) same (fun a b _ _ => increasing a b)).trans ?_
  constructor
  · intro ok a b ab
    obtain ⟨ha,hb⟩ := Multicycle.PrincipalSource.pair_members ab
    exact ok a b ((i.full a).mpr ha) ((i.full b).mpr hb) ab
  · exact fun ok a b _ _ => ok a b

variable [DecidableEq V] (candidates : List P) (r : Requirements M)
  (traffic : List (Launches M A)) (x : M) {R : Type} [DecidableEq R] (plan : P → Plan M R)

/-- Native legality is checked on the requested traffic. The state
and reservation guarantees cover the entire periodic stream. -/
def FeasibleII (s : Solution M P) (d : Nat) : Prop :=
  g.Admits candidates r traffic s ∧ (g.pattern s).ForwardStream x d ∧
    Sustains (plan s.1) [x] d

/-- One least period per surviving placement, with its earliest
publication vector. The plan can vary with the placement. -/
def intervals : List (Solution M P × Nat) :=
  (g.infer candidates r traffic).filterMap fun s =>
    ((g.pattern s).minIIWith? x (plan s.1)).map (s, ·)

private theorem mem_intervals (s : Solution M P) (d : Nat) :
    (s,d) ∈ g.intervals candidates r traffic x plan ↔
      s ∈ g.infer candidates r traffic ∧ (g.pattern s).minIIWith? x (plan s.1) = some d := by
  simp [intervals,List.mem_filterMap,Option.map_eq_some_iff]

/-- Every feasible solution, even one with arbitrarily late cuts,
is represented by a candidate at least as fast at the same placement. -/
theorem intervals_complete {k : P} {p : M → Nat} {d : Nat}
    (ok : g.FeasibleII candidates r traffic x plan (k,p) d) :
    ∃ q n, ((k,q),n) ∈ g.intervals candidates r traffic x plan ∧ n ≤ d := by
  obtain ⟨admits,state,resource⟩ := ok
  obtain ⟨q,mem,_⟩ := g.representative candidates r traffic admits
  let f := g.pattern (k,q)
  have spaced : f.ForwardStream x d :=
    (f.minII_stream x d).mp (((g.pattern (k,p)).minII_stream x d).mpr state)
  cases h : f.minIIWith? x (plan k) with
  | none =>
    have unique : (plan k x).Nodup := by simpa using resource.nodup (plan k) [x]
    exact False.elim (((f.minIIWith_none x _).mp h) unique)
  | some n =>
    exact ⟨q,n,(g.mem_intervals candidates r traffic x plan _ _).mpr ⟨mem,h⟩,
      ((f.minIIWith_iff x _ _).mp h).2 d spaced resource⟩

/-- Optimize the requested method's interval. Keep the caller's
candidate order for ties. Use `fun _ _ => ([] : List (Slot Unit))`
when the only constraints are on shared state. -/
def fastest? : Option (Solution M P × Nat) :=
  let choices := g.intervals candidates r traffic x plan
  (choices.map Prod.snd).min?.bind fun d => choices.find? fun entry => entry.2 == d

theorem fastest_spec {s : Solution M P} {d : Nat}
    (chosen : g.fastest? candidates r traffic x plan = some (s,d)) :
    s ∈ g.infer candidates r traffic ∧ g.FeasibleII candidates r traffic x plan s d ∧
      ∀ t n, g.FeasibleII candidates r traffic x plan t n → d ≤ n := by
  obtain ⟨best,least,pick⟩ := Option.bind_eq_some_iff.mp chosen
  have matchPeriod := List.find?_some pick
  have eq : d = best := beq_iff_eq.mp matchPeriod
  subst best
  obtain ⟨mem,hit⟩ := (g.mem_intervals candidates r traffic x plan s d).mp
    (List.mem_of_find?_eq_some pick)
  refine ⟨mem,⟨((g.infer_iff candidates r traffic s.1 s.2).mp mem).1,
    (((g.pattern s).minIIWith_iff x _ d).mp hit).1⟩,?_⟩
  rintro ⟨k,p⟩ n ok
  obtain ⟨q,j,inList,le⟩ := g.intervals_complete candidates r traffic x plan ok
  exact Nat.le_trans ((List.min?_eq_some_iff.mp least).2 j
    (List.mem_map.mpr ⟨_,inList,rfl⟩)) le

theorem fastest_none :
    g.fastest? candidates r traffic x plan = none ↔
      ¬ ∃ s d, g.FeasibleII candidates r traffic x plan s d := by
  constructor
  · rintro none ⟨⟨k,p⟩,d,ok⟩
    obtain ⟨q,j,mem,_⟩ := g.intervals_complete candidates r traffic x plan ok
    let choices := g.intervals candidates r traffic x plan
    unfold fastest? at none
    cases h : (choices.map Prod.snd).min? with
    | none =>
      have empty := List.min?_eq_none_iff.mp h
      have inList : j ∈ choices.map Prod.snd := List.mem_map.mpr ⟨_,mem,rfl⟩
      simp [empty] at inList
    | some n =>
      obtain ⟨entry,inList,eq⟩ := List.mem_map.mp (List.min?_mem h)
      change ((choices.map Prod.snd).min?.bind _) = Option.none at none
      rw [h, Option.bind_some] at none
      exact List.find?_eq_none.mp none entry inList (beq_iff_eq.mpr eq)
  · intro impossible
    cases h : g.fastest? candidates r traffic x plan with
    | none => rfl
    | some entry => exact False.elim (impossible ⟨entry.1,entry.2,
        (g.fastest_spec candidates r traffic x plan h).2.1⟩)

end TimingProgram
end Schedcheck.Multicycle
