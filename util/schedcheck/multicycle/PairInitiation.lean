import PairTiming
import PairNative
import NativeInitiation

/-! Repeat either MkPair operation in a separate owner each time.
The inferred interval applies to every finite prefix and every payload
stream, including immediate operations and delayed publication. -/

open Modular Emit Multicycle.Annotations Multicycle.ProtectedCut
namespace Schedcheck.Multicycle.PairTiming

/-- For any implementation span, the delayed write must precede
the next total. The immediate operation can start every clock. -/
theorem interval {last : Nat} (k : Fin (last+1)) (x : Bool) :
    (family last).minII k x = (if x then k.val else 0) + 1 := by
  cases x with
  | false =>
    change g.minII 0 false = 1
    decide
  | true =>
    let s : Proposal last := (k,fun _ => 0)
    have test := ((family last).pattern s).minII_iff true
    apply Nat.le_antisymm
    · exact (test _).mpr ⟨Nat.succ_pos _,(self_forward s _).mpr (Nat.lt_succ_self _)⟩
    · exact (self_forward s _).mp ((test _).mp (Nat.le_refl _)).2

namespace Repetition
open PairFootprints

def sample (x : Bool) (d n : Nat) : Sample (Fin n) Bool Empty :=
  ⟨fun _ => true, fun _ => x, fun h => ⟨h.val * d,0⟩, fun _ _ z => nomatch z⟩

def inventory (x : Bool) (d n : Nat) : Inventory (sample x d n) :=
  ⟨List.finRange n, List.nodup_finRange n, fun h => iff_of_true rfl (List.mem_finRange h)⟩

variable (τ : Timing) (x : Bool) (d n : Nat) {V : Type} (arg : Fin n → V)

def launches : Launches Bool V :=
  (inventory x d n).ids.map fun h => [launch (sample x d n) arg h]

private theorem gap {a b : Fin n} (lt : a < b) :
    a.val * d + d ≤ b.val * d := by
  rw [← Nat.succ_mul]
  exact Nat.mul_le_mul_right _ lt

include arg in
/-- Once there are two calls the II is necessary as well as sufficient.
This checks the actual generated rows on the whole inventory. -/
theorem rows_iff (pos : 0 < d) (ops : MkPair.Ops V) (E : EqC V) (u : MkPair.St → Nat → V) :
    check (sample x d n) (rows τ) (inventory x d n).ids id (inventory x d n).ids = true ↔
      n ≤ 1 ∨ g.minII τ.choice.1 x ≤ d := by
  have order (a b : Fin n) (ab : Before a b (inventory x d n).ids) : a < b :=
    pairwise_at _ (List.pairwise_lt_finRange n) ab
  have increasing (a b : Fin n) (ab : Before a b (inventory x d n).ids) :
      a.val * d < b.val * d := by
    have := gap d n (order a b ab)
    omega
  have row := g.check_minII_iff (s := τ.choice)
    (describes τ arg ops E u (inventory x d n)) (inventory x d n) x (fun _ _ => rfl) increasing
  refine row.trans ?_
  change (∀ a b : Fin n, Before a b (inventory x d n).ids →
    a.val * d + g.minII τ.choice.1 x ≤ b.val * d) ↔ _
  constructor
  · intro all
    by_cases small : n ≤ 1
    · exact .inl small
    let a : Fin n := ⟨0,by omega⟩
    let b : Fin n := ⟨1,by omega⟩
    have lt : a < b := Nat.zero_lt_one
    have ab : Before a b (inventory x d n).ids :=
      (before_total (by omega : a ≠ b) (List.mem_finRange a) (List.mem_finRange b)).resolve_right
        (fun ba => Nat.lt_asymm lt (order b a ba))
    exact .inr (by simpa [a,b] using all a b ab)
  · intro ok a b ab
    have lt := order a b ab
    have := gap d n lt
    omega

private theorem stamp_eq (h : Fin n) (j : Bool) :
    stamp τ (sample x d n) (h,j) =
      ⟨↑(h.val * d) + ↑(if x && j then τ.choice.1.val else 0),j.toNat⟩ := by
  cases x <;> cases j <;> rfl

private theorem earlier (ok : g.minII τ.choice.1 x ≤ d) {a b : Fin n} (lt : a < b)
    (e : Event (Fin n)) (he : e ∈ events a) (f : Event (Fin n)) (hf : f ∈ events b) :
    (stamp τ (sample x d n) e).cycle < (stamp τ (sample x d n) f).cycle := by
  rw [interval] at ok
  have := gap d n lt
  simp [events] at he hf
  rcases he with rfl | rfl <;> rcases hf with rfl | rfl <;>
    simp [stamp_eq] <;> omega

private theorem trace_eq (ok : g.minII τ.choice.1 x ≤ d) :
    (inventory x d n).trace events (stamp τ (sample x d n)) =
      (inventory x d n).ids.flatMap events := by
  apply List.mergeSort_of_pairwise
  simp only [decide_eq_true_eq,List.pairwise_flatMap]
  refine ⟨?_,(List.pairwise_lt_finRange n).imp fun lt e he f hf =>
    Or.inl (earlier τ x d n ok lt e he f hf)⟩
  intro h _
  have le (a b c e : Int) :
      (⟨a,b⟩ : CutTime) ≤ ⟨c,e⟩ ↔ a < c ∨ (a = c ∧ b ≤ e) := Iff.rfl
  simp [events, stamp_eq, Bool.toNat, le]
  omega

/-- The circuit issues the same calls with the same arguments as the
chronological trace, even after the last launch. -/
theorem issued (ok : g.minII τ.choice.1 x ≤ d) (t : Nat) :
    ((τ.schedule V).groupsAt (launches x d n arg) t).flatten =
      (atClock τ (inventory x d n) t).map (portCall (sample x d n) arg) := by
  have cycle (e : Event (Fin n)) :
      decide ((stamp τ (sample x d n) e).cycle = t) =
        decide ((stamp τ (sample x d n) e).cycle.toNat = t) := by
    rw [Bool.eq_iff_iff,decide_eq_true_eq,decide_eq_true_eq]
    simp only [stamp,Horizon.Offset.atTime]
    omega
  simp only [PhaseSchedule.groupsAt,launches,List.map_map,Function.comp_def,List.flatMap_cons,
    List.flatMap_nil,List.append_nil,PairFootprints.scheduled τ (sample x d n) arg,
    atClock,trace_eq τ x d n ok,List.filter_flatMap,
    List.map_flatMap,cycle]
  rfl

/-- Within one call both sites may share a tick in the emitted order.
The inferred interval keeps sites of different calls on distinct ticks. -/
theorem native (ok : g.minII τ.choice.1 x ≤ d) (t : Nat) :
    Modular.Legal MkPair.X.ann ((τ.schedule V).groupsAt (launches x d n arg) t) := by
  have pairs : ((τ.schedule V).groupsAt (launches x d n arg) t).flatten.Pairwise
      MkPair.X.ann.Group := by
    rw [issued τ x d n arg ok,atClock,trace_eq τ x d n ok,List.pairwise_map,
      List.pairwise_filter,List.pairwise_flatMap]
    constructor
    · intro h _
      simp [events]
      intro _ _
      refine ⟨⟨fun _ => ?_,?_,?_,fun _ _ => rfl⟩,?_,?_⟩ <;>
        simp only [portCall,methodAt,sample] <;> cases x <;> decide
    · apply (List.pairwise_lt_finRange n).imp
      intro a b lt e he f hf left right
      have strict := earlier τ x d n ok lt e he f hf
      rw [of_decide_eq_true left,of_decide_eq_true right] at strict
      exact False.elim (Int.lt_irrefl _ strict)
  exact ⟨fun _ _ sub => (pairs.forall_sublist sub).1,
    fun _ mem _ _ sub => pairs.forall_sublist (sub.trans (List.sublist_flatten_of_mem mem)),
    fun _ en => by contradiction⟩

variable [Inhabited V] [DecidableEq V]

/-- Hardware and serial observations for any payloads and any prefix.
Include enough idle ticks to drain even an intentionally held result. -/
def Verified : Prop :=
  ∀ (ops : MkPair.Ops V) (E : EqC V)
    (lv : MkPair.Leaves V ops.toB) (sub : MkPair.Subs V)
    (u : MkPair.St → Nat → V) (sk : (j : MkPair.I) → (MkPair.implK ops lv sub j).U)
    (init : InferPair.Registers ops lv sub) (log : Event (Fin n) → V),
    let ticks := n * d + τ.choice.2 x + 1
    let hw := Circuit.witness τ ops E lv sub (launches x d n arg) init ticks
    let i := inventory x d n
    let pub := publish τ (sample x d n)
    Publishes τ arg ops E u lv sub sk i id i.ids pub ∧
    (∀ k ≤ ticks, Explains τ ops E lv sub u sk arg i hw id i.ids pub log k) ∧
    Drained τ ops E lv sub u sk arg i hw id i.ids log

theorem bridge (ok : g.minII τ.choice.1 x ≤ d) : Verified τ x d n arg := by
  intro ops E lv sub u sk init log
  let ticks := n * d + τ.choice.2 x + 1
  let owners := launches x d n arg
  let hw := Circuit.witness τ ops E lv sub owners init ticks
  let i := inventory x d n
  let pub := publish τ (sample x d n)
  have legal := ((τ.schedule V).check_exact owners ticks).mpr (fun t _ => native τ x d n arg ok t)
  have matchSites : aligned τ arg i owners ticks = true :=
    List.all_eq_true.mpr fun t _ => decide_eq_true (issued τ x d n arg ok t)
  have pos : 0 < d := Nat.lt_of_lt_of_le ((g.pattern τ.choice).minII_pos x) ok
  have accepted := (rows_iff τ x d n arg pos ops E u).mpr (.inr ok)
  have due : ∀ h, (sample x d n).live h = true → pub h ≤ boundary ticks := by
    intro h _
    left
    change (↑(h.val * d) : Int) + τ.choice.2 x < ↑(n * d + τ.choice.2 x + 1)
    have := Nat.mul_le_mul_right d (Nat.le_of_lt h.isLt)
    omega
  exact ⟨publishes τ arg ops E u lv sub sk i id i.ids pub accepted (fun _ _ => rfl),
    hardware τ ops E lv sub u sk arg i hw id i.ids pub legal matchSites accepted
      (fun _ _ => rfl) log,
    hardware_drained τ ops E lv sub u sk arg i hw id i.ids pub legal matchSites accepted
      (fun _ _ => rfl) due log⟩

/-- Every solution of the timing pass can run at its computed II.
No periodic examples need to be supplied to the pass. -/
theorem inferred {r t s} (found : Found r t s) :
    Verified (timing found) x (g.minII s.1 x) n arg :=
  bridge _ _ _ _ _ (Nat.le_refl _)

open Multicycle.ValueFlow.Composition.Reservation

/-- The optimizer's choice runs on the generated circuit at its
reported period and the reservation arbiter accepts every issue. -/
theorem optimized {R : Type} [DecidableEq R] {ks : List (Fin 3)}
    {spec : Multicycle.Annotations.TimingInference.Requirements Bool}
    {tests : List (Launches Bool Bool)} {inputs : List Bool} {plan : Fin 3 → Plan Bool R}
    {s : Solution} (chosen : g.fastestStream? ks spec tests x inputs plan = some (s,d)) :
    ∃ τ : Timing, τ.choice = s ∧ Verified τ x d n arg ∧ Sustains (plan s.1) [x] d ∧
      ∀ t j, g.StreamII ks spec tests x inputs plan t j → d ≤ j := by
  obtain ⟨_,⟨⟨admits,state,grants⟩,_⟩,least⟩ :=
    g.fastestStream_spec ks spec tests x inputs plan chosen
  let τ := Timing.ofFits (sol := s) admits.2.2
  exact ⟨τ,rfl,bridge τ x d n arg (((g.pattern s).minII_stream x d).mpr state),grants,least⟩

end Repetition
end Schedcheck.Multicycle.PairTiming
