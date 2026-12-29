import InitiationInference

/-! Native legality for repeated calls. Check idle, each individual
payload and each pair of payloads at overlapping distances. A period
is valid precisely when no positive multiple of it is a rejected gap.
This includes arbitrarily many overlaps and arbitrary skipped issues. -/

open Multicycle.SparseSchedule Multicycle.PublicInteractions
open Multicycle.ValueFlow.Composition Multicycle.ValueFlow.Composition.Reservation
namespace Schedcheck.Multicycle

variable {X : Modular.Iface} {M D K A V P : Type} {span : Nat}

/-- Repetitions may be omitted. Each remaining issue has its own
owner and its own choice of argument from the declared alphabet. -/
def PhaseSchedule.LegalGrid (s : PhaseSchedule X M A V span) (x : M)
    (inputs : List A) (d : Nat) : Prop :=
  ∀ xs : List (Nat × A), (∀ a ∈ xs, a.2 ∈ inputs ∧ d ∣ a.1) →
    xs.Pairwise (fun a b => a.1 < b.1) → ∀ t,
      Modular.Legal X.ann (s.groupsAt (xs.map fun a => [⟨x,a.2,a.1⟩]) t)

namespace TimingProgram
section Grid
variable (g : TimingProgram X M D K A V P span)
  [DecidableEq M] [DecidableEq V] (k : P) (x : M) (inputs : List A)

/-- Check an idle cycle and every possible single payload through its idle tail. -/
def isolated : List (Launches M A) :=
  [] :: inputs.map fun a => [[⟨x,a,0⟩]]

private def pairs (gap : Nat) : List (Launches M A) :=
  inputs.flatMap fun a => inputs.map fun b => [[⟨x,a,0⟩],[⟨x,b,gap⟩]]

/-- Distances at which some choice of two arguments is illegal. Only
positive distances shorter than the implementation span can overlap. -/
def nativeGaps : List Nat :=
  (List.range span).filter fun gap => decide (0 < gap) && !g.native (pairs x inputs gap) k

private def calls (s : PhaseSchedule X M A V span) (x : M) (t : Nat) (a : Nat × A) :=
  actual t s.body ⟨x,a.2,a.1⟩

omit [DecidableEq M] [DecidableEq V] in
private theorem window {s : PhaseSchedule X M A V span} {t : Nat} {a : Nat × A}
    {c : X.M × V} (mem : c ∈ calls s x t a) : a.1 ≤ t ∧ t < a.1 + span := by
  obtain ⟨z,hit,_⟩ := List.mem_map.mp mem
  have eq : a.1 + z.phase.val = t := of_decide_eq_true (List.mem_filter.mp hit).2
  have := z.phase.isLt
  omega

omit [DecidableEq M] [DecidableEq V] in
private theorem shift (s : PhaseSchedule X M A V span) {t i : Nat} (le : i ≤ t)
    (gap : Nat) (a : A) :
    calls s x t (i + gap,a) = calls s x (t-i) (gap,a) := by
  have eq (z : TimedSite X.M A V span) :
      decide (i + gap + z.phase.val = t) = decide (gap + z.phase.val = t-i) :=
    decide_eq_decide.mpr (by omega)
  simp only [calls,actual,eq]

private theorem grid_sound (d : Nat) (alone : g.native (isolated x inputs) k = true)
    (apart : ∀ gap ∈ g.nativeGaps k x inputs, ¬ d ∣ gap) :
    (g.schedule k).LegalGrid x inputs d := by
  intro xs allowed order t
  let s := g.schedule k
  have individual := (g.native_iff _ _).mp alone
  have idle := individual [] List.mem_cons_self t
  have single (a : Nat × A) (mem : a ∈ xs) :
      (calls s x t a).Pairwise X.ann.Group := by
    rcases a with ⟨i,v⟩
    by_cases le : i ≤ t
    · have legal := individual [[⟨x,v,0⟩]]
        (List.mem_cons_of_mem _ (List.mem_map.mpr ⟨v,(allowed _ mem).1,rfl⟩)) (t-i)
      change (calls s x t (i + 0,v)).Pairwise X.ann.Group
      rw [shift x s le 0 v]
      exact List.pairwise_of_forall_sublist fun sub =>
        legal.group _ (by simp [PhaseSchedule.groupsAt,calls,s]) _ _ sub
    · have empty : calls s x t (i,v) = [] := List.eq_nil_iff_forall_not_mem.mpr
        fun _ h => le (window x h).1
      rw [empty]
      exact .nil
  have across {a b : Nat × A} (ma : a ∈ xs) (mb : b ∈ xs) (lt : a.1 < b.1) :
      ∀ u ∈ calls s x t a, ∀ v ∈ calls s x t b, X.ann.Follow u v := by
    intro u hu v hv
    obtain ⟨ha,da⟩ := allowed a ma
    obtain ⟨hb,db⟩ := allowed b mb
    obtain ⟨start,stop⟩ := window x hu
    have started := (window x hv).1
    let gap := b.1 - a.1
    have test : g.native (pairs x inputs gap) k = true := by
      apply Decidable.byContradiction
      intro fail
      exact apart gap (List.mem_filter.mpr ⟨List.mem_range.mpr (by omega),
        Bool.and_eq_true_iff.mpr ⟨decide_eq_true (by omega), by simp [fail]⟩⟩) (Nat.dvd_sub db da)
    have checked := (g.native_iff _ _).mp test [[⟨x,a.2,0⟩],[⟨x,b.2,gap⟩]]
      (List.mem_flatMap.mpr ⟨a.2,ha,List.mem_map.mpr ⟨b.2,hb,rfl⟩⟩) (t-a.1)
    have both := ((native_exact _ _).mpr checked).order
    have flat :
        ((g.schedule k).groupsAt [[⟨x,a.2,0⟩],[⟨x,b.2,gap⟩]] (t-a.1)).flatten =
          calls s x t a ++ calls s x t b := by
      have first := shift x s start 0 a.2
      have second := shift x s start gap b.2
      rw [show a.1 + gap = b.1 by omega] at second
      simp only [PhaseSchedule.groupsAt,List.map_cons,List.map_nil,List.flatMap_cons,
        List.flatMap_nil,List.flatten_cons,List.flatten_nil,List.append_nil]
      exact congr (congrArg List.append first.symm) second.symm
    rw [flat] at both
    exact (List.pairwise_append.mp both).2.2 u hu v hv
  have groups :
      (g.schedule k).groupsAt (xs.map fun a => [⟨x,a.2,a.1⟩]) t = xs.map (calls s x t) := by
    simp [PhaseSchedule.groupsAt,calls,Function.comp_def,s]
  rw [groups]
  have localOrder : ∀ l ∈ xs.map (calls s x t), l.Pairwise X.ann.Group := by
    intro l hl
    obtain ⟨a,mem,rfl⟩ := List.mem_map.mp hl
    exact single a mem
  apply (native_exact _ _).mp
  refine ⟨fun _ _ => trivial,List.pairwise_flatten.mpr ⟨?_,?_⟩,localOrder,?_⟩
  · exact fun l hl => (localOrder l hl).imp (fun pair => pair.1)
  · exact List.pairwise_map.mpr (order.imp_of_mem across)
  · rintro _ ⟨m,en,_⟩
    obtain ⟨_,impossible⟩ := idle.always m en
    simp [PhaseSchedule.groupsAt] at impossible

theorem legalGrid_iff (d : Nat) :
    (g.schedule k).LegalGrid x inputs d ↔
      g.native (isolated x inputs) k = true ∧ ∀ gap ∈ g.nativeGaps k x inputs, ¬ d ∣ gap := by
  refine ⟨?_,fun ok => g.grid_sound k x inputs d ok.1 ok.2⟩
  intro legal
  constructor
  · apply (g.native_iff _ _).mpr
    intro xs mem
    rcases List.mem_cons.mp mem with rfl | rest
    · exact legal [] (by simp) .nil
    obtain ⟨a,ha,rfl⟩ := List.mem_map.mp rest
    exact legal [(0,a)] (by simp [ha]) (by simp)
  · intro gap hit dvd
    simp only [nativeGaps,List.mem_filter,Bool.and_eq_true,decide_eq_true_eq,
      Bool.not_eq_true'] at hit
    have test : g.native (pairs x inputs gap) k = true := by
      apply (g.native_iff _ _).mpr
      intro xs mem
      obtain ⟨a,ha,rest⟩ := List.mem_flatMap.mp mem
      obtain ⟨b,hb,rfl⟩ := List.mem_map.mp rest
      exact legal [(0,a),(gap,b)] (by simp [ha,hb,dvd]) (by simp [hit.2.1])
    exact Bool.noConfusion (test.symm.trans hit.2.2)

/-- A separate pair of slots for each forbidden gap makes exactly its
divisors collide. The sum type keeps these tests disjoint from the
physical resources and from each other. -/
private theorem phases {R : Type} (uses : List (Slot R)) (lags : List Nat)
    (nd : lags.Nodup) (d : Nat) :
    (((uses.map (fun s : Slot R => (Sum.inl s.1,s.2))) ++
      lags.flatMap (fun j => [(Sum.inr j,0),(Sum.inr j,j)])).map (Reservation.phase d)).Nodup ↔
    (uses.map (Reservation.phase d)).Nodup ∧ ∀ j ∈ lags, ¬ d ∣ j := by
  simp [List.Nodup,List.map_flatMap,List.pairwise_map,List.pairwise_flatMap,
    List.pairwise_append,Reservation.phase,Nat.dvd_iff_mod_eq_zero]
  intro _
  constructor
  · exact fun ok j mem => Ne.symm (ok.1.1 j mem)
  · intro apart
    refine ⟨⟨fun j mem => Ne.symm (apart j mem),nd.imp ?_⟩,?_⟩
    · intro a b ne
      simp [ne]
    · grind

end Grid

open Multicycle.Annotations Multicycle.Annotations.TimingInference
variable (g : TimingProgram X M D K A V P span) [DecidableEq M] [DecidableEq V]
  {R : Type} [DecidableEq R] [DecidableEq K] (k : P) (candidates : List P)
  (r : Requirements M) (traffic : List (Launches M A)) (x : M) (inputs : List A)
  (plan : P → Plan M R)

private def withGaps (placement : P) : Plan M (R ⊕ Nat) :=
  fun m => ((plan placement m).map fun s => (Sum.inl s.1,s.2)) ++
    (g.nativeGaps placement m inputs).flatMap fun j => [(Sum.inr j,0),(Sum.inr j,j)]

omit [DecidableEq K] in
private theorem withGaps_iff (d : Nat) :
    Sustains (g.withGaps inputs plan k) [x] d ↔
      Sustains (plan k) [x] d ∧ ∀ gap ∈ g.nativeGaps k x inputs, ¬ d ∣ gap := by
  have ok {T : Type} [DecidableEq T] (p : Plan M T) :
      Sustains p [x] d ↔ 0 < d ∧ ((p x).map (Reservation.phase d)).Nodup := by
    have eq : checkPeriod p [x] d = true ↔ Sustains p [x] d := checkPeriod_iff _ _ _
    simp [← eq,checkPeriod]
  have nd : (g.nativeGaps k x inputs).Nodup := List.nodup_range.sublist List.filter_sublist
  rw [ok,ok,withGaps,phases _ _ nd,and_assoc]

/-- Check a particular period independently of optimization. A larger
period can reintroduce a collision even after finding a smaller one. -/
def checkStream (d : Nat) : Bool :=
  decide (g.minII k x ≤ d) && g.native (isolated x inputs) k &&
    checkPeriod (g.withGaps inputs plan k) [x] d

theorem checkStream_iff (s : Solution M P) (d : Nat) :
    g.checkStream s.1 x inputs plan d = true ↔
      (g.pattern s).ForwardStream x d ∧ Sustains (plan s.1) [x] d ∧
        (g.schedule s.1).LegalGrid x inputs d := by
  have eq : checkPeriod (g.withGaps inputs plan s.1) [x] d = true ↔
      Sustains (g.withGaps inputs plan s.1) [x] d := checkPeriod_iff _ _ _
  rw [checkStream,Bool.and_eq_true,Bool.and_eq_true,decide_eq_true_iff,eq,
    withGaps_iff,legalGrid_iff,← g.minII_eq s,← Horizon.Pattern.minII_stream]
  grind

/-- State, resource and native legality for the entire input alphabet,
in addition to all timing requirements and other supplied traffic. -/
def StreamII (s : Solution M P) (d : Nat) : Prop :=
  g.FeasibleII candidates r traffic x plan s d ∧ (g.schedule s.1).LegalGrid x inputs d

private theorem stream_iff (s : Solution M P) (d : Nat) :
    g.FeasibleII candidates r (traffic ++ isolated x inputs) x (g.withGaps inputs plan) s d ↔
      g.StreamII candidates r traffic x inputs plan s d := by
  simp only [StreamII, FeasibleII, Admits, withGaps_iff, legalGrid_iff, native_iff,
    List.forall_mem_append]
  grind

/-- Minimize the period over the supplied placements and every
publication vector. The grid may start late, skip calls or drain. -/
def fastestStream? :=
  g.fastest? candidates r (traffic ++ isolated x inputs) x (g.withGaps inputs plan)

theorem fastestStream_spec {s : Solution M P} {d : Nat}
    (chosen : g.fastestStream? candidates r traffic x inputs plan = some (s,d)) :
    s ∈ g.infer candidates r traffic ∧ g.StreamII candidates r traffic x inputs plan s d ∧
      ∀ t n, g.StreamII candidates r traffic x inputs plan t n → d ≤ n := by
  obtain ⟨mem,ok,least⟩ := g.fastest_spec _ _ _ _ _ chosen
  have valid := (g.stream_iff candidates r traffic x inputs plan s d).mp ok
  have cuts := ((g.infer_iff candidates r _ s.1 s.2).mp mem).2
  exact ⟨(g.infer_iff candidates r traffic s.1 s.2).mpr ⟨valid.1.1,cuts⟩,valid,
    fun t n h => least t n ((g.stream_iff candidates r traffic x inputs plan t n).mpr h)⟩

theorem fastestStream_none :
    g.fastestStream? candidates r traffic x inputs plan = none ↔
      ¬ ∃ s d, g.StreamII candidates r traffic x inputs plan s d := by
  simp only [fastestStream?,fastest_none,stream_iff]

end TimingProgram
end Schedcheck.Multicycle
