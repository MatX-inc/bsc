import PublicationSolver
import Drained

/-! A finite timing pass over operation bodies built from emitted child
methods. The client supplies grouping, argument wiring, legal placement
candidates and the clocks it wants to observe. The same site list feeds
both the native phase checker and the footprint row generator. -/

open Multicycle.Annotations Multicycle.SparseSchedule
open Multicycle.Annotations.TimingInference

namespace Schedcheck.Multicycle

/-- A common publication phase after every site. A client with an
observable within-cycle handoff may override it. -/
def endPhase {M D : Type} (names : List M) (sites : M → List D) (phase : M → D → Int) : Int :=
  (names.flatMap fun x => (sites x).map (phase x)).foldr max 0 + 1

theorem before_endPhase {M D : Type} {names : List M} (full : ∀ x, x ∈ names)
    (sites : M → List D) (phase : M → D → Int) (x : M) (i : D) (hi : i ∈ sites x) :
    phase x i < endPhase names sites phase := by
  have bound (xs : List Int) (mem : phase x i ∈ xs) : phase x i ≤ xs.foldr max 0 := by
    induction xs with
    | nil => contradiction
    | cons a xs ih =>
      rw [List.foldr_cons]
      rcases List.mem_cons.mp mem with eq | h
      · omega
      have := ih h
      omega
  have le := bound (names.flatMap fun a => (sites a).map (phase a))
    (List.mem_flatMap.mpr ⟨x,full x,List.mem_map_of_mem hi⟩)
  unfold endPhase
  omega

/-- P encodes the free site clocks. For example P can be a single
Fin span or an assignment to several independent clock variables. -/
structure TimingProgram (X : Modular.Iface) (M D K A V P : Type) (span : Nat) where
  names : List M
  full : ∀ x, x ∈ names
  methods : List X.M
  mandatory : ∀ m, X.ann.alwaysEn m = true → m ∈ methods
  sites : M → List D
  child : M → D → X.M
  argument : M → D → A → V
  access : X.M → Horizon.Access K
  clock : P → M → D → Fin span
  phase : M → D → Int
  publishPhase : M → Int := fun _ => endPhase names sites phase
  allows : M → D → M → D → Bool := fun _ _ _ _ => true

namespace TimingProgram
variable {X : Modular.Iface} {M D K A V P : Type} {span : Nat}
  (g : TimingProgram X M D K A V P span)

def schedule (k : P) : PhaseSchedule X M A V span where
  body x := (g.sites x).map fun i => ⟨g.clock k x i,(g.child x i,g.argument x i)⟩
  methods := g.methods
  mandatory := g.mandatory
  keys := g.names.flatMap fun x => (List.finRange span).map (x,·)
  full := by
    rintro ⟨x,i⟩
    exact List.mem_flatMap.mpr ⟨x,g.full x,List.mem_map.mpr ⟨i,List.mem_finRange i,rfl⟩⟩

variable [DecidableEq K]

def placement (k : P) : Placement M D where
  names := g.names
  full := g.full
  sites := g.sites
  time x i := ⟨(g.clock k x i).val,g.phase x i⟩
  phase := g.publishPhase
  interferes x i y j := (g.access (g.child x i)).conflicts (g.access (g.child y j))
  allows := g.allows

/-- The footprint clock and the issued child call come from the same
site, including argument selection and order within a clock. -/
theorem actual_eq (k : P) (x : M) (v : A) (base t : Nat) :
    actual t (g.schedule k).body ⟨x,v,base⟩ =
      ((g.sites x).filter fun i => decide (base + ((g.placement k).time x i).cycle = t)).map
        fun i => (g.child x i,g.argument x i v) := by
  simp [actual,schedule,placement,List.filter_map,Function.comp_def,callAt]
  rfl

/-- A solution carries the placement and the publication offset of
each operation. Only the former drives the native calls. -/
abbrev Solution (M P : Type) := P × (M → Nat)

def pattern (s : Solution M P) := (g.placement s.1).pattern s.2

variable [DecidableEq M] [DecidableEq V] (candidates : List P) (r : Requirements M)
  (traffic : List (Launches M A))

def native (k : P) : Bool :=
  let rs := (g.schedule k).rows
  traffic.all (checkDrained rs)

omit [DecidableEq K] in
theorem native_iff (k : P) : g.native traffic k = true ↔
    ∀ xs ∈ traffic, ∀ t, Modular.Legal X.ann ((g.schedule k).groupsAt xs t) := by
  simp only [native,List.all_eq_true,PhaseSchedule.drained_exact]

def Admits (s : Solution M P) : Prop :=
  s.1 ∈ candidates ∧
  (∀ xs ∈ traffic, ∀ t, Modular.Legal X.ann ((g.schedule s.1).groupsAt xs t)) ∧
  (g.placement s.1).Fits r s.2

/-- Diagnostic mode retains publication slack up to the specified
limit. This limit does not affect inference or feasibility. -/
def alternatives (limit : Nat) : List (Solution M P) :=
  (candidates.filter (g.native traffic)).flatMap fun k =>
    ((g.placement k).solutions r limit).map (k,·)

/-- Default mode returns one least publication vector per feasible
placement, in caller preference order. No arbitrary tradeoff between
different placements is implicit in this minimization. -/
def infer : List (Solution M P) :=
  (candidates.filter (g.native traffic)).filterMap fun k =>
    ((g.placement k).earliest r).map (k,·)

theorem alternatives_iff (limit : Nat) (k : P) (p : M → Nat) :
    (k,p) ∈ g.alternatives candidates r traffic limit ↔
      g.Admits candidates r traffic (k,p) ∧ ∀ x, p x ≤ limit := by
  simp [alternatives,Admits,native_iff,Placement.solutions_iff,and_assoc]
  constructor
  · rintro ⟨_,mem,allowed,_,fits,cap,eq,rfl⟩
    cases eq; exact ⟨mem,allowed,fits,cap⟩
  · rintro ⟨mem,allowed,fits,cap⟩
    exact ⟨k,mem,allowed,p,fits,cap,rfl,rfl⟩

theorem infer_iff (k : P) (p : M → Nat) :
    (k,p) ∈ g.infer candidates r traffic ↔
      g.Admits candidates r traffic (k,p) ∧
      ∀ q, (g.placement k).Fits r q → ∀ x, p x ≤ q x := by
  simp [infer,Admits,List.mem_filterMap,Option.map_eq_some_iff,native_iff,
    Placement.earliest_iff,and_assoc]
  exact ⟨fun ⟨_,mem,allowed,_,fits,least,rfl,rfl⟩ => ⟨mem,allowed,fits,least⟩,
    fun ⟨mem,allowed,fits,least⟩ => ⟨k,mem,allowed,p,fits,least,rfl,rfl⟩⟩

theorem representative {k : P} {p : M → Nat} (ok : g.Admits candidates r traffic (k,p)) :
    ∃ q, (k,q) ∈ g.infer candidates r traffic ∧ ∀ x, q x ≤ p x := by
  obtain ⟨mem,native,fits⟩ := ok
  have valid : ((g.placement k).earliest r).isSome = true := by
    rw [Option.isSome_iff_ne_none,Ne,Placement.impossible_iff]
    exact not_not_intro ⟨p,fits⟩
  obtain ⟨q,eq⟩ := Option.isSome_iff_exists.mp valid
  obtain ⟨good,least⟩ := ((g.placement k).earliest_iff r q).mp eq
  exact ⟨q,(g.infer_iff candidates r traffic k q).mpr ⟨⟨mem,native,good⟩,least⟩,least _ fits⟩

/-- Projecting away the publication choices loses no feasible
placement. The canonical solution witnesses the existential. -/
theorem placement_iff (k : P) :
    k ∈ (g.infer candidates r traffic).map Prod.fst ↔
      ∃ p, g.Admits candidates r traffic (k,p) := by
  constructor
  · intro mem
    obtain ⟨⟨a,p⟩,hit,eq⟩ := List.mem_map.mp mem
    change a = k at eq
    subst a
    exact ⟨p,((g.infer_iff candidates r traffic k p).mp hit).1⟩
  · rintro ⟨p,ok⟩
    obtain ⟨q,hit,_⟩ := g.representative candidates r traffic ok
    exact List.mem_map.mpr ⟨(k,q),hit,rfl⟩

theorem feasible_iff :
    g.infer candidates r traffic ≠ [] ↔ ∃ s, g.Admits candidates r traffic s := by
  have nonempty (xs : List (Solution M P)) : xs ≠ [] ↔ ∃ x, x ∈ xs := by cases xs <;> simp
  rw [nonempty]
  constructor
  · rintro ⟨⟨k,p⟩,ok⟩
    exact ⟨_,((g.infer_iff candidates r traffic k p).mp ok).1⟩
  · rintro ⟨⟨k,p⟩,ok⟩
    obtain ⟨q,mem,_⟩ := g.representative candidates r traffic ok
    exact ⟨(k,q),mem⟩

open Multicycle.ClockSearch

/-- Inspect a physical clock across all feasible placements. -/
def forcedPlacement? (get : P → Nat) : Option Nat :=
  forced? (fun s => get s.1) (g.infer candidates r traffic)

theorem forcedPlacement_iff (get : P → Nat) (n : Nat) :
    g.forcedPlacement? candidates r traffic get = some n ↔
      (∃ s, g.Admits candidates r traffic s) ∧
      ∀ s, g.Admits candidates r traffic s → get s.1 = n := by
  rw [forcedPlacement?,forced_iff,feasible_iff]
  apply and_congr_right
  intro _
  constructor
  · rintro same ⟨k,p⟩ ok
    obtain ⟨q,mem,_⟩ := g.representative candidates r traffic ok
    exact same (k,q) mem
  · rintro same ⟨k,p⟩ mem
    exact same _ ((g.infer_iff candidates r traffic k p).mp mem).1

/-- Agreement of all the least solutions is insufficient. Try once
more with a later release to detect slack, even without a deadline. -/
def forcedPublication? (x : M) : Option Nat :=
  (forced? (fun s => s.2 x) (g.infer candidates r traffic)).bind fun n =>
    if (g.infer candidates (r.atLeast x (n+1)) traffic).isEmpty then some n else none

theorem forcedPublication_iff (x : M) (n : Nat) :
    g.forcedPublication? candidates r traffic x = some n ↔
      (∃ s, g.Admits candidates r traffic s) ∧
      ∀ s, g.Admits candidates r traffic s → s.2 x = n := by
  have later : g.infer candidates (r.atLeast x (n+1)) traffic = [] ↔
      ∀ s, g.Admits candidates r traffic s → s.2 x ≤ n := by
    have empty (xs : List (Solution M P)) : xs = [] ↔ ¬ xs ≠ [] := Classical.not_not.symm
    rw [empty,feasible_iff]
    simp only [Admits,Placement.atLeast_iff,not_exists]
    constructor
    · exact fun no s h => Nat.le_of_not_gt fun lt => no s ⟨h.1,h.2.1,h.2.2,lt⟩
    · exact fun hi s h => Nat.not_lt_of_ge (hi s ⟨h.1,h.2.1,h.2.2.1⟩) h.2.2.2
  rw [forcedPublication?,Option.bind_eq_some_iff]
  constructor
  · rintro ⟨m,same,eq⟩
    split at eq
    next empty =>
      cases Option.some.inj eq
      obtain ⟨yes,all⟩ := (forced_iff _ _ _).mp same
      have hi := later.mp (List.isEmpty_iff.mp empty)
      refine ⟨(g.feasible_iff candidates r traffic).mp yes,?_⟩
      rintro ⟨k,p⟩ ok
      obtain ⟨q,mem,le⟩ := g.representative candidates r traffic ok
      exact Nat.le_antisymm (hi _ ok) ((all _ mem) ▸ le x)
    next => contradiction
  · rintro ⟨yes,all⟩
    refine ⟨n,(forced_iff _ _ _).mpr ⟨(g.feasible_iff candidates r traffic).mpr yes,?_⟩,?_⟩
    · rintro ⟨k,p⟩ mem
      exact all _ ((g.infer_iff candidates r traffic k p).mp mem).1
    · rw [later.mpr (fun a ok => Nat.le_of_eq (all a ok))]
      rfl

omit [DecidableEq V] in
/-- Absolute publication is unidentifiable from an unpinned row table.
The physical issue schedule is unchanged at every clock. -/
theorem delay {k : P} {p : M → Nat} (ok : g.Admits candidates r traffic (k,p))
    (free : ∀ x, (r.publish x).hi = none) (n : Nat) :
    g.Admits candidates r traffic (k,fun x => p x + n) :=
  ⟨ok.1,ok.2.1,(g.placement k).delay_fits r ok.2.2 free n⟩

theorem unpinned (free : ∀ x, (r.publish x).hi = none) (x : M) :
    g.forcedPublication? candidates r traffic x = none := by
  cases eq : g.forcedPublication? candidates r traffic x with
  | none => rfl
  | some n =>
    obtain ⟨⟨⟨k,p⟩,ok⟩,fixed⟩ := (g.forcedPublication_iff candidates r traffic x n).mp eq
    have first : p x = n := fixed _ ok
    have later : p x + 1 = n := fixed _ (g.delay candidates r traffic ok free 1)
    omega

/-- Break placement ties by the input priority only after feasibility. -/
def select := (g.infer candidates r traffic).head?

theorem selected {s : Solution M P} (h : g.select candidates r traffic = some s) :
    g.Admits candidates r traffic s ∧
    ∀ q, (g.placement s.1).Fits r q → ∀ x, s.2 x ≤ q x := by
  obtain ⟨tail,eq⟩ := List.head?_eq_some_iff.mp h
  exact (g.infer_iff candidates r traffic s.1 s.2).mp (eq.symm ▸ List.mem_cons_self)

def rows {G : Type} (s : Solution M P) : List (Interaction M G) :=
  let f := g.pattern s
  f.generate g.names (f.depth g.names)

omit [DecidableEq V] in
/-- Solving for clocks never substitutes the requested rows for the
output. The inferred pattern generates its own complete table. -/
theorem coverage {H G E T W : Type} [DecidableEq H] {s : Solution M P}
    {m : FootprintModel H M G E T W CutTime} {event : H → D → E}
    (real : (g.pattern s).Describes m event) : m.RowsCoverFootprints (g.rows s) :=
  (Horizon.Pattern.generate_cover g.full (Horizon.Pattern.bounded_depth g.full) real).toRowsCover

omit [DecidableEq V] in
/-- A sparse query on a particular lag has exactly the same meaning as
the generated rows, even when the queried lag lies outside their window. -/
theorem test_rows {H G E T W : Type} [DecidableEq H] {s : Solution M P}
    {m : FootprintModel H M G E T W CutTime} {event : H → D → E}
    (real : (g.pattern s).Describes m event) {a b : H}
    (la : m.sample.live a = true) (lb : m.sample.live b = true) (ne : a ≠ b) (p : Position) :
    Forbids m.sample (g.rows s) a b p ↔
      ¬ (g.pattern s).test (m.sample.method a) (m.sample.method b)
        (.lag (Multicycle.Calendar.lag (m.sample.accept a) (m.sample.accept b)).cycle) p = true := by
  let d := (Multicycle.Calendar.lag (m.sample.accept a) (m.sample.accept b)).cycle
  let L := (g.pattern s).depth g.names
  have bound : (g.pattern s).Bounded L := Horizon.Pattern.bounded_depth g.full
  have larger : (g.pattern s).Bounded (max L d.natAbs) := fun x =>
    ⟨Nat.le_trans (bound x).1 (Nat.le_max_left _ _),
      fun i hi => Nat.le_trans ((bound x).2 i hi) (Nat.le_max_left _ _)⟩
  have eq : Horizon.bin (max L d.natAbs) d = .lag d := by
    unfold Horizon.bin
    split
    · omega
    split
    · omega
    rfl
  rw [rows,Horizon.Pattern.generate_exact g.full bound real la lb ne p,
    ← Horizon.Pattern.horizon larger real la lb ne p,eq,Horizon.Pattern.mask_permits]

end TimingProgram
end Schedcheck.Multicycle
