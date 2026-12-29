import Horizon

/-! Emit public rows from the finite inventory. A verified interval
check allows the exporter to coalesce equal decisions and discard
the redundant orientation. The signed table is always available. -/

namespace Multicycle.Annotations.Horizon

variable {M D G H E K V : Type}

/-- The unbounded ends are open beyond the last sampled clocks. -/
def Bin.span (L : Nat) : Bin → Span
  | .early => ⟨none, some (-(L : Int) - 1)⟩
  | .late => ⟨some (L + 1 : Nat), none⟩
  | .lag d => .atCycle d

theorem span_iff {L : Nat} {b : Bin} (mem : b ∈ window L) (d : Int) :
    (b.span L).contains d = true ↔ bin L d = b := by
  cases b with
  | early => simp [Bin.span, Span.contains, Option.all, bin]; grind
  | late => simp [Bin.span, Span.contains, Option.all, bin]; grind
  | lag n =>
    obtain ⟨j,hj,rfl⟩ : ∃ j : Nat, j < 2*L+1 ∧ (j:Int)-L = n := by
      simpa [window] using mem
    simp [Bin.span, Span.atCycle, Span.contains, Option.all, bin]
    grind

/-- Unconditional, rank-independent rows with singleton operands. -/
structure Line (M : Type) where
  lhs : M
  rhs : M
  lag : Span
  bans : List Restriction
  deriving DecidableEq, Repr

def Line.row (r : Line M) : Interaction M G where
  lhs := [r.lhs]
  rhs := [r.rhs]
  lag := r.lag
  restrictions := r.bans

/-- Import only the unconditional singleton fragment. Silently dropping
a guard, a rank restriction or an endpoint would change the inverse problem. -/
def Line.read? (r : Interaction M G) : Option (Line M) :=
  match r.lhs, r.rhs, r.phaseLag, r.guard with
  | [x], [y], ⟨none,none⟩, .always => some ⟨x,y,r.lag,r.restrictions⟩
  | _, _, _, _ => none

theorem Line.read_iff (r : Interaction M G) (l : Line M) : Line.read? r = some l ↔ r = l.row := by
  constructor
  · rcases r with ⟨xs,ys,ks,lag,phase,g⟩
    simp only [Line.read?]
    split
    · intro eq
      cases Option.some.inj eq
      rfl
    · simp
  · rintro rfl
    rfl

variable [DecidableEq M] [DecidableEq H]

private theorem line_matches (s : Sample H M G) {h k : H}
    (lh : s.live h = true) (lk : s.live k = true) (ne : h ≠ k) (r : Line M) :
    r.row.matches s h k = true ↔
      s.method h = r.lhs ∧ s.method k = r.rhs ∧
      r.lag.contains (Calendar.lag (s.accept h) (s.accept k)).cycle = true := by
  simp [Line.row,Interaction.matches,lh,lk,ne,Span.any,Span.contains,Option.all,
    CalendarSyntax.Guard.eval,and_assoc]

namespace Pattern
variable (f : Pattern M D) (names : List M) (L : Nat)

/-- One cell per ordered method pair and lag class. -/
def inventory : List (Line M) :=
  names.flatMap fun x => names.flatMap fun y => (window L).map fun d =>
    ⟨x,y,d.span L,(f.mask x y d).spell⟩

theorem selected_inventory (full : ∀ x, x ∈ names) (s : Sample H M G) {h k : H}
    (lh : s.live h = true) (lk : s.live k = true) (ne : h ≠ k) (r : Restriction) :
    r ∈ selected s ((f.inventory names L).map Line.row) h k ↔
      r ∈ (f.mask (s.method h) (s.method k)
        (bin L (Calendar.lag (s.accept h) (s.accept k)).cycle)).spell := by
  rw [selected_iff]
  constructor
  · rintro ⟨_,mem,hit,used⟩
    obtain ⟨line,source,rfl⟩ := List.mem_map.mp mem
    obtain ⟨x,_,rest⟩ := List.mem_flatMap.mp source
    obtain ⟨y,_,rest⟩ := List.mem_flatMap.mp rest
    obtain ⟨d,hd,rfl⟩ := List.mem_map.mp rest
    obtain ⟨left,right,span⟩ := (line_matches s lh lk ne _).mp hit
    rw [left,right,(span_iff hd _).mp span]
    exact used
  · intro used
    let d := (Calendar.lag (s.accept h) (s.accept k)).cycle
    let line : Line M := ⟨s.method h,s.method k,(bin L d).span L,
      (f.mask (s.method h) (s.method k) (bin L d)).spell⟩
    exact ⟨line.row,List.mem_map.mpr ⟨line,List.mem_flatMap.mpr ⟨_,full (s.method h),
      List.mem_flatMap.mpr ⟨_,full (s.method k),List.mem_map.mpr ⟨_,bin_mem L d,rfl⟩⟩⟩,rfl⟩,
      (line_matches s lh lk ne _).mpr ⟨rfl,rfl,(span_iff (bin_mem L d) d).mpr rfl⟩,used⟩

variable {f names L} {m : FootprintModel H M G E K V CutTime} {event : H → D → E}

private theorem lower_inventory (full : ∀ x, x ∈ names) (bound : f.Bounded L)
    (real : f.Describes m event) {h k : H} (lh : m.sample.live h = true)
    (lk : m.sample.live k = true) (ne : h ≠ k) (p : Position) :
    (Mask.lower (selected m.sample ((f.inventory names L).map Line.row) h k)).permits p = true ↔
      m.Supports h k p := by
  rw [← horizon bound real lh lk ne p]
  generalize eq : f.mask _ _ _ = mask
  have selected_eq := f.selected_inventory names L full m.sample lh lk ne
  rw [eq] at selected_eq
  conv => rhs; rw [← Mask.roundtrip mask]
  simp only [Mask.lower_exact, selected_eq]

/-- The raw finite table already decides every position for every
live pair, even if an alternative rendering fails its check. -/
theorem inventory_exact (full : ∀ x, x ∈ names) (bound : f.Bounded L)
    (real : f.Describes m event) {h k : H} (lh : m.sample.live h = true)
    (lk : m.sample.live k = true) (ne : h ≠ k) (p : Position) :
    Forbids m.sample ((f.inventory names L).map Line.row) h k p ↔ ¬ m.Supports h k p := by
  have a := lower_inventory full bound real lh lk ne
  have b := lower_inventory full bound real lk lh ne.symm
  rw [Forbids, ← Bool.not_eq_true, pairMask, Mask.meet_exact, a]
  refine not_congr (and_iff_left_of_imp ?_)
  intro ok
  cases p with
  | joint => exact (b .joint).mpr ((m.supports_joint_symm h k).mp ok)
  | forward => exact (b .reverse).mpr ((m.supports_reverse_iff k h).mpr ok)
  | reverse => exact (b .forward).mpr ((m.supports_reverse_iff h k).mp ok)

end Pattern

/-- A boundary may split a sampled lag from a tail. It must never
split the interior of a tail. -/
def Line.fits (L : Nat) (r : Line M) : Bool :=
  r.lag.lo.all (fun n => decide (-(L:Int) ≤ n ∧ n ≤ (L:Int)+1)) &&
  r.lag.hi.all (fun n => decide (-(L:Int)-1 ≤ n ∧ n ≤ (L:Int)))

def Line.hits (r : Line M) (x y : M) (d : Bin) : Bool :=
  decide (x = r.lhs ∧ y = r.rhs) &&
    match d with
    | .early => r.lag.lo.isNone
    | .lag n => r.lag.contains n
    | .late => r.lag.hi.isNone

private theorem hits_iff (r : Line M) {L : Nat} (ok : r.fits L = true)
    (x y : M) (d : Int) :
    r.hits x y (bin L d) = true ↔ x = r.lhs ∧ y = r.rhs ∧ r.lag.contains d = true := by
  rcases r with ⟨l,r,⟨lo,hi⟩,ks⟩
  cases lo <;> cases hi <;> simp [Line.hits,Line.fits,Span.contains,Option.all,bin] at ok ⊢ <;>
    split <;> simp_all <;> grind

def lookup (rs : List (Line M)) (x y : M) (d : Bin) : List Restriction :=
  rs.flatMap fun r => if r.hits x y d then r.bans else []

private theorem lookup_eq {L : Nat} {rs : List (Line M)} (fit : rs.all (Line.fits L) = true)
    (s : Sample H M G) {h k : H} (lh : s.live h = true) (lk : s.live k = true) (ne : h ≠ k) :
    selected s (rs.map Line.row) h k =
      lookup rs (s.method h) (s.method k) (bin L (Calendar.lag (s.accept h) (s.accept k)).cycle) := by
  simp only [selected,lookup,List.flatMap_def,List.map_map,Function.comp_def]
  apply congrArg List.flatten
  apply List.map_congr_left
  intro r hr
  rw [show r.row.matches s h k = _ from Bool.eq_iff_iff.mpr
    ((line_matches s lh lk ne r).trans (hits_iff r (List.all_eq_true.mp fit r hr) _ _ _).symm)]
  rfl

def inspect (rs : List (Line M)) (x y : M) (d : Bin) : Mask :=
  (Mask.lower (lookup rs x y d)).meet (Mask.lower (lookup rs y x d.flip)).swap

theorem inspect_bin {L : Nat} {rs : List (Line M)} (fit : rs.all (Line.fits L) = true)
    (x y : M) (d : Int) : inspect rs x y (bin L d) = inspect rs x y (.lag d) := by
  have same (a b : M) (n : Int) : lookup rs a b (bin L n) = lookup rs a b (.lag n) := by
    unfold lookup
    simp only [List.flatMap_def]
    apply congrArg List.flatten
    apply List.map_congr_left
    intro r hr
    have hit : r.hits a b (bin L n) = r.hits a b (.lag n) := by
      rw [Bool.eq_iff_iff,hits_iff r (List.all_eq_true.mp fit r hr)]
      simp [Line.hits,and_assoc]
    rw [hit]
  rw [inspect,inspect,flip_bin,Bin.flip,same,same]

namespace Pattern

variable (f : Pattern M D) (names : List M) (L : Nat)

/-- Checking all three bits on the signed window also checks the
orientation of coincident calls and any discarded duplicate rows. -/
def check (rs : List (Line M)) : Bool :=
  rs.all (Line.fits L) && names.all fun x => names.all fun y => (window L).all fun d =>
    decide (inspect rs x y d = f.mask x y d)

theorem check_exact (full : ∀ x, x ∈ names) {rs : List (Line M)}
    (ok : f.check names L rs = true) (s : Sample H M G) {h k : H}
    (lh : s.live h = true) (lk : s.live k = true) (ne : h ≠ k) :
    pairMask s (rs.map Line.row) h k =
      f.mask (s.method h) (s.method k) (bin L (Calendar.lag (s.accept h) (s.accept k)).cycle) := by
  obtain ⟨fit,tests⟩ := Bool.and_eq_true_iff.mp ok
  simp only [List.all_eq_true, decide_eq_true_eq] at tests
  have same := tests _ (full (s.method h)) _ (full (s.method k)) _
    (bin_mem L (Calendar.lag (s.accept h) (s.accept k)).cycle)
  rw [← same, inspect, pairMask, lookup_eq fit s lh lk ne, lookup_eq fit s lk lh ne.symm,
    flip_bin, show -(Calendar.lag (s.accept h) (s.accept k)).cycle =
      (Calendar.lag (s.accept k) (s.accept h)).cycle by simp only [Calendar.lag]; omega]

/-- Only coalesce adjacent cells within a single ordered pair. Keep
empty cells until the end so a gap never disappears. -/
private def coalesce (r : Line M) : List (Line M) → List (Line M)
  | [] => [r]
  | s :: ss =>
    if r.bans = s.bans then {r with lag.hi := s.lag.hi} :: ss else r :: s :: ss

/-- Keep all three bans for a conflict. Elsewhere a global separate
row can carry the joint ban. Reverse the internal order to match the
public reader's spelling of together, conflicts and before, separate. -/
private def spells (apart : Bool) (m : Mask) : List Restriction :=
  let hoist := apart && (m.forward || m.reverse)
  {m with joint := hoist || m.joint}.spell.reverse

/-- Use the reverse method pair for negative lags. If a pair always
requires separate owners, emit that decision once for all clocks. -/
private def intervals (f : Pattern M D) (L : Nat) (x y : M × Nat) : List (Line M) :=
  let separate := (window L).all fun d => !(f.mask x.1 y.1 d).joint
  let positive := (List.range (L+1)).filter fun i => decide (0 < i ∨ x.2 ≤ y.2)
  let bins := (positive.map fun i : Nat => Bin.lag i) ++ [.late]
  let cells := bins.map fun d =>
    (⟨x.1,y.1,d.span L,spells separate (f.mask x.1 y.1 d)⟩ : Line M)
  let groups := cells.foldr coalesce []
  let groups := if separate && decide (x.2 ≤ y.2) then
      groups.take 1 ++ [⟨x.1,y.1,.any,[.separate]⟩] ++ groups.drop 1
    else groups
  groups.filter fun r => !r.bans.isEmpty

def compact : List (Line M) :=
  names.zipIdx.flatMap fun x => names.zipIdx.flatMap (intervals f L x)

/-- The rendering heuristic is outside the soundness argument. -/
def generate : List (Interaction M G) :=
  let rs := f.compact names L
  if f.check names L rs then rs.map Line.row else (f.inventory names L).map Line.row

variable {f names L} {m : FootprintModel H M G E K V CutTime} {event : H → D → E}

theorem generate_exact (full : ∀ x, x ∈ names) (bound : f.Bounded L)
    (real : f.Describes m event) {h k : H} (lh : m.sample.live h = true)
    (lk : m.sample.live k = true) (ne : h ≠ k) (p : Position) :
    Forbids m.sample (f.generate names L) h k p ↔ ¬ m.Supports h k p := by
  unfold generate
  dsimp only
  split
  next ok =>
    rw [Forbids, f.check_exact names L full ok m.sample lh lk ne, ← Bool.not_eq_true,
      horizon bound real lh lk ne p]
  next => exact inventory_exact full bound real lh lk ne p

/-- A direct query at the actual signed lag agrees with the generated
table, even if the lag is outside its finite window. -/
theorem generate_test (full : ∀ x, x ∈ names) (bound : f.Bounded L)
    (real : f.Describes m event) {a b : H}
    (la : m.sample.live a = true) (lb : m.sample.live b = true) (ne : a ≠ b) (p : Position) :
    Forbids m.sample (f.generate names L) a b p ↔
      ¬ f.test (m.sample.method a) (m.sample.method b)
        (.lag (Calendar.lag (m.sample.accept a) (m.sample.accept b)).cycle) p = true := by
  let d := (Calendar.lag (m.sample.accept a) (m.sample.accept b)).cycle
  have larger : f.Bounded (max L d.natAbs) := fun x =>
    ⟨Nat.le_trans (bound x).1 (Nat.le_max_left _ _),
      fun i hi => Nat.le_trans ((bound x).2 i hi) (Nat.le_max_left _ _)⟩
  have eq : bin (max L d.natAbs) d = .lag d := by
    unfold bin
    split
    · omega
    split
    · omega
    rfl
  rw [generate_exact full bound real la lb ne p,
    ← horizon larger real la lb ne p,eq,mask_permits]

theorem generate_cover (full : ∀ x, x ∈ names) (bound : f.Bounded L)
    (real : f.Describes m event) :
    m.DirectRowsCoverFootprints (f.generate names L) :=
  fun _ _ lh lk ne p => (generate_exact full bound real lh lk ne p).mpr

end Pattern

/-- Render a single compact row in the public .sched vocabulary.
A reverse-only order swaps the methods and negates the interval.
The grammar has no left-unbounded span other than @*. -/
def Line.render? (name : M → String) (r : Line M) : Option String := do
  let mask := Mask.lower r.bans
  let reverse := !mask.forward && mask.reverse
  let lo := if reverse then r.lag.hi.map Int.neg else r.lag.lo
  let hi := if reverse then r.lag.lo.map Int.neg else r.lag.hi
  let lag ← match lo, hi with
    | none, none => some " @*"
    | none, some _ => none
    | some i, none => some s!" @{i}..*"
    | some i, some j =>
      if i ≠ j then some s!" @{i}..{j}" else some (if i = 0 then "" else s!" @{i}")
  let (x,y) := if reverse then (r.rhs,r.lhs) else (r.lhs,r.rhs)
  let op ← match mask with
    | ⟨true,true,true⟩ => none
    | ⟨false,true,true⟩ => some "separate"
    | ⟨true,false,false⟩ => some "together"
    | ⟨false,false,false⟩ => some "conflicts"
    | _ => some "before"
  let sep := if op = "before" && !mask.joint then ", separate" else ""
  return s!"{name x} {op} {name y}{sep}{lag}"

/-- Display only a checked compact table. Names must be valid public
identifiers. The proof of row equality uses the typed rows directly. -/
def Pattern.render? (f : Pattern M D) (names : List M) (L : Nat) (name : M → String) :
    Option String := do
  let rs := f.compact names L
  guard (f.check names L rs)
  return String.intercalate "\n" (← rs.mapM (Line.render? name))

end Multicycle.Annotations.Horizon
#audit_multicycle
