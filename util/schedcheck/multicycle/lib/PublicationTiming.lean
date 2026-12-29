import ClockSearch
import PublicationHorizon

/-! Infer publication clocks for a fixed placement. Primitive sites and
publication phases are known. Only the publication cycles vary. The
obligations include deadlines, individual decisions, and optionally
an entire table of decisions expressed as public rows. -/

namespace Multicycle.Annotations.TimingInference
open ClockSearch Horizon

/-- An observation fixes one bit of one mask. Negative lags use the
same convention as the row checker. -/
structure Request (M : Type) where
  lhs : M
  rhs : M
  lag : Int
  position : Position
  allow : Bool
  deriving Repr

structure Requirements (M : Type) where
  publish : M → Window := fun _ => {}
  requests : List (Request M) := []
  exactRows : Option (List (Line M)) := none

/-- Ask whether x can publish at or after a later cycle, preserving
the other requirements and any upper bound on x. -/
def Requirements.atLeast {M : Type} [DecidableEq M] (r : Requirements M) (x : M) (n : Nat) :=
  { r with publish := fun y =>
      if y = x then { r.publish y with lo := max n (r.publish y).lo } else r.publish y }

/-- The site list gives program order. Phases distinguish sites in
the same cycle. The publication clock has no default in this input. -/
structure Placement (M D : Type) where
  names : List M
  full : ∀ x, x ∈ names
  sites : M → List D
  time : M → D → Offset
  phase : M → Int
  interferes : M → D → M → D → Bool
  allows : M → D → M → D → Bool := fun _ _ _ _ => true

variable {M D : Type}
namespace Placement

variable (f : Placement M D) (r : Requirements M)

def pattern (p : M → Nat) : Pattern M D where
  sites := f.sites
  time := f.time
  publish x := ⟨p x,f.phase x⟩
  interferes := f.interferes
  allows := f.allows

def Ordered : Prop := ∀ x, (f.sites x).Pairwise fun i j =>
  f.interferes x i x j = true → ¬ (f.time x j).atTime 0 ≤ (f.time x i).atTime 0

def ordered : Bool := f.names.all fun x => decide ((f.sites x).Pairwise fun i j =>
  f.interferes x i x j = true → ¬ (f.time x j).atTime 0 ≤ (f.time x i).atTime 0)

theorem ordered_iff : f.ordered = true ↔ f.Ordered := by
  simp [ordered,Ordered,f.full]

/-- An event after the requested phase forces a carry into the next
clock. Include the contract's lower bound, e.g. result availability. -/
def bounds (x : M) : Window :=
  let lower := (f.sites x).foldr (fun i n =>
    let t := f.time x i
    max (t.cycle + if f.phase x < t.phase then 1 else 0) n) (r.publish x).lo
  ⟨lower,(r.publish x).hi⟩

theorem bounds_iff (p : M → Nat) (x : M) :
    (f.bounds r x).Contains (p x) ↔
    (r.publish x).Contains (p x) ∧
      ∀ i ∈ f.sites x, (f.time x i).atTime 0 ≤ ((f.pattern p).publish x).atTime 0 := by
  have one (i : D) :
      (f.time x i).cycle + (if f.phase x < (f.time x i).phase then 1 else 0) ≤ p x ↔
        (f.time x i).atTime 0 ≤ ((f.pattern p).publish x).atTime 0 := by
    change _ ↔ (0 + (f.time x i).cycle < (0:Int) + p x ∨
      (0 + (f.time x i).cycle = (0:Int) + p x ∧ (f.time x i).phase ≤ f.phase x))
    split <;> omega
  unfold Window.Contains bounds
  induction f.sites x with
  | nil => simp
  | cons i is ih =>
    simp only [List.foldr_cons,Nat.max_le,List.forall_mem_cons,one]
    grind

/-- The exact matcher needs one clock beyond the events and finite
row endpoints. No deadline for the unknown publications is needed. -/
def horizon (rows : List (Line M)) : Nat :=
  max ((f.pattern (fun _ => 0)).depth f.names) (endpoints rows) + 1

def answers (p : M → Nat) (req : Request M) : Bool :=
  (f.pattern p).test req.lhs req.rhs (.lag req.lag) req.position == req.allow

variable [DecidableEq M]

def Fits (p : M → Nat) : Prop :=
  f.Ordered ∧ (∀ x, (f.bounds r x).Contains (p x)) ∧
  (∀ t ∈ r.requests, f.answers p t = true) ∧
  ∀ rows, r.exactRows = some rows → (f.pattern p).check f.names (f.horizon rows) rows = true

theorem atLeast_iff (x : M) (n : Nat) (p : M → Nat) :
    f.Fits (r.atLeast x n) p ↔ f.Fits r p ∧ n ≤ p x := by
  have cond (y : M) :
      (f.bounds (r.atLeast x n) y).Contains (p y) ↔
      (f.bounds r y).Contains (p y) ∧ (y = x → n ≤ p y) := by
    rw [bounds_iff,bounds_iff]
    by_cases eq : y = x <;> simp [Requirements.atLeast,eq,Window.Contains,Nat.max_le] <;> grind
  constructor
  · rintro ⟨order,range,rest⟩
    exact ⟨⟨order,fun y => ((cond y).mp (range y)).1,rest⟩,((cond x).mp (range x)).2 rfl⟩
  · rintro ⟨⟨order,range,rest⟩,later⟩
    exact ⟨order,fun y => (cond y).mpr ⟨range y,fun eq => eq.symm ▸ later⟩,rest⟩

def accepts (p : M → Nat) : Bool :=
  f.ordered && (f.names.all fun x =>
    let w := f.bounds r x
    decide (w.lo ≤ p x ∧ p x ≤ w.hi.getD (p x))) &&
  r.requests.all (f.answers p) &&
  r.exactRows.all (fun rows => (f.pattern p).check f.names (f.horizon rows) rows)

theorem accepts_iff (p : M → Nat) : f.accepts r p = true ↔ f.Fits r p := by
  cases table : r.exactRows <;>
    simp [accepts,Fits,ordered_iff,f.full,Window.Contains,table,Option.all,and_assoc,forall_and]

/-- Exhaustive diagnostics up to an explicit limit. This is independent
of the algorithm for finding a least solution. -/
def solutions (limit : Nat) : List (M → Nat) :=
  (assignments limit (f.bounds r) f.names).filter (f.accepts r)

theorem solutions_iff (limit : Nat) (p : M → Nat) :
    p ∈ f.solutions r limit ↔ f.Fits r p ∧ ∀ x, p x ≤ limit := by
  rw [solutions,List.mem_filter,accepts_iff,assignments_iff _ _ f.full]
  exact ⟨fun ⟨⟨_,cap⟩,good⟩ => ⟨good,cap⟩,fun ⟨good,cap⟩ => ⟨⟨good.2.1,cap⟩,good⟩⟩

theorem all_masks {p : M → Nat} (ok : f.Fits r p)
    {rs : List (Line M)} (eq : r.exactRows = some rs) (x y : M) (b : Bin) :
    inspect rs x y b = (f.pattern p).mask x y b := by
  have bound := Pattern.bounded_depth (f := f.pattern (fun _ => 0)) f.full
  apply Pattern.check_unbounded _ (Nat.le_max_right _ _) (ok.2.2.2 rs eq) (f.full x) (f.full y)
  exact fun m i hi => Nat.le_trans ((bound m).2 i hi) (Nat.le_max_left _ _)

/-- A successful exact match covers every signed lag, also on traffic
other than the probes used for native legality. -/
theorem matched {H E K V G : Type} [DecidableEq H] {p : M → Nat} (ok : f.Fits r p)
    {rs : List (Line M)} (eq : r.exactRows = some rs)
    {m : FootprintModel H M G E K V CutTime} {event : H → D → E}
    (real : (f.pattern p).Describes m event) {a b : H}
    (la : m.sample.live a = true) (lb : m.sample.live b = true) (ne : a ≠ b) (pos : Position) :
    Forbids m.sample (rs.map Line.row) a b pos ↔ ¬ m.Supports a b pos := by
  let L := max ((f.pattern p).depth f.names) (endpoints rs)
  have bound : (f.pattern p).Bounded L := by
    have base := Pattern.bounded_depth (f := f.pattern p) f.full
    exact fun x => ⟨Nat.le_trans (base x).1 (Nat.le_max_left _ _),
      fun i hi => Nat.le_trans ((base x).2 i hi) (Nat.le_max_left _ _)⟩
  have checked : (f.pattern p).check f.names L rs = true := by
    simp only [Pattern.check,Bool.and_eq_true,List.all_eq_true,decide_eq_true_eq]
    exact ⟨List.all_eq_true.mp (endpoints_fit (Nat.le_max_right _ _)),
      fun x _ y _ b _ => f.all_masks r ok eq x y b⟩
  rw [Forbids,(f.pattern p).check_exact _ _ f.full checked m.sample la lb ne,
    ← Bool.not_eq_true,Pattern.horizon bound real la lb ne pos]

end Placement
end Multicycle.Annotations.TimingInference
#audit_multicycle
