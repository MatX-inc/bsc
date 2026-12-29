import Elaborate

/-!
Exact result and publication deadlines for the finite shape grammar
in Elaborate. The model allows zero-clock register logic, directed
same-cycle connections and independent subtrees. A supplied fixed claim
is immutable relative to its own launch. The parent may move that launch.

This is a bound within the selected shape and its checked inequalities.
No choice of another architecture, clock period, supplier implementation,
port binding or additional physical resources is searched here.
-/
namespace Multicycle.ValueFlow.Composition

def Timing.LE (a b : Timing) : Prop :=
  a.result ≤ b.result ∧ a.publish ≤ b.publish

/-- All local coordinates, recursively. Fixed leaves require equality to
    the supplied claim even if a smaller claim would meet a deadline. -/
def Shape.NoLater : (s : Shape) → Schedule s → Schedule s → Prop
  | .reg, x, y => x.1 ≤ y.1 ∧ x.2.LE y.2
  | .fixed tm, x, y => (show Timing from x) = tm ∧ (show Timing from y) = tm
  | .series a b, x, y | .fork a b, x, y =>
    x.1.LE y.1 ∧ a.NoLater x.2.1 y.2.1 ∧ b.NoLater x.2.2 y.2.2

theorem Shape.time_le (s : Shape) (x y : Schedule s) (h : s.NoLater x y) :
    (s.time x).LE (s.time y) := by
  cases s <;> simp only [Shape.NoLater, Shape.time] at *
  · exact h.2
  · rw [h.1, h.2]
    exact ⟨Nat.le_refl _, Nat.le_refl _⟩
  · exact h.1.2.2
  · exact h.1.2.2

private theorem serial_bound {a b x y : Timing} {l : Layout}
    (left : a.LE x) (right : b.LE y) (ok : SerialOK x y l) :
    (earliestSerial a b).LE l := by
  apply earliestSerial_minimal
  obtain ⟨_, _, _, _, _⟩ := ok
  unfold Timing.LE at left right
  constructor <;> first | assumption | omega

private theorem fork_bound {a b x y : Timing} {l : Layout}
    (left : a.LE x) (right : b.LE y) (ok : ForkOK x y l) :
    (earliestFork a b).LE l := by
  apply earliestFork_minimal
  obtain ⟨_, _, _, _, _⟩ := ok
  unfold Timing.LE at left right
  constructor <;> first | assumption | omega

theorem Shape.eager_le (s : Shape) (x : Schedule s) (ok : s.check x = true) :
    s.NoLater s.eager x := by
  induction s with
  | reg => exact ⟨Nat.zero_le _, Nat.zero_le _, Nat.zero_le _⟩
  | fixed t =>
    change decide ((show Timing from x) = t) = true at ok
    exact ⟨rfl, of_decide_eq_true ok⟩
  | series a b l r =>
    simp only [Shape.check, Bool.and_eq_true, checkSerial_iff] at ok
    have left := l x.2.1 ok.1.1
    have right := r x.2.2 ok.1.2
    exact ⟨serial_bound (a.time_le _ _ left) (b.time_le _ _ right) ok.2, left, right⟩
  | fork a b l r =>
    simp only [Shape.check, Bool.and_eq_true, checkFork_iff] at ok
    have left := l x.2.1 ok.1.1
    have right := r x.2.2 ok.1.2
    exact ⟨fork_bound (a.time_le _ _ left) (b.time_le _ _ right) ok.2, left, right⟩

theorem Shape.eager_minimal (s : Shape) (x : Schedule s) (ok : s.check x = true) :
    (s.time s.eager).LE (s.time x) :=
  s.time_le _ _ (s.eager_le x ok)

/-- Compute each subtree's boundary once, without allocating a schedule. -/
def Shape.earliest : Shape → Timing
  | .reg => ⟨0,0⟩
  | .fixed t => t
  | .series a b => (earliestSerial a.earliest b.earliest).out
  | .fork a b => (earliestFork a.earliest b.earliest).out

theorem Shape.earliest_eq (s : Shape) : s.earliest = s.time s.eager := by
  induction s with
  | reg | fixed => rfl
  | series a b l r | fork a b l r => simp only [earliest, eager, time, l, r]

/-- Independent upper bounds. The target itself need not be a realizable
    pair of exact offsets, and no latest start is assumed. -/
def checkDeadline (s : Shape) (target : Timing) : Bool :=
  let t := s.earliest
  decide (t.result ≤ target.result ∧ t.publish ≤ target.publish)

theorem checkDeadline_iff (s : Shape) (target : Timing) :
    checkDeadline s target = true ↔
      ∃ x : Schedule s, s.check x = true ∧ (s.time x).LE target := by
  simp only [checkDeadline, Shape.earliest_eq, decide_eq_true_iff]
  constructor
  · exact fun fits => ⟨s.eager, s.eager_ok, fits⟩
  · rintro ⟨x, ok, fits⟩
    have minimum := s.eager_minimal x ok
    exact ⟨Nat.le_trans minimum.1 fits.1, Nat.le_trans minimum.2 fits.2⟩

theorem missedDeadline_iff (s : Shape) (target : Timing) :
    checkDeadline s target = false ↔
      ¬ ∃ x : Schedule s, s.check x = true ∧ (s.time x).LE target := by
  rw [← checkDeadline_iff]
  simp

variable {A B S : Type} {f : Spec A B S} {u : Gate A}

theorem designDeadline_iff (d : Design f u) (target : Timing) :
    checkDeadline d.shape target = true ↔
      ∃ x : Schedule d.shape, (elaborate d x).isSome = true ∧
        (d.shape.time x).LE target := by
  simp only [checkDeadline_iff, accepted_iff]

/-- Compare two *different* specializations of a common topology.
    Each fixed supplier can independently vary its selected public time.
    This is not permission to change a fixed claim inside one schedule. -/
inductive Shape.NoFaster : Shape → Shape → Prop
  | reg : NoFaster .reg .reg
  | fixed {a b : Timing} (h : a.LE b) : NoFaster (.fixed a) (.fixed b)
  | series {a b x y} (l : NoFaster a x) (r : NoFaster b y) :
      NoFaster (.series a b) (.series x y)
  | fork {a b x y} (l : NoFaster a x) (r : NoFaster b y) :
      NoFaster (.fork a b) (.fork x y)

theorem Shape.NoFaster.earliest_le {s t : Shape} (h : s.NoFaster t) :
    s.earliest.LE t.earliest := by
  induction h with
  | reg => exact ⟨Nat.le_refl _, Nat.le_refl _⟩
  | fixed h => exact h
  | series _ _ l r => exact (serial_bound l r (earliestSerial_ok _ _)).2.2
  | fork _ _ l r => exact (fork_bound l r (earliestFork_ok _ _)).2.2

theorem Shape.NoFaster.misses {s t : Shape} (h : s.NoFaster t) (target : Timing)
    (miss : checkDeadline s target = false) : checkDeadline t target = false := by
  have lower := h.earliest_le
  simp only [checkDeadline, decide_eq_false_iff_not] at miss ⊢
  exact fun fits => miss ⟨Nat.le_trans lower.1 fits.1, Nat.le_trans lower.2 fits.2⟩

/-- A result at 3 can start the second child immediately. The owner
    must still cover the first child's native publication at 7. -/
theorem fixed_deadlines :
    let s := Shape.series (.fixed ⟨3,7⟩) (.fixed ⟨2,2⟩)
    s.earliest = ⟨5,7⟩ ∧ checkDeadline s ⟨5,7⟩ = true ∧
    checkDeadline s ⟨4,7⟩ = false ∧ checkDeadline s ⟨5,6⟩ = false := by decide

end Multicycle.ValueFlow.Composition
#audit_multicycle
