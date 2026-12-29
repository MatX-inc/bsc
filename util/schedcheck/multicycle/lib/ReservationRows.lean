import Reservation
import Examples

/-! Project a private capacity-one resource plan to public conflict
rows. The same physical slot cannot be used twice, even inside a
single owner. Distinct occurrences are tested by the rows. A repeated
use inside a single occurrence needs its own unary check. -/

namespace Multicycle.ValueFlow.Composition.Reservation
open Annotations
variable {A R H G P : Type}

private def calls (p : Plan A R) (a : A) : List (Calendar.Call R) :=
  (p a).map fun s => ⟨s.1, ⟨s.2,0⟩⟩

private def conflict (r : Calendar.Row A) : Interaction A G where
  lhs := [r.source]
  rhs := [r.target]
  lag := .atCycle r.window.cycle
  phaseLag := ⟨r.window.lo, r.window.hi⟩
  restrictions := [.before, .after, .separate]

variable [DecidableEq R] (p : Plan A R) (methods : List A)

private def exclusive : List (Calendar.Row R) :=
  ((methods.flatMap p).map Prod.fst).eraseDups.map fun r => ⟨r, r, 0, none, none⟩

/-- A use at +u and a use at +v collide at public lag u-v. The
projected rows mention only the public methods. -/
def rows : List (Interaction A G) :=
  (Calendar.project methods (exclusive p methods) (calls p)).map conflict

private theorem exclusive_iff {a : A} (known : a ∈ methods) {s : Slot R} (use : s ∈ p a)
    (r : R) (d : Calendar.Delta) :
    Calendar.tableBad (exclusive p methods) s.1 r d = true ↔ s.1 = r ∧ d.cycle = 0 := by
  have mem : s.1 ∈ ((methods.flatMap p).map Prod.fst).eraseDups :=
    List.mem_eraseDups.mpr (List.mem_map.mpr ⟨s, List.mem_flatMap.mpr ⟨a, known, use⟩, rfl⟩)
  simp [exclusive, Calendar.tableBad, Calendar.Window.hit, List.any_eq_true] at mem ⊢
  grind

variable [DecidableEq A] [DecidableEq H] (s : Sample H A G)

private theorem match_iff (r : Calendar.Row A) (i j : H) :
    (conflict r).matches s i j = true ↔ i ≠ j ∧ s.live i = true ∧ s.live j = true ∧
      (r.source = s.method i ∧ r.target = s.method j) ∧
      r.window.hit (Calendar.lag (s.accept i) (s.accept j)) = true := by
  rcases r with ⟨x,y,d,_|lo,_|hi⟩ <;>
    simp [conflict, Interaction.matches, Span.atCycle, Span.contains, Option.all,
      CalendarSyntax.Guard.eval, Calendar.Window.hit] <;> grind

/-- Test a physical collision without exposing a resource name at
the public boundary. The lag is signed and the phase is unrestricted. -/
theorem selected_iff_collision (full : ∀ a, a ∈ methods) (i j : H) (k : Restriction) :
    k ∈ selected s (rows p methods) i j ↔
      i ≠ j ∧ s.live i = true ∧ s.live j = true ∧
      ∃ r d e, (r,d) ∈ p (s.method i) ∧ (r,e) ∈ p (s.method j) ∧
        (s.accept i).cycle + d = (s.accept j).cycle + e := by
  let lag := Calendar.lag (s.accept i) (s.accept j)
  have via : k ∈ selected s (rows p methods) i j ↔
      i ≠ j ∧ s.live i = true ∧ s.live j = true ∧
      Calendar.tableBad (Calendar.project methods (exclusive p methods) (calls p))
        (s.method i) (s.method j) lag = true := by
    rw [selected_iff, Calendar.tableBad, List.any_eq_true]
    constructor
    · rintro ⟨row, mem, hit, _⟩
      obtain ⟨r, hr, rfl⟩ := List.mem_map.mp mem
      obtain ⟨ne, li, lj, ends, window⟩ := (match_iff s r i j).mp hit
      exact ⟨ne, li, lj, r, hr, Bool.and_eq_true_iff.mpr ⟨decide_eq_true ends, window⟩⟩
    · rintro ⟨ne, li, lj, r, mem, test⟩
      obtain ⟨ends, hit⟩ := Bool.and_eq_true_iff.mp test
      exact ⟨_, List.mem_map.mpr ⟨r, mem, rfl⟩, (match_iff s r i j).mpr
        ⟨ne, li, lj, of_decide_eq_true ends, hit⟩, by cases k <;> simp [conflict]⟩
  rw [via, Calendar.project_exact _ _ (full _) (full _)]
  simp only [Calendar.exportBad, calls, List.any_eq_true, List.mem_map]
  refine and_congr_right fun _ => and_congr_right fun _ => and_congr_right fun _ => ?_
  constructor
  · rintro ⟨_, ⟨⟨r,d⟩, use, rfl⟩, _, ⟨⟨q,e⟩, other, rfl⟩, hit⟩
    obtain ⟨eq, time⟩ := (exclusive_iff p methods (full _) use _ _).mp hit
    change r = q at eq
    subst q
    simp only [Calendar.translate, lag, Calendar.lag] at time
    exact ⟨r,d,e,use,other,by omega⟩
  · rintro ⟨r,d,e,use,other,eq⟩
    refine ⟨_, ⟨_, use, rfl⟩, _, ⟨_, other, rfl⟩,
      (exclusive_iff p methods (full _) use _ _).mpr ⟨rfl, ?_⟩⟩
    simp only [Calendar.translate, lag, Calendar.lag]
    omega

def Apart : Prop :=
  ∀ i j, i ≠ j → s.live i = true → s.live j = true →
    ∀ r d e, (r,d) ∈ p (s.method i) → (r,e) ∈ p (s.method j) →
      (s.accept i).cycle + d ≠ (s.accept j).cycle + e

theorem rows_exact (full : ∀ a, a ∈ methods) (owner : H → P) {q : List P} (nd : q.Nodup) :
    Satisfies s (rows p methods) owner q ↔
      (∀ i, s.live i = true → owner i ∈ q) ∧ Apart p s := by
  constructor
  · rintro ⟨owners, all⟩
    refine ⟨owners, ?_⟩
    intro i j ne li lj r d e use other eq
    have impossible (k) : Holds (owner i) (owner j) q k := by
      have forced := (selected_iff_collision p methods s full i j k).mpr
        ⟨ne, li, lj, r, d, e, use, other, eq⟩
      obtain ⟨row, mem, hit, restrict⟩ := (selected_iff ..).mp forced
      exact all i j row mem hit k restrict
    exact ProtectedCut.before_asymm nd (impossible .before (impossible .separate))
      (impossible .after (impossible .separate))
  · rintro ⟨owners, separate⟩
    refine ⟨owners, ?_⟩
    intro i j row mem hit k restrict
    obtain ⟨ne, li, lj, r, d, e, use, other, eq⟩ := (selected_iff_collision p methods s full i j k).mp
      ((selected_iff ..).mpr ⟨row, mem, hit, restrict⟩)
    exact False.elim (separate i j ne li lj r d e use other eq)

section Prefix

variable (idle : A) (issued : Nat → List A)

/-- A public occurrence is indexed by clock and position. Equal
requests in distinct positions must pass the same collision test. -/
def sample (n : Nat) : Sample (Nat × Nat) A String where
  live i := decide (i.1 < n ∧ i.2 < (issued i.1).length)
  method i := (issued i.1)[i.2]?.getD idle
  accept i := ⟨i.1, 0⟩
  observe _ _ _ := false

def inventory (n : Nat) : List (Nat × Nat) :=
  (List.range n).flatMap fun t => (List.range (issued t).length).map (t,·)

omit [DecidableEq A] in
theorem covered (n : Nat) (i : Nat × Nat) :
    (sample idle issued n).live i = true → i ∈ inventory issued n := by
  rcases i with ⟨t,k⟩
  simp [sample, inventory]

omit [DecidableEq A] in
theorem unique (n : Nat) : (inventory issued n).Nodup := by
  apply List.pairwise_flatMap.mpr
  constructor
  · intro t _
    apply List.pairwise_map.mpr
    exact List.nodup_range.imp (by simp)
  · apply List.pairwise_lt_range.imp
    intro i j lt a left b right
    obtain ⟨_, _, rfl⟩ := List.mem_map.mp left
    obtain ⟨_, _, rfl⟩ := List.mem_map.mp right
    exact fun eq => Nat.ne_of_lt lt (congrArg Prod.fst eq)

/-- Check internal validity once per invocation and use the standard
row checker for all distinct occurrences, with one owner per call. -/
def passes (n : Nat) : Bool :=
  let ids := inventory issued n
  (List.range n).all (fun i => (issued i).all (fun a => decide (p a).Nodup)) &&
    check (sample idle issued n) (rows p methods) ids id ids

theorem passes_at (full : ∀ a, a ∈ methods) (n : Nat) :
    passes p methods idle issued n = true ↔
      (∀ i < n, ∀ a ∈ issued i, (p a).Nodup) ∧ Apart p (sample idle issued n) := by
  unfold passes
  simp only [Bool.and_eq_true, List.all_eq_true, List.mem_range, decide_eq_true_eq]
  rw [check_iff _ _ _ (covered idle issued n), and_iff_right (unique issued n),
    rows_exact _ _ _ full _ (unique issued n)]
  simp only [id, and_iff_right (covered idle issued n)]

omit [DecidableEq R] [DecidableEq A] in
private theorem apart_iff :
    (∀ n, Apart p (sample idle issued n)) ↔
    ∀ i j a b (ha : a < (issued i).length) (hb : b < (issued j).length), (i,a) ≠ (j,b) →
      ∀ r d e, (r,d) ∈ p (issued i)[a] → (r,e) ∈ p (issued j)[b] → i+d ≠ j+e := by
  constructor
  · intro all i j a b ha hb ne
    have pair := all (i+j+1) (i,a) (j,b) ne
      (decide_eq_true ⟨by omega, ha⟩) (decide_eq_true ⟨by omega, hb⟩)
    simpa [sample, List.getElem?_eq_getElem ha, List.getElem?_eq_getElem hb] using pair
  · intro all n
    rintro ⟨i,a⟩ ⟨j,b⟩ ne live other
    simp only [sample, decide_eq_true_eq] at live other
    simpa [sample, List.getElem?_eq_getElem live.2, List.getElem?_eq_getElem other.2] using
      all i j a b live.2 other.2 ne

theorem passes_iff (full : ∀ a, a ∈ methods) :
    (∀ n, passes p methods idle issued n = true) ↔ CollisionFree p issued := by
  simp only [passes_at _ _ _ _ full, forall_and, apart_iff]
  constructor
  · rintro ⟨one, pairs⟩
    constructor
    · intro i
      apply List.pairwise_flatMap.mpr
      refine ⟨one (i+1) i (by omega), List.pairwise_iff_getElem.mpr ?_⟩
      rintro a b ha hb lt ⟨r,d⟩ left _ right rfl
      exact pairs i i a b ha hb (by simp [Nat.ne_of_lt lt]) r d d left right rfl
    · intro i j lt r d e left right
      obtain ⟨x, hx, use⟩ := List.mem_flatMap.mp left
      obtain ⟨y, hy, other⟩ := List.mem_flatMap.mp right
      obtain ⟨a, ha, rfl⟩ := List.mem_iff_getElem.mp hx
      obtain ⟨b, hb, rfl⟩ := List.mem_iff_getElem.mp hy
      exact pairs i j a b ha hb (by simp [Nat.ne_of_lt lt]) r d e use other
  · rintro ⟨one, cross⟩
    refine ⟨fun _ i _ => (List.pairwise_flatMap.mp (one i)).1, ?_⟩
    intro i j a b ha hb ne r d e left right eq
    rcases Nat.lt_trichotomy i j with lt | rfl | gt
    · exact cross i j lt r d e (List.mem_flatMap.mpr ⟨_, List.getElem_mem ha, left⟩)
        (List.mem_flatMap.mpr ⟨_, List.getElem_mem hb, right⟩) eq
    · have cmp := List.pairwise_iff_getElem.mp (List.pairwise_flatMap.mp (one i)).2
      have same := Nat.add_left_cancel eq
      subst e
      rcases Nat.lt_or_gt_of_ne (show a ≠ b by grind) with lt | gt
      · exact cmp a b ha hb lt _ left _ right rfl
      · exact cmp b a hb ha gt _ right _ left rfl
    · exact cross j i gt r e d (List.mem_flatMap.mpr ⟨_, List.getElem_mem hb, right⟩)
        (List.mem_flatMap.mpr ⟨_, List.getElem_mem ha, left⟩) eq.symm

theorem checked (full : ∀ a, a ∈ methods) (offers : Nat → List A) :
    (∀ n, passes p methods idle (grants p offers) n = true) ∧
    ((∀ t, (arbiter p).run offers t = (offers t).map some) ↔
      ∀ n, passes p methods idle offers n = true) :=
  ⟨(passes_iff p methods idle _ full).mpr (safe p offers),
    (faithful_iff p offers).trans (passes_iff p methods idle _ full).symm⟩

end Prefix

end Multicycle.ValueFlow.Composition.Reservation
#audit_multicycle
