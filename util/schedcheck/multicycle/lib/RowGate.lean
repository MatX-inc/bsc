import Examples
import Refinement

/-! Compile public rows to admission logic for one method per clock.
Each clock has its own owner in chronological order. All occurrences
have rank zero and share a fixed guard valuation. The history stores
grants, including empty slots, at strictly positive ages. -/

namespace Multicycle.Annotations.RowGate
open ValueFlow ValueFlow.Composition
open ProtectedCut (Before before_total pairwise_at)
variable {M G : Type}

/-- Read a row in chronological order. A backward requirement in the
written orientation blocks positive lags. A forward requirement can
block negative lags, so transpose the methods and negate the span. -/
private structure Ban (M : Type) where
  earlier : List M
  later : List M
  span : Span

private def transpose (s : Span) : Span := ⟨s.hi.map Neg.neg, s.lo.map Neg.neg⟩

private theorem transpose_iff (s : Span) (d : Int) :
    (transpose s).contains d = true ↔ s.contains (-d) = true := by
  rcases s with ⟨_|lo, _|hi⟩ <;> simp [transpose, Span.contains, Option.all] <;> omega

private def bans (view : G → Bool) (r : Interaction M G) : List (Ban M) :=
  if r.phaseLag.contains 0 && r.guard.eval view then
    (if .after ∈ r.restrictions then [⟨r.lhs, r.rhs, r.lag⟩] else []) ++
    (if .before ∈ r.restrictions then [⟨r.rhs, r.lhs, transpose r.lag⟩] else [])
  else []

private def lastAge (s : Span) : Option Nat :=
  s.hi.map fun h => if s.contains h then h.toNat else 0

private def depth : List (Ban M) → Option Nat
  | [] => some 0
  | b :: bs => do
    let n ← depth bs
    if b.earlier.isEmpty || b.later.isEmpty then return n
    return max (← lastAge b.span) n

private theorem lastAge_iff (s : Span) (n : Nat) :
    (∃ k, lastAge s = some k ∧ k ≤ n) ↔ ∀ d : Nat, s.contains d = true → d ≤ n := by
  constructor
  · rintro ⟨k, eq, bound⟩ d hit
    rcases s with ⟨_|lo, _|hi⟩ <;>
      simp [lastAge, Span.contains, Option.all] at eq hit
    · omega
    · split at eq <;> omega
  · intro h
    rcases s with ⟨lo, _|hi⟩
    · have := h ((lo.getD 0).toNat + n + 1)
      cases lo <;> simp [Span.contains, Option.all] at this <;> omega
    · refine ⟨_, rfl, ?_⟩
      have := h hi.toNat
      cases lo <;> simp [Span.contains, Option.all] at this ⊢
      · omega
      · split <;> omega

variable [DecidableEq M]

private def blocked (bs : List (Ban M)) (d : Nat) (x y : M) : Bool :=
  bs.any fun b => decide (x ∈ b.earlier ∧ y ∈ b.later) && b.span.contains d

private theorem depth_iff (bs : List (Ban M)) (n : Nat) :
    (∃ k, depth bs = some k ∧ k ≤ n) ↔ ∀ d x y, blocked bs d x y = true → d ≤ n := by
  induction bs with
  | nil => simp [depth, blocked]
  | cons b bs ih =>
    rcases b with ⟨_|⟨x,xs⟩, _|⟨y,ys⟩, span⟩
    · simpa [blocked, depth] using ih
    · simpa [blocked, depth] using ih
    · simpa [blocked, depth] using ih
    rw [show (∃ k, depth (⟨x::xs,y::ys,span⟩ :: bs) = some k ∧ k ≤ n) ↔
        (∃ k, lastAge span = some k ∧ k ≤ n) ∧ (∃ k, depth bs = some k ∧ k ≤ n) by
          cases h : depth bs <;> cases g : lastAge span <;> simp [depth, h, g, Nat.max_le]]
    rw [lastAge_iff, ih]
    simp only [blocked, List.any_cons, Bool.or_eq_true, Bool.and_eq_true, decide_eq_true_eq]
    exact ⟨fun ⟨head, tail⟩ d a c hit =>
      hit.elim (fun h => head d h.2) (tail d a c),
      fun h => ⟨fun d hit => h d x y (.inl ⟨⟨List.mem_cons_self, List.mem_cons_self⟩, hit⟩),
        fun d a c hit => h d a c (.inr hit)⟩⟩

variable (rows : List (Interaction M G)) (view : G → Bool)

def infer : Option (Gate M) :=
  let bs := rows.flatMap (bans view)
  (depth bs).map fun n => ⟨fun _ => true, n, blocked bs⟩

/-- The default method at an idle slot is never selected by a row. -/
def sample (idle : M) (xs : Delay.Stream M) (len : Nat) : Sample Nat M G where
  live i := decide (i < len) && (xs i).isSome
  method i := (xs i).getD idle
  accept i := ⟨i, 0⟩
  observe _ _ := view

variable (idle : M)

def passes (xs : Delay.Stream M) (len : Nat) : Bool :=
  check (sample view idle xs len) rows (List.range len) id (List.range len)

def Exact (g : Gate M) : Prop :=
  ∀ xs, Legal g xs ↔ ∀ len, passes rows view idle xs len = true

private def applies (r : Interaction M G) (x y : M) (d : Int) (k : Restriction) : Prop :=
  x ∈ r.lhs ∧ y ∈ r.rhs ∧ r.lag.contains d = true ∧ r.phaseLag.contains 0 = true ∧
    r.guard.eval view = true ∧ k ∈ r.restrictions

private theorem blocked_iff (d : Nat) (x y : M) :
    blocked (rows.flatMap (bans view)) d x y = true ↔
      ∃ r ∈ rows, applies view r x y d .after ∨ applies view r y x (-(d : Int)) .before := by
  rw [blocked, List.any_flatMap, List.any_eq_true]
  apply exists_congr
  intro r
  apply and_congr_right
  intro _
  by_cases a : .after ∈ r.restrictions <;> by_cases b : .before ∈ r.restrictions <;>
    unfold bans <;> split <;> simp [a, b, applies, transpose_iff] <;> grind

private theorem checked_iff (xs : Delay.Stream M) (len : Nat) :
    passes rows view idle xs len = true ↔
      Satisfies (sample view idle xs len) rows id (List.range len) := by
  have cover : ∀ i, (sample view idle xs len).live i = true → i ∈ List.range len :=
    fun _ h => List.mem_range.mpr (of_decide_eq_true (Bool.and_eq_true_iff.mp h).1)
  rw [passes, check_iff _ _ _ cover, and_iff_right List.nodup_range]

private theorem match_iff {xs : Delay.Stream M} {i j len : Nat} {x y : M}
    (hi : i < len) (hj : j < len) (ne : i ≠ j) (a : xs i = some x) (b : xs j = some y)
    (r : Interaction M G) (k : Restriction) :
    (r.matches (sample view idle xs len) i j = true ∧ k ∈ r.restrictions) ↔
      applies view r x y ((j : Int) - i) k := by
  simp [Interaction.matches, sample, Calendar.lag, applies, hi, hj, ne, a, b, and_assoc]

private theorem ordered {len i j : Nat} (lt : i < j) (hj : j < len) :
    Before i j (List.range len) :=
  (before_total (Nat.ne_of_lt lt) (List.mem_range.mpr (Nat.lt_trans lt hj))
    (List.mem_range.mpr hj)).resolve_right
      (fun rev => Nat.lt_asymm lt (pairwise_at _ List.pairwise_lt_range rev))

private theorem prefixes (xs : Delay.Stream M) :
    (∀ len, passes rows view idle xs len = true) ↔
      ∀ i j x y, i < j → xs i = some x → xs j = some y →
        blocked (rows.flatMap (bans view)) (j-i) x y = false := by
  simp only [checked_iff]
  constructor
  · intro all i j x y lt a b
    apply Bool.eq_false_iff.mpr
    intro bad
    obtain ⟨r, mem, hit | hit⟩ := (blocked_iff rows view _ _ _).mp bad
    · rw [show (↑(j-i) : Int) = j - (i : Int) by omega] at hit
      obtain ⟨matchRow, use⟩ := (match_iff view idle (by omega : i < j+1)
        (by omega : j < j+1) (Nat.ne_of_lt lt) a b r _).mpr hit
      exact Nat.lt_asymm lt (pairwise_at _ List.pairwise_lt_range
        ((all (j+1)).2 i j r mem matchRow _ use (Nat.ne_of_lt lt)))
    · rw [show -(↑(j-i) : Int) = i - (j : Int) by omega] at hit
      obtain ⟨matchRow, use⟩ := (match_iff view idle (by omega : j < j+1)
        (by omega : i < j+1) (Nat.ne_of_gt lt) b a r _).mpr hit
      exact Nat.lt_asymm lt (pairwise_at _ List.pairwise_lt_range
        ((all (j+1)).2 j i r mem matchRow _ use (Nat.ne_of_gt lt)))
  · intro ok len
    refine ⟨fun _ h => List.mem_range.mpr (of_decide_eq_true (Bool.and_eq_true_iff.mp h).1), ?_⟩
    intro i j r mem hit k use
    have live : i ≠ j ∧ i < len ∧ j < len ∧ (xs i).isSome ∧ (xs j).isSome := by
      simp only [Interaction.matches, sample, Bool.and_eq_true, decide_eq_true_eq] at hit
      grind
    obtain ⟨ne, hi, hj, left, right⟩ := live
    obtain ⟨x, a⟩ := Option.isSome_iff_exists.mp left
    obtain ⟨y, b⟩ := Option.isSome_iff_exists.mp right
    have active := (match_iff view idle hi hj ne a b r k).mp ⟨hit, use⟩
    cases k with
    | separate => exact ne
    | before =>
      intro _
      rcases Nat.lt_or_gt_of_ne ne with lt | gt
      · exact ordered lt hj
      · have bad := (blocked_iff rows view (i-j) y x).mpr
          ⟨r, mem, .inr (by rw [show -(↑(i-j) : Int) = j - (i : Int) by omega]; exact active)⟩
        exact False.elim (Bool.noConfusion ((ok _ _ _ _ gt b a).symm.trans bad))
    | after =>
      intro _
      rcases Nat.lt_or_gt_of_ne ne with lt | gt
      · have bad := (blocked_iff rows view (j-i) x y).mpr
          ⟨r, mem, .inl (by rw [show (↑(j-i) : Int) = j - (i : Int) by omega]; exact active)⟩
        exact False.elim (Bool.noConfusion ((ok _ _ _ _ lt a b).symm.trans bad))
      · exact ordered gt hi

private theorem lower_bound (g : Gate M) (exactRows : Exact rows view idle g) :
    ∃ n, depth (rows.flatMap (bans view)) = some n ∧ n ≤ g.depth := by
  apply (depth_iff _ _).mpr
  have accept (x : M) : g.accept x = true := by
    change Refinement.Test g (.one x)
    rw [Refinement.test_iff, exactRows _, prefixes]
    intro i j a b lt ha hb
    simp [Refinement.Witness.stream] at ha hb
    grind
  intro d x y bad
  apply Classical.byContradiction
  intro short
  have pos : 0 < d := by omega
  let w : Refinement.Witness M := .pair x y d pos
  have pass : Legal g w.stream := (Refinement.test_iff g w).mp
    ⟨accept _, accept _, fun h => (short h).elim⟩
  rw [exactRows _, prefixes] at pass
  have last : w.stream d = some y := by simp [w, Refinement.Witness.stream, Nat.ne_of_gt pos]
  have ok := pass 0 d x y pos rfl last
  rw [Nat.sub_zero, bad] at ok
  contradiction

/-- Exact on every stream, with the least possible history depth among
gates recognizing exactly the same set of streams. -/
theorem infer_sound {g : Gate M} (found : infer rows view = some g) :
    Exact rows view idle g ∧ ∀ other, Exact rows view idle other → g.depth ≤ other.depth := by
  obtain ⟨n, h, rfl⟩ := Option.map_eq_some_iff.mp found
  constructor
  · intro xs
    rw [prefixes]
    constructor
    · intro ok i j x y lt a b
      by_cases recent : j-i ≤ n
      · exact ok.2 i j x y lt a b recent
      · exact Bool.eq_false_iff.mpr fun bad =>
          recent ((depth_iff _ n).mp ⟨n, h, Nat.le_refl _⟩ _ x y bad)
    · exact fun ok => ⟨fun _ _ _ => rfl, fun i j x y lt a b _ => ok i j x y lt a b⟩
  · intro other exactRows
    obtain ⟨k, eq, le⟩ := lower_bound rows view idle other exactRows
    exact Option.some.inj (h.symm.trans eq) ▸ le

/-- Failure rules out a bounded pair gate, even if each prefix can
still be checked offline. Other kinds of state may suffice. -/
theorem infer_iff :
    (infer rows view).isSome = true ↔ ∃ g, Exact rows view idle g := by
  constructor
  · intro got
    obtain ⟨g, found⟩ := Option.isSome_iff_exists.mp got
    exact ⟨g, (infer_sound rows view idle found).1⟩
  · rintro ⟨g, h⟩
    obtain ⟨n, eq, _⟩ := lower_bound rows view idle g h
    simp [infer, eq]

end Multicycle.Annotations.RowGate
#audit_multicycle
