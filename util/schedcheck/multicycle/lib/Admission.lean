import Delay

/-!
A gate constrains one candidate per tick. A candidate may itself be a
bundle of simultaneous operations. The unary predicate checks the bundle.
The pair predicate checks ordered grants at strictly positive clock lags.
Beyond the declared history depth a gate imposes no pair restriction.
-/
namespace Multicycle.ValueFlow.Composition
open Delay
variable {A B : Type}

structure Gate (A : Type) where
  accept : A → Bool
  depth : Nat
  block : Nat → A → A → Bool

def Legal (g : Gate A) (xs : Stream A) : Prop :=
  (∀ t x, xs t = some x → g.accept x = true) ∧
  ∀ i j x y, i < j → xs i = some x → xs j = some y →
    j-i ≤ g.depth → g.block (j-i) x y = false

def Gate.free : Gate A := ⟨fun _ => true, 0, fun _ _ _ => false⟩

theorem free_legal (xs : Stream A) : Legal Gate.free xs :=
  ⟨fun _ _ _ => rfl, fun _ _ _ _ _ _ _ _ => rfl⟩

def Gate.meet (g h : Gate A) : Gate A where
  accept x := g.accept x && h.accept x
  depth := max g.depth h.depth
  block d x y :=
    (if d ≤ g.depth then g.block d x y else false) ||
    (if d ≤ h.depth then h.block d x y else false)

theorem legal_meet (g h : Gate A) (xs : Stream A) :
    Legal (g.meet h) xs ↔ Legal g xs ∧ Legal h xs := by
  constructor
  · rintro ⟨one, two⟩
    constructor
    · constructor
      · intro t x hit
        exact (Bool.and_eq_true_iff.mp (one t x hit)).1
      · intro i j x y lt a b d
        have both := two i j x y lt a b (Nat.le_trans d (Nat.le_max_left _ _))
        simp [Gate.meet, d] at both
        exact both.1
    · constructor
      · intro t x hit
        exact (Bool.and_eq_true_iff.mp (one t x hit)).2
      · intro i j x y lt a b d
        have both := two i j x y lt a b (Nat.le_trans d (Nat.le_max_right _ _))
        simp [Gate.meet, d] at both
        exact both.2
  · rintro ⟨left, right⟩
    constructor
    · intro t x hit
      simp [Gate.meet, left.1 t x hit, right.1 t x hit]
    · intro i j x y lt a b _
      by_cases l : j-i ≤ g.depth <;> by_cases r : j-i ≤ h.depth <;>
        simp [Gate.meet, l, r, left.2 i j x y lt a b, right.2 i j x y lt a b]

theorem legal_delay (g : Gate A) (xs : Stream A) (n : Nat) (ok : Legal g xs) :
    Legal g (Delay.line n xs) := by
  constructor
  · intro t x hit
    rw [Delay.exact_delay] at hit
    split at hit
    · exact ok.1 _ _ hit
    · contradiction
  · intro i j x y lt a b d
    have first : n ≤ i := by
      by_cases h : n ≤ i
      · exact h
      · rw [Delay.early _ _ _ (by omega)] at a
        contradiction
    rw [Delay.exact_delay, ite_eq_left first] at a
    rw [Delay.exact_delay, ite_eq_left (by omega)] at b
    have pair := ok.2 _ _ x y (by omega : i-n < j-n) a b (by omega)
    rwa [show j-n-(i-n) = j-i by omega] at pair

abbrev History (g : Gate A) := Fin g.depth → Option A

def allows (g : Gate A) (h : History g) (y : A) : Bool :=
  g.accept y && (List.finRange g.depth).all fun i =>
    match h i with
    | none => true
    | some x => !g.block (i.val+1) x y

def remember (g : Gate A) (h : History g) (now : Option A) : History g
  | ⟨0, _⟩ => now
  | ⟨i+1, lt⟩ => h ⟨i, by omega⟩

def history (g : Gate A) (xs : Stream A) : Nat → History g
  | 0 => fun _ => none
  | t+1 =>
    let h := history g xs t
    remember g h ((xs t).filter (allows g h))

def grant (g : Gate A) (xs : Stream A) : Stream A :=
  fun t => (xs t).filter (allows g (history g xs t))

/-- Cell i holds the grant of age i+1, with invalid startup contents. -/
theorem history_eq (g : Gate A) (xs : Stream A) (t : Nat) (i : Fin g.depth) :
    history g xs t i = Delay.line (i.val+1) (grant g xs) t := by
  induction t generalizing i with
  | zero =>
    rw [Delay.early _ _ _ (by omega)]
    rfl
  | succ t ih =>
    rcases i with ⟨_|i,lt⟩
    · change grant g xs t = Delay.line 1 (grant g xs) (t+1)
      rw [Delay.due]
    · change history g xs t ⟨i, by omega⟩ = Delay.line (i+1+1) (grant g xs) (t+1)
      rw [ih]
      simp [Delay.exact_delay]

/-- No gratuitous refusal. A present offer is granted exactly when the
    unary test and all relevant tests against earlier grants pass. -/
theorem grant_iff (g : Gate A) (xs : Stream A) (t : Nat) (y : A) :
    grant g xs t = some y ↔ xs t = some y ∧ g.accept y = true ∧
      ∀ i x, i < t → grant g xs i = some x → t-i ≤ g.depth →
        g.block (t-i) x y = false := by
  change (xs t).filter (allows g (history g xs t)) = some y ↔ _
  rw [Option.filter_eq_some_iff]
  simp only [allows, Bool.and_eq_true_iff, List.all_eq_true]
  apply and_congr_right
  intro _
  apply and_congr_right
  intro _
  constructor
  · intro checks i x lt hit bound
    let k : Fin g.depth := ⟨t-i-1, by omega⟩
    have lag : k.val+1 = t-i := by dsimp [k]; omega
    have old : history g xs t k = some x := by
      rw [history_eq, lag, Delay.exact_delay, ite_eq_left (by omega),
          show t-(t-i) = i by omega, hit]
    have ok := checks k (by simp)
    simpa [old, lag] using ok
  · intro checks k _
    cases old : history g xs t k with
    | none => rfl
    | some x =>
      rw [history_eq, Delay.exact_delay] at old
      split at old
      · have ok := checks _ x (by omega) old (by omega)
        rw [show t-(t-(k.val+1)) = k.val+1 by omega] at ok
        simp [ok]
      · contradiction

theorem grant_fidelity (g : Gate A) (xs : Stream A) (t : Nat) (x : A)
    (fired : grant g xs t = some x) : xs t = some x :=
  ((grant_iff g xs t x).mp fired).1

theorem grant_legal (g : Gate A) (xs : Stream A) : Legal g (grant g xs) := by
  constructor
  · exact fun t x hit => ((grant_iff g xs t x).mp hit).2.1
  · exact fun i j x y lt a b d => ((grant_iff g xs j y).mp b).2.2 i x lt a d

theorem grant_identity (g : Gate A) (xs : Stream A) (ok : Legal g xs) :
    grant g xs = xs := by
  funext t
  apply Option.ext
  intro y
  rw [grant_iff]
  exact ⟨And.left, fun offer => ⟨offer, ok.1 t y offer, fun i x lt hit =>
    ok.2 i t x y lt (grant_fidelity g xs i x hit) offer⟩⟩

theorem grant_fixed_iff (g : Gate A) (xs : Stream A) :
    grant g xs = xs ↔ Legal g xs :=
  ⟨fun equal => equal ▸ grant_legal g xs, grant_identity g xs⟩

theorem grant_causal (g : Gate A) (xs ys : Stream A) (t : Nat)
    (same : ∀ i, i ≤ t → xs i = ys i) : grant g xs t = grant g ys t := by
  have past (n : Nat) (bound : n ≤ t) : history g xs n = history g ys n := by
    induction n with
    | zero => rfl
    | succ n ih =>
      rw [history, history, ih (by omega), same n (by omega)]
  rw [grant, grant, past t (by omega), same t (by omega)]

end Multicycle.ValueFlow.Composition
#audit_multicycle
