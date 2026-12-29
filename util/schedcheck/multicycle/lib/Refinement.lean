import Admission

/-!
Exact inclusion of bounded unary and pair gate languages. The advertised
contract may restrict an implementation's supported traffic. It must not
admit any history outside that support. A violation always survives
deletion of all but one or two launches and translation to clock zero.

An enumeration is supplied externally. It need not be duplicate-free.
Completeness is required only to use a successful check. A returned
counterexample refutes inclusion even on a partial enumeration.
-/
namespace Multicycle.ValueFlow.Composition.Refinement
open Delay
variable {A : Type}

inductive Witness (A : Type) where
  | one (x : A)
  | pair (earlier later : A) (lag : Nat) (positive : 0 < lag)
  deriving Repr

def Witness.stream : Witness A → Stream A
  | .one x => fun t => if t = 0 then some x else none
  | .pair x y d _ => fun t => if t = 0 then some x else if t = d then some y else none

/-- A pair can be required only if both values can occur individually.
    Every gate is evaluated at its own depth, including zero. -/
def Test (g : Gate A) : Witness A → Prop
  | .one x => g.accept x = true
  | .pair x y d _ =>
    g.accept x = true ∧ g.accept y = true ∧ (d ≤ g.depth → g.block d x y = false)

instance decidableTest (g : Gate A) (w : Witness A) : Decidable (Test g w) := by
  cases w <;> unfold Test <;> infer_instance

theorem test_iff (g : Gate A) (w : Witness A) : Test g w ↔ Legal g w.stream := by
  cases w with
  | one x =>
    have only (t : Nat) (v : A) (hit : (Witness.one x).stream t = some v) :
        t = 0 ∧ x = v := by
      change (if t = 0 then some x else none) = some v at hit
      split at hit
      · exact ⟨by assumption, Option.some.inj hit⟩
      · contradiction
    constructor
    · intro ok
      constructor
      · intro t v hit
        rw [← (only t v hit).2]
        exact ok
      · intro i j a b lt left right _
        have := (only j b right).1
        omega
    · exact fun ok => ok.1 0 x rfl
  | pair x y d pos =>
    have casesHit (t : Nat) (v : A) (hit : (Witness.pair x y d pos).stream t = some v) :
        (t = 0 ∧ x = v) ∨ (t = d ∧ y = v) := by
      change (if t = 0 then some x else if t = d then some y else none) = some v at hit
      split at hit
      · exact .inl ⟨by assumption, Option.some.inj hit⟩
      · split at hit
        · exact .inr ⟨by assumption, Option.some.inj hit⟩
        · contradiction
    constructor
    · rintro ⟨first, second, together⟩
      constructor
      · intro t v hit
        rcases casesHit t v hit with ⟨_,rfl⟩ | ⟨_,rfl⟩ <;> assumption
      · intro i j a b lt left right bound
        rcases casesHit i a left with ⟨hi,rfl⟩ | ⟨hi,rfl⟩ <;>
          rcases casesHit j b right with ⟨hj,rfl⟩ | ⟨hj,rfl⟩
        · omega
        · subst i j
          exact together bound
        · omega
        · omega
    · intro ok
      have last : (Witness.pair x y d pos).stream d = some y := by
        simp [Witness.stream, Nat.ne_of_gt pos]
      exact ⟨ok.1 0 x rfl, ok.1 d y last, ok.2 0 d x y pos rfl last⟩

variable (advertised support : Gate A)

private def mismatch (w : Witness A) : Option (Witness A) :=
  if Test advertised w ∧ ¬ Test support w then some w else none

private theorem passed (w : Witness A) :
    mismatch advertised support w = none ↔ (Test advertised w → Test support w) := by
  simp [mismatch]

variable (values : List A)

/-- Stop at the first failure. No product of launch histories is stored.
    Only positive lags through support.depth can witness a pair failure. -/
def counterexample : Option (Witness A) :=
  match values.findSome? (fun x => mismatch advertised support (.one x)) with
  | some w => some w
  | none =>
    (List.range support.depth).findSome? fun i =>
      values.findSome? fun x =>
        values.findSome? fun y =>
          mismatch advertised support (.pair x y (i+1) (Nat.zero_lt_succ i))

def check : Bool := (counterexample advertised support values).isNone

theorem witness_sound (w : Witness A) (hit : counterexample advertised support values = some w) :
    Legal advertised w.stream ∧ ¬ Legal support w.stream := by
  have valid (v : Witness A) (bad : mismatch advertised support v = some w) :
      Legal advertised w.stream ∧ ¬ Legal support w.stream := by
    unfold mismatch at bad
    split at bad
    · rename_i wrong
      have eq := Option.some.inj bad
      subst w
      rwa [← test_iff, ← test_iff]
    · contradiction
  unfold counterexample at hit
  split at hit
  · rename_i v found
    have eq := Option.some.inj hit
    subst v
    obtain ⟨x, _, bad⟩ := List.exists_of_findSome?_eq_some found
    exact valid _ bad
  · obtain ⟨i, _, h⟩ := List.exists_of_findSome?_eq_some hit
    obtain ⟨x, _, k⟩ := List.exists_of_findSome?_eq_some h
    obtain ⟨y, _, bad⟩ := List.exists_of_findSome?_eq_some k
    exact valid _ bad

/-- Completeness reduces infinite-trace inclusion to at most
    |values| + support.depth * |values|² small tests. -/
theorem check_iff (complete : ∀ x, x ∈ values) :
    check advertised support values = true ↔
      ∀ xs, Legal advertised xs → Legal support xs := by
  rw [check, Option.isNone_iff_eq_none]
  constructor
  · intro clean xs ok
    unfold counterexample at clean
    split at clean
    · contradiction
    · rename_i singles
      simp only [List.findSome?_eq_none_iff, List.mem_range, passed, Test] at singles clean
      constructor
      · exact fun t x hit => singles x (complete x) (ok.1 t x hit)
      · intro i j x y lt a b bound
        have pair := clean (j-i-1) (by omega) x (complete x) y (complete y)
        rw [show j-i-1+1 = j-i by omega] at pair
        exact (pair ⟨ok.1 i x a, ok.1 j y b, ok.2 i j x y lt a b⟩).2.2 bound
  · intro inclusion
    cases h : counterexample advertised support values with
    | none => rfl
    | some w =>
      obtain ⟨ok, bad⟩ := witness_sound advertised support values w h
      exact False.elim (bad (inclusion _ ok))

theorem check_failed (failed : check advertised support values = false) :
    ∃ w, counterexample advertised support values = some w ∧
      Legal advertised w.stream ∧ ¬ Legal support w.stream := by
  unfold check at failed
  cases h : counterexample advertised support values with
  | none => rw [h] at failed; contradiction
  | some w => exact ⟨w, rfl, witness_sound advertised support values w h⟩

section Examples

private def alphabet := [false, true]
private def noTrue : Gate Bool := ⟨(!·), 0, fun _ _ _ => true⟩
private def hidden : Gate Bool := ⟨fun _ => true, 2, fun k x _ => x || k > 2⟩
private def slow : Gate Bool := ⟨fun _ => true, 3, fun k x y => k == 3 && x == y⟩

/-- Hidden blocks on unreachable earlier values cost no freedom. Nor does
    the value returned by a block function outside its own depth. -/
theorem ignored : check noTrue hidden alphabet = true ∧
    check Gate.free (⟨fun _ => true, 0, fun _ _ _ => true⟩ : Gate Bool) alphabet = true := by
  decide

theorem missing_value :
    counterexample Gate.free noTrue alphabet = some (.one true) := by rfl

/-- The first failure repeats the same reachable value at exactly +3.
    noTrue's out-of-depth block function must not mask this violation. -/
theorem missing_pair :
    counterexample noTrue slow alphabet = some (.pair false false 3 (by decide)) := by rfl

end Examples
end Multicycle.ValueFlow.Composition.Refinement
#audit_multicycle
