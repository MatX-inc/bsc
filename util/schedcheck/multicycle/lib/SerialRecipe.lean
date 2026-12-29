import Timing

/-! Partial schedules for a private, fixed-latency producer and consumer.
The gap counts registers between the producer's final result and the
consumer's launch. A zero gap requires a directed same-clock connection.
Admission and the physical path are obligations of the chosen children. -/

namespace Multicycle.ValueFlow.Composition

structure SerialRecipe where
  left : Option Nat := none
  right : Option Nat := none
  result : Option Nat := none
  publish : Option Nat := none
  minGap : Nat := 0
  maxGap : Option Nat := none
  deriving Repr

namespace SerialRecipe
variable (r : SerialRecipe) (a b : Timing)

/-- A missing offset leaves the corresponding coordinate of the layout free. -/
def Fits (l : Layout) : Prop :=
  SerialOK a b l ∧
  r.left.getD l.left = l.left ∧ r.right.getD l.right = l.right ∧
  r.result.getD l.out.result = l.out.result ∧ r.publish.getD l.out.publish = l.out.publish ∧
  l.left + a.result + r.minGap ≤ l.right ∧
  ∀ d, r.maxGap = some d → l.right ≤ l.left + a.result + d

/-- Also checks a layout chosen by some other scheduler. -/
def check (l : Layout) : Bool :=
  checkSerial a b l &&
  decide (r.left.getD l.left = l.left ∧ r.right.getD l.right = l.right ∧
    r.result.getD l.out.result = l.out.result ∧ r.publish.getD l.out.publish = l.out.publish ∧
    l.left + a.result + r.minGap ≤ l.right) &&
  r.maxGap.all (fun d => decide (l.right ≤ l.left + a.result + d))

theorem check_iff (l : Layout) : r.check a b l = true ↔ r.Fits a b l := by
  cases bound : r.maxGap <;>
    simp [check, Fits, checkSerial_iff, bound, Option.all, and_assoc]

/-- A fixed consumer and a bound on interstage storage can impose a
lower bound on the producer's launch. Propagate it before scheduling
forward. The candidate still needs checking for incompatible pins. -/
def candidate : Layout :=
  let earliest := match r.right, r.maxGap with
    | some y, some d => y - (a.result + d)
    | _, _ => 0
  let x := r.left.getD earliest
  let y := r.right.getD (x + a.result + r.minGap)
  let z := r.result.getD (y + b.result)
  let p := r.publish.getD (max z (max (x + a.publish) (y + b.publish)))
  ⟨x, y, ⟨z, p⟩⟩

def infer : Option Layout :=
  let l := r.candidate a b
  if r.check a b l then some l else none

private theorem choose {p : Option Nat} {x lo : Nat} (pin : p.getD x = x) (le : lo ≤ x) :
    p.getD (p.getD lo) = p.getD lo ∧ lo ≤ p.getD lo ∧ p.getD lo ≤ x := by
  cases p <;> simp_all

/-- Every feasible layout bounds the candidate componentwise. This
also proves that a failed candidate rules out every other layout. -/
theorem earliest {l : Layout} (ok : r.Fits a b l) :
    r.Fits a b (r.candidate a b) ∧ (r.candidate a b).LE l := by
  obtain ⟨⟨valid, _, ready, leftDone, rightDone⟩, px, py, pz, pp, low, high⟩ := ok
  unfold Timing.Valid at valid
  let c := r.candidate a b
  have first : r.left.getD c.left = c.left ∧ c.left ≤ l.left ∧
      c.left + a.result + r.minGap ≤ c.right ∧ c.right ≤ l.right ∧
      ∀ d, r.maxGap = some d → c.right ≤ c.left + a.result + d := by
    cases hx : r.left <;> cases hy : r.right <;> cases hd : r.maxGap <;>
      simp [c, candidate, hx, hy, hd] at px py high ⊢ <;> omega
  obtain ⟨cx, x, handoff, y, upper⟩ := first
  have cy : r.right.getD c.right = c.right := by
    cases h : r.right <;> simp [c, candidate, h]
  obtain ⟨cz, result, z⟩ := choose pz (show c.right + b.result ≤ l.out.result by omega)
  change c.right + b.result ≤ c.out.result at result
  change c.out.result ≤ l.out.result at z
  obtain ⟨cp, done, p⟩ := choose pp
    (show max c.out.result (max (c.left + a.publish) (c.right + b.publish)) ≤ l.out.publish by omega)
  change max c.out.result (max (c.left + a.publish) (c.right + b.publish)) ≤ c.out.publish at done
  refine ⟨⟨?_, cx, cy, cz, cp, handoff, upper⟩, x, y, z, p⟩
  change SerialOK a b c
  exact ⟨by unfold Timing.Valid; omega, by omega, result, by omega, by omega⟩

theorem infer_sound {l : Layout} (found : r.infer a b = some l) :
    r.Fits a b l ∧ ∀ other, r.Fits a b other → l.LE other := by
  dsimp only [infer] at found
  split at found
  · rename_i ok
    cases found
    exact ⟨(r.check_iff a b _).mp ok, fun _ h => (r.earliest a b h).2⟩
  · contradiction

theorem infer_iff : (r.infer a b).isSome = true ↔ ∃ l, r.Fits a b l := by
  constructor
  · intro found
    obtain ⟨l, hl⟩ := Option.isSome_iff_exists.mp found
    exact ⟨l, (r.infer_sound a b hl).1⟩
  · rintro ⟨l, ok⟩
    have pass := (r.check_iff a b _).mpr (r.earliest a b ok).1
    simp [infer, pass]

end SerialRecipe
end Multicycle.ValueFlow.Composition
#audit_multicycle
