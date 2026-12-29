import Reservation
import SerialRecipe

/-! Static scheduling of one batch repeated at an exact interval.
Each resource use reserves a phase modulo the interval. A phase clash
gives a concrete collision, possibly several iterations after startup. -/

namespace Multicycle.ValueFlow.Composition.Reservation
variable {A R : Type}

def recurring (batch : List A) (period t : Nat) : List A :=
  if t % period = 0 then batch else []

def phase (period : Nat) (s : Slot R) : Slot R := (s.1, s.2 % period)

private theorem phase_unique {period : Nat} {uses : List (Slot R)}
    (ok : (uses.map (phase period)).Nodup) {x y : Slot R}
    (hx : x ∈ uses) (hy : y ∈ uses) (eq : phase period x = phase period y) : x = y := by
  have pairs := List.pairwise_iff_getElem.mp (List.pairwise_map.mp ok)
  obtain ⟨i, hi, rfl⟩ := List.mem_iff_getElem.mp hx
  obtain ⟨j, hj, rfl⟩ := List.mem_iff_getElem.mp hy
  rcases Nat.lt_trichotomy i j with lt | rfl | gt
  · exact False.elim (pairs i j hi hj lt eq)
  · rfl
  · exact False.elim (pairs j i hj hi gt eq.symm)

variable (p : Plan A R) (batch : List A) (period : Nat)

/-- A finite modulo test covers the infinite sequence of batches. -/
theorem modulo_iff :
    ((batch.flatMap p).map (phase period)).Nodup ↔ CollisionFree p (recurring batch period) := by
  constructor
  · intro unique
    constructor
    · intro i
      unfold recurring
      split
      · exact (List.pairwise_map.mp unique).imp (fun ne eq => ne (congrArg _ eq))
      · exact List.nodup_nil
    · intro i j lt r d e left right eq
      unfold recurring at left right
      split at left <;> try contradiction
      split at right <;> try contradiction
      rename_i first second
      have phases : phase period (r,d) = phase period (r,e) := by
        have same := congrArg (· % period) eq
        rw [Nat.add_mod, Nat.add_mod j, first, second, Nat.zero_add, Nat.zero_add,
          Nat.mod_mod, Nat.mod_mod] at same
        exact Prod.ext rfl same
      have de : d = e := congrArg Prod.snd (phase_unique unique left right phases)
      omega
  · intro ok
    have once : (batch.flatMap p).Nodup := by simpa [recurring] using ok.1 0
    apply List.pairwise_map.mpr
    apply once.imp_of_mem
    rintro ⟨r,d⟩ ⟨q,e⟩ left right diff same
    obtain ⟨rfl, residue⟩ := Prod.mk.inj same
    have de : d ≠ e := fun eq => diff (Prod.ext rfl eq)
    change d % period = e % period at residue
    let i := period * (e / period)
    let j := period * (d / period)
    have collide : i + d = j + e := by
      have hd := Nat.mod_add_div d period
      have he := Nat.mod_add_div e period
      unfold i j
      omega
    have a : (r,d) ∈ (recurring batch period i).flatMap p := by
      simpa [recurring, i, Nat.mul_mod_right] using left
    have b : (r,e) ∈ (recurring batch period j).flatMap p := by
      simpa [recurring, j, Nat.mul_mod_right] using right
    rcases Nat.lt_or_gt_of_ne (show i ≠ j by omega) with lt | gt
    · exact ok.2 i j lt r d e a b collide
    · exact ok.2 j i gt r e d b a collide.symm

variable [DecidableEq R]

def checkPeriod : Bool :=
  decide (0 < period ∧ ((batch.flatMap p).map (phase period)).Nodup)

/-- A successful static check means the dynamic arbiter grants every
position, for every tick and for the entire duration of the workload. -/
theorem checkPeriod_iff :
    checkPeriod p batch period = true ↔ 0 < period ∧
      ∀ t, (arbiter p).run (recurring batch period) t = (recurring batch period t).map some := by
  rw [checkPeriod, decide_eq_true_iff, modulo_iff, faithful_iff]

section Layouts

variable (r : SerialRecipe) (a b target : Timing) (bind : Layout → Plan A R)

def Feasible (l : Layout) : Prop :=
  r.Fits a b l ∧ l.out = target ∧ 0 < period ∧
    CollisionFree (bind l) (recurring batch period)

/-- Enumerate only private launch dates. The public result bounds both
dates. The caller supplies the resource binding as a function of layout. -/
def layouts : List Layout :=
  let dates := List.range (target.result + 1)
  dates.flatMap fun x => dates.filterMap fun y =>
    let l : Layout := ⟨x,y,target⟩
    if r.check a b l && checkPeriod (bind l) batch period then some l else none

theorem layouts_iff (l : Layout) :
    l ∈ layouts batch period r a b target bind ↔ Feasible batch period r a b target bind l := by
  unfold layouts
  simp only [List.mem_flatMap, List.mem_filterMap, List.mem_range]
  constructor
  · rintro ⟨x, _, y, _, hit⟩
    split at hit
    · rename_i pass
      cases Option.some.inj hit
      rw [Bool.and_eq_true, SerialRecipe.check_iff, checkPeriod, decide_eq_true_iff, modulo_iff] at pass
      exact ⟨pass.1, rfl, pass.2⟩
    · contradiction
  · rcases l with ⟨x,y,out⟩
    rintro ⟨fit, eq, pos, ok⟩
    change out = target at eq
    subst out
    have h : x + a.result ≤ y := fit.1.handoff
    have ready : y + b.result ≤ target.result := fit.1.ready
    refine ⟨x, by omega, y, by omega, ?_⟩
    rw [ite_eq_left]
    rw [Bool.and_eq_true, SerialRecipe.check_iff, checkPeriod, decide_eq_true_iff, modulo_iff]
    exact ⟨fit, pos, ok⟩

/-- An additional hard choice can constrain either launch or both.
Testing a choice leaves all unspecified coordinates open. -/
theorem can_schedule_iff (extra : Layout → Bool) :
    ((layouts batch period r a b target bind).find? extra).isSome = true ↔
      ∃ l, Feasible batch period r a b target bind l ∧ extra l = true := by
  simp only [List.find?_isSome, layouts_iff]

end Layouts
end Multicycle.ValueFlow.Composition.Reservation
#audit_multicycle
