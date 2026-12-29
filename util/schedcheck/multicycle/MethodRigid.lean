import MethodInference

/-! A fixed controller can have genuine extra stalls. Check its grants
    against the inferred rows and each requested workload against the
    controller. The two language inclusions run in opposite directions. -/

open Multicycle.Annotations Multicycle.ProtectedCut Multicycle.ValueFlow
open Multicycle.ValueFlow.Composition

namespace Schedcheck.Multicycle.MethodBody

variable {M K V : Type} [DecidableEq M]

/-- The client promises to offer only this method, with gaps of at
    least d. A zero interval is rejected separately. -/
def workload (m : M) (d : Nat) : Gate M where
  accept x := decide (x = m)
  depth := d - 1
  block _ _ _ := true

theorem workload_iff (m : M) (d : Nat) (xs : Delay.Stream M) :
    Legal (workload m d) xs ↔ Only xs m ∧ Spaced xs d := by
  constructor
  · rintro ⟨one,pairs⟩
    constructor
    · intro t hit
      obtain ⟨x,eq⟩ := Option.isSome_iff_exists.mp hit
      have hx : x = m := of_decide_eq_true (one t x eq)
      exact hx ▸ eq
    · intro i j lt a b
      obtain ⟨x,hx⟩ := Option.isSome_iff_exists.mp a
      obtain ⟨y,hy⟩ := Option.isSome_iff_exists.mp b
      have far : ¬ j-i ≤ d-1 := fun near => Bool.noConfusion (pairs i j x y lt hx hy near)
      omega
  · rintro ⟨one,spaced⟩
    constructor
    · intro t x hit
      exact decide_eq_true (Option.some.inj (hit.symm.trans (one t (by simp [hit]))))
    · intro i j x y lt a b near
      have := spaced i j lt (by simp [a]) (by simp [b])
      change j-i ≤ d-1 at near
      omega

namespace Contract

variable (c : Contract M K) (fixed : Gate M)

def servesPin (m : M) : Bool :=
  (c.ask m).ii.all fun d =>
    decide (0 < d) && Refinement.check (workload m d) fixed c.names

theorem servesPin_iff (m : M) :
    c.servesPin fixed m = true ↔ ∀ d, (c.ask m).ii = some d → Service fixed m d := by
  cases pin : (c.ask m).ii with
  | none => simp [servesPin,pin]
  | some d =>
    simp only [servesPin,pin,Option.all,Bool.and_eq_true,decide_eq_true_eq,
      Refinement.check_iff _ _ _ c.full,workload_iff,Option.some.injEq,forall_eq',Service,
      grant_fixed_iff,and_imp]

variable [DecidableEq K]

def rigidOK : Bool :=
  c.accepts && c.gate.any (fun inferred => Refinement.check fixed inferred c.names) &&
    c.names.all (c.servesPin fixed)

theorem rigid_iff {g : Gate M} (found : c.gate = some g) :
    c.rigidOK fixed = true ↔
      (∀ m, c.Meets m) ∧
      (∀ xs n, RowGate.passes c.rows (fun _ => false) c.idle (grant fixed xs) n = true) ∧
      ∀ m d, (c.ask m).ii = some d → Service fixed m d := by
  have exactRows := (RowGate.infer_sound c.rows (fun _ => false) c.idle found).1
  have incl : Refinement.check fixed g c.names = true ↔
      ∀ xs n, RowGate.passes c.rows (fun _ => false) c.idle (grant fixed xs) n = true := by
    rw [Refinement.check_iff _ _ _ c.full]
    constructor
    · intro supports xs
      exact (exactRows _).mp (supports _ (grant_legal fixed xs))
    · intro ok xs legal
      have pass := ok xs
      rw [grant_identity fixed xs legal] at pass
      exact (exactRows xs).mpr pass
  simp [rigidOK,found,accepts_iff,incl,List.all_eq_true,c.full,servesPin_iff,and_assoc]

/-- A passing provider can retain its own ready signal and controller.
    Safety and responses hold on every grant history. Service is asserted
    only for the workloads specified by the designer. -/
theorem rigid (b : c.Bodies V) (arg : Nat → V) (ok : c.rigidOK fixed = true) :
    (∀ m d, (c.ask m).ii = some d → Service fixed m d) ∧
    ∀ xs n, c.Published b arg (grant fixed xs) n ∧
      ∀ s, ∃ ref, run (c.atomic b arg (grant fixed xs) n) (List.range n) s = some ref ∧
        ∀ m t, c.response b arg (grant fixed xs) n s m t =
          if c.latency m ≤ t then
            pulses (grant fixed xs) n m (fun h => some (ref (.inr (h,none)))) (t - c.latency m)
          else none := by
  have clocks := (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp ok).1).1
  obtain ⟨g,found,_,verified⟩ := c.infer b arg clocks
  obtain ⟨_,passes,service⟩ := (c.rigid_iff fixed found).mp ok
  refine ⟨service, ?_⟩
  intro xs n
  have fixedPoint := (c.selected (grant fixed xs) found).2.2.mpr (passes xs)
  have result := And.intro (verified.published (grant fixed xs) n)
    (verified.replies (grant fixed xs) n)
  rwa [fixedPoint] at result

end Contract
end Schedcheck.Multicycle.MethodBody
