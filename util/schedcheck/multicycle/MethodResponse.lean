import MethodClocks

/-! Private reply slots are written on issue. Show that the actual
    response at that cut agrees with the atomic run even when the
    response channel is shorter than the publication delay. -/

open Multicycle.Annotations Multicycle.ProtectedCut Multicycle.ValueFlow
open Multicycle.ValueFlow.Composition

namespace Schedcheck.Multicycle.MethodBody.Contract

open Stage
variable {M K V : Type} (c : Contract M K) [DecidableEq K] (b : c.Bodies V)
  (arg : Nat → V) (xs : Delay.Stream M) (n : Nat) (s : State K V)

/-- Read the result as soon as the issue event has executed. -/
def issued (h : Nat) : Option V :=
  (run (c.step b arg xs) (c.physical xs n (c.stamp xs (h,issue))) s).map
    fun out => out (.inr (h,none))

theorem stable (due : c.Due) {out : State K V}
    (ran : run (c.step b arg xs) (c.timeline xs n) s = some out)
    (h : Nat) (live : (c.sample xs n).live h = true) :
    c.issued b arg xs n s h = some (out (.inr (h,none))) := by
  let m := c.model b arg xs n due
  let e := (h,issue)
  let pref := c.physical xs n (c.stamp xs e)
  obtain ⟨rest,eq⟩ := chronological_prefix (c.stamp xs) (c.stamp xs e) (c.timeline xs n)
    CutTime.le_trans m.chronological
  change c.timeline xs n = pref ++ rest at eq
  have mem : e ∈ pref :=
    List.mem_filter.mpr ⟨(m.inventory e).mpr ⟨h,live,List.mem_cons_self⟩,
      decide_eq_true (CutTime.le_refl _)⟩
  have once : (c.timeline xs n).Nodup := m.physNodup
  rw [eq] at once
  have absent : e ∉ rest :=
    fun hx => (List.nodup_append.mp once).2.2 e mem e hx rfl
  rw [eq,run_append] at ran
  obtain ⟨mid,start,finish⟩ := Option.bind_eq_some_iff.mp ran
  have same := pending_frame (c.step_local b arg xs) rest
    (fun k => k = .inr (h,none)) (by
      rintro ⟨i,j⟩ hi _ rfl ⟨rfl,rfl,_⟩
      exact absent hi) mid out finish
  change (run _ pref s).map _ = _
  rw [start]
  exact congrArg some (same _ rfl).symm

variable [DecidableEq M]

/-- One response channel per method. Its only inputs are grants and
    values sampled on their issue cycles. Bubbles advance as well. -/
def pulses (m : M) (result : Nat → Option V) : Delay.Stream V := fun h =>
  if h < n ∧ xs h = some m then result h else none

def response (m : M) :=
  Delay.line (c.timing m).latency (pulses xs n m (c.issued b arg xs n s))

/-- From the reset edge through drain, including cuts before the first
    response and all cycles after the last one. -/
theorem responses {g : Gate M} (due : c.Due) (found : c.gate = some g) :
    ∃ ref, run (c.atomic b arg (grant g xs) n) (List.range n) s = some ref ∧
      ∀ m t, c.response b arg (grant g xs) n s m t =
        if (c.timing m).latency ≤ t then
          pulses (grant g xs) n m (fun h => some (ref (.inr (h,none)))) (t - (c.timing m).latency)
        else none := by
  let ys := grant g xs
  obtain ⟨out,ran⟩ := c.progress b arg ys (c.timeline ys n) s
  refine ⟨out,(c.publishes b arg xs n due found).drained s out ran,?_⟩
  intro m t
  rw [response,Delay.exact_delay]
  split
  · unfold pulses
    split
    · rename_i hit
      apply c.stable b arg ys n s due ran
      exact Bool.and_eq_true_iff.mpr ⟨decide_eq_true hit.1, by unfold ys; rw [hit.2]; rfl⟩
    · rfl
  · rfl

end Schedcheck.Multicycle.MethodBody.Contract
