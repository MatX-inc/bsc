import RowAtomicity

/-! A finite enumeration of live occurrences and a chronological
trace made from their per-call event lists. -/

open Multicycle.Annotations
namespace Schedcheck.Multicycle

structure Inventory {H M G : Type} (s : Sample H M G) where
  ids : List H
  unique : ids.Nodup
  full : ∀ h, s.live h = true ↔ h ∈ ids

namespace Inventory
variable {H M G E : Type} {s : Sample H M G} (i : Inventory s)
  (events : H → List E) (stamp : E → CutTime)

/-- Tie order within a tick has no bearing on footprint support. -/
def trace := (i.ids.flatMap events).mergeSort (fun a b => decide (stamp a ≤ stamp b))

theorem chronological : (i.trace events stamp).Pairwise (fun a b => stamp a ≤ stamp b) := by
  have sorted := List.pairwise_mergeSort (le := fun a b => decide (stamp a ≤ stamp b))
    (fun _ _ _ h g => decide_eq_true (CutTime.le_trans (of_decide_eq_true h) (of_decide_eq_true g)))
    (fun a b => by simp only [Bool.or_eq_true, decide_eq_true_eq]; exact CutTime.le_total _ _)
    (i.ids.flatMap events)
  exact sorted.imp (fun h => of_decide_eq_true h)

theorem mem_trace (e : E) :
    e ∈ i.trace events stamp ↔ ∃ h, s.live h = true ∧ e ∈ events h := by
  simp only [trace, List.mem_mergeSort, List.mem_flatMap, i.full]

theorem nodup (call : E → H) (one : ∀ h, (events h).Nodup)
    (owned : ∀ h, ∀ e ∈ events h, call e = h) : (i.trace events stamp).Nodup := by
  apply (List.mergeSort_perm _ _).nodup_iff.mpr
  apply List.pairwise_flatMap.mpr
  refine ⟨fun h _ => one h, i.unique.imp ?_⟩
  intro a b ne e ha f hb eq
  subst f
  exact ne ((owned a e ha).symm.trans (owned b e hb))

end Inventory

end Schedcheck.Multicycle
