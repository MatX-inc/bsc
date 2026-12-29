import TimedCalls

/-! A finite population of launches, followed by silence forever. A
mandatory port may therefore make the entire population inadmissible.
For an open stream with future launches use checkTimedCalls instead. -/
open Multicycle.SparseSchedule
namespace Schedcheck.Multicycle
variable {M A V : Type} {span : Nat} {X : Modular.Iface}

def idleFrom (span : Nat) (owners : Launches M A) : Nat :=
  owners.flatten.foldr (fun l n => max (l.start + span) n) 0

private theorem bound (span : Nat) (l : Launch M A) (ls : List (Launch M A)) (mem : l ∈ ls) :
    l.start + span ≤ ls.foldr (fun x n => max (x.start + span) n) 0 := by
  induction ls with
  | nil => contradiction
  | cons x xs ih =>
    rcases List.mem_cons.mp mem with rfl | tail
    · exact Nat.le_max_left _ _
    · exact Nat.le_trans (ih tail) (Nat.le_max_right _ _)

theorem PhaseSchedule.idle (s : PhaseSchedule X M A V span) (owners : Launches M A)
    (t : Nat) (past : idleFrom span owners ≤ t) :
    s.groupsAt owners t = owners.map (fun _ => []) := by
  apply List.map_congr_left
  intro group mem
  apply List.flatMap_eq_nil_iff.mpr
  intro l hit
  have hi := Nat.le_trans (bound span l owners.flatten
    (List.mem_flatten.mpr ⟨group,mem,hit⟩)) past
  have absent : ∀ z : TimedSite X.M A V span, l.start + z.phase.val ≠ t := by
    intro z
    have := z.phase.isLt
    omega
  simp [actual,absent]

def checkDrained [DecidableEq M] (rows : Rows (M × Fin span) A) (owners : Launches M A) :=
  checkTimedCalls rows owners (idleFrom span owners + 1)

/-- No caller-supplied horizon. All future clocks are included. -/
theorem PhaseSchedule.drained_exact [DecidableEq M] [DecidableEq V]
    (s : PhaseSchedule X M A V span) (owners : Launches M A) :
    checkDrained s.rows owners = true ↔ ∀ t, Modular.Legal X.ann (s.groupsAt owners t) := by
  rw [checkDrained, s.check_exact]
  constructor
  · intro ok t
    by_cases past : idleFrom span owners ≤ t
    · have tail := ok (idleFrom span owners) (Nat.lt_succ_self _)
      rw [s.idle owners _ (Nat.le_refl _)] at tail
      rw [s.idle owners _ past]
      exact tail
    · exact ok t (by omega)
  · exact fun ok t _ => ok t

end Schedcheck.Multicycle
