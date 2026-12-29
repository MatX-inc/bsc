import RowOrder

/-! A grouped sample lists the atomic owners in their proposed order.
    Every item names a method and its acceptance clock. The position in
    the flattened list identifies the occurrence, even for identical items.
    This view assigns rank zero and one shared observation to all pairs. -/
open Multicycle.Annotations
namespace Schedcheck.Multicycle

variable {M G : Type}

namespace NamedCalls

def table (groups : List (List (M × Nat))) : List (Nat × M × Nat) :=
  groups.zipIdx.flatMap fun g => g.1.map fun call => (g.2, call)

abbrev Id (groups : List (List (M × Nat))) := Fin (table groups).length

def owner (groups : List (List (M × Nat))) (i : Id groups) : Nat :=
  ((table groups).get i).1

def sample (groups : List (List (M × Nat))) (view : G → Bool) : Sample (Id groups) M G where
  live _ := true
  method i := ((table groups).get i).2.1
  accept i := ⟨((table groups).get i).2.2, 0⟩
  observe _ _ := view

end NamedCalls

open NamedCalls

def checkOrder [DecidableEq M] (rows : List (Interaction M G))
    (groups : List (List (M × Nat))) (view : G → Bool) : Bool :=
  check (sample groups view) rows (List.finRange (table groups).length)
    (owner groups) (List.range groups.length)

/-- All calls are covered by construction. A passing verdict means the
    given grouping and order satisfy every applicable placement row. -/
theorem checkOrder_exact [DecidableEq M] (rows : List (Interaction M G))
    (groups : List (List (M × Nat))) (view : G → Bool) :
    checkOrder rows groups view = true ↔
      Satisfies (sample groups view) rows (owner groups) (List.range groups.length) := by
  unfold checkOrder
  rw [check_iff _ _ _ (fun i _ => List.mem_finRange i)]
  exact ⟨fun h => h.2, fun h => ⟨List.nodup_range,h⟩⟩

/-- Return a permutation of the original group indices. The given order
breaks ties. Required edges are strict and name the original indices. -/
def inferOrder [DecidableEq M] (rows : List (Interaction M G))
    (groups : List (List (M × Nat))) (view : G → Bool)
    (required : List (Nat × Nat) := []) : Option (List Nat) :=
  RowOrder.infer (sample groups view) rows (List.finRange (table groups).length)
    (owner groups) (List.range groups.length) required

theorem inferOrder_iff [DecidableEq M] (rows : List (Interaction M G))
    (groups : List (List (M × Nat))) (view : G → Bool) (required : List (Nat × Nat)) :
    (inferOrder rows groups view required).isSome = true ↔
      ∃ q, q.Perm (List.range groups.length) ∧
        Satisfies (sample groups view) rows (owner groups) q ∧ RowOrder.Respects required q := by
  rw [inferOrder, RowOrder.infer_iff]
  apply exists_congr
  intro q
  unfold RowOrder.Admits
  rw [check_iff _ _ _ (fun i _ => List.mem_finRange i)]
  exact ⟨fun ⟨p, ⟨_, sat⟩, extra⟩ => ⟨p, sat, extra⟩,
    fun ⟨p, sat, extra⟩ => ⟨p, ⟨p.nodup_iff.mpr List.nodup_range, sat⟩, extra⟩⟩

theorem inferOrder_unchanged [DecidableEq M] (rows : List (Interaction M G))
    (groups : List (List (M × Nat))) (view : G → Bool)
    (ok : checkOrder rows groups view = true) :
    inferOrder rows groups view = some (List.range groups.length) :=
  RowOrder.keep_priority _ _ _ _ _ _ ok (by simp [RowOrder.Respects])

section
open Multicycle.Annotations.Examples
open Method

-- Repeated equal writes are distinct occurrences, even in one owner.
example : checkOrder reg [[(write,0)]] (fun _ => true) = true := by decide
example : checkOrder reg [[(write,0),(write,0)]] (fun _ => true) = false := by decide
example : checkOrder reg [[(write,0)],[(write,0)]] (fun _ => true) = false := by decide
example : checkOrder reg [[(read,0),(write,0)]] (fun _ => true) = true := by decide
example : checkOrder reg [[(write,0)],[(read,0)]] (fun _ => true) = false := by decide
end

end Schedcheck.Multicycle
