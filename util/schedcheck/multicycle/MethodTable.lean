import MethodUse

/-! A finite, executable image of the inferred gate. Each entry
    (d,x,y) vetoes y when the grant d clocks ago was x. -/

open Multicycle.Annotations Multicycle.ValueFlow Multicycle.ValueFlow.Composition
namespace Schedcheck.Multicycle.MethodBody

structure Image (M : Type) where
  depth : Nat
  disabled : List M
  bans : List (Nat × M × M)
  deriving DecidableEq, Repr

variable {M K V : Type}

def image (names : List M) (g : Gate M) : Image M where
  depth := g.depth
  disabled := names.filter fun y => !g.accept y
  bans := (List.finRange g.depth).flatMap fun i =>
    names.flatMap fun x =>
      (names.filter fun y => g.block (i.val+1) x y).map fun y => (i.val+1,x,y)

def Image.Ready (rom : Image M) (past : Delay.Stream M) (t : Nat) (y : M) : Prop :=
  y ∉ rom.disabled ∧
  ∀ d x, (d,x,y) ∈ rom.bans → Delay.line d past t ≠ some x

namespace Contract

variable (c : Contract M K) (g : Gate M)

theorem entry (d : Nat) (x y : M) :
    (d,x,y) ∈ (image c.names g).bans ↔
      0 < d ∧ d ≤ g.depth ∧ g.block d x y = true := by
  simp only [image,List.mem_flatMap,List.mem_finRange,List.mem_map,List.mem_filter,c.full,
    true_and,Prod.mk.injEq]
  constructor
  · rintro ⟨i,_,_,hit,rfl,rfl,rfl⟩
    exact ⟨Nat.succ_pos _,i.isLt,hit⟩
  · rintro ⟨pos,lt,hit⟩
    obtain _ | d := d
    · contradiction
    exact ⟨⟨d,lt⟩,x,y,hit,rfl,rfl,rfl⟩

/-- One AND of the negated history taps for this method. Only actual
    grants enter the shift registers. -/
theorem ready_iff (xs : Delay.Stream M) (t : Nat) (y : M) :
    ready g xs t y = true ↔ (image c.names g).Ready (grant g xs) t y := by
  unfold ready allows Image.Ready
  rw [Bool.and_eq_true, List.all_eq_true]
  have enabled : y ∉ (image c.names g).disabled ↔ g.accept y = true := by
    simp [image,c.full]
  rw [enabled]
  apply and_congr_right
  intro _
  constructor
  · intro ok d x mem hit
    obtain ⟨pos,lt,block⟩ := (c.entry g d x y).mp mem
    cases d with
    | zero => contradiction
    | succ d =>
      have test := ok ⟨d,lt⟩ (List.mem_finRange _)
      rw [history_eq] at test
      simp [hit,block] at test
  · intro ok i _
    rw [history_eq]
    cases eq : Delay.line (i.val + 1) (grant g xs) t with
    | none => rfl
    | some x =>
      rw [Bool.not_eq_true']
      exact Bool.eq_false_iff.mpr fun block =>
        ok (i.val+1) x ((c.entry g _ _ _).mpr ⟨Nat.succ_pos _,i.isLt,block⟩) eq

variable [DecidableEq K] [DecidableEq M]

def hardware : Option (Image M) := c.gate.map (image c.names)

theorem implement (b : c.Bodies V) (arg : Nat → V) {rom : Image M}
    (ok : c.accepts = true) (built : c.hardware = some rom) :
    ∃ gate, c.gate = some gate ∧ c.Verified b arg gate ∧
      ∀ xs t m, ready gate xs t m = true ↔ rom.Ready (grant gate xs) t m := by
  obtain ⟨gate,found,rfl⟩ := Option.map_eq_some_iff.mp built
  exact ⟨gate,found,c.verify b arg ok found,c.ready_iff gate⟩

end Contract
end Schedcheck.Multicycle.MethodBody
