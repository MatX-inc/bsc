import TwoMemories
import Qualification
import Minimal
import Substitution

/-!
The same pair of stateful suppliers in every specialization. The middle
register's execution moves. The two memory schedules do not. The caller
names only the tag obligation and the consecutive-bank restriction.
-/
namespace Multicycle.ValueFlow.Composition.TwoMemories
open Delay

def design : Design ((indexSpec.seq choose).seq dataSpec) pipeline.ann.gate :=
  .series (.series (.fixed index) (.reg choose) (unguarded index selector rfl))
    (.fixed dataRAM) (predict producer dataRAM possible covers)

def topology := Shape.series (.series (.fixed ⟨3,4⟩) .reg) (.fixed ⟨2,2⟩)

def schedule (k : Nat) : Schedule topology :=
  (⟨0,3+k,⟨5+k,5+k⟩⟩,(⟨0,3,⟨3+k,4+k⟩⟩,⟨3,4⟩,(k,⟨k,k⟩)),⟨2,2⟩)

theorem fits (k : Nat) : design.shape.check (schedule k) = true := by
  change topology.check (schedule k) = true
  simp [topology, schedule, Shape.check, Shape.time, checkSerial] <;> omega

/-- Four cycles is impossible for any placement in this topology.
    The failed request concerns the enclosing latency, not the traffic. -/
theorem no_four :
    ¬ ∃ s : Schedule design.shape, (elaborate design s).isSome = true ∧
        (design.shape.time s).LE ⟨4,4⟩ := by
  rw [← designDeadline_iff]
  change ¬ checkDeadline topology ⟨4,4⟩ = true
  decide

/-- Claiming the index finishes when its result appears is itself an
    error even if there is enough slack for the true completion. -/
def forged : Schedule topology :=
  (layout, (⟨0,3,⟨3,4⟩⟩,⟨3,3⟩,(0,⟨0,0⟩)),⟨2,2⟩)

theorem rigid : (elaborate design forged).isSome = false := by
  rw [← Bool.not_eq_true]
  intro yes
  have good : topology.check forged = true := (accepted_iff design forged).mp yes
  revert good
  decide

def publicGate : Gate Input :=
  ⟨tagged,1,fun _ x y => decide (x.1.1 = y.1.1)⟩

def contract (k : Nat) : Annotation Input := ⟨publicGate,⟨5+k,5+k⟩⟩

theorem public_exact (xs : Stream Input) :
    Legal publicGate xs ↔ Legal pipeline.ann.gate xs := by
  rw [legal_iff]
  constructor
  · intro ok
    refine ⟨ok.1, ?_⟩
    intro t x y a b
    exact of_decide_eq_false (ok.2 t (t+1) x y (Nat.lt_succ_self t) a b
      (by change t+1-t ≤ 1; omega))
  · rintro ⟨one,two⟩
    refine ⟨one, ?_⟩
    intro i j x y lt hx hy bound
    change j-i ≤ 1 at bound
    have eq : j = i+1 := by omega
    subst j
    exact decide_eq_false (two i x y hx hy)

def addresses : List Address := [(false,false),(false,true),(true,false),(true,true)]

theorem has_address (a : Address) : a ∈ addresses := by
  rcases a with ⟨b,w⟩
  cases b <;> cases w <;> decide

def allInputs : List Input :=
  addresses.flatMap fun a =>
    (a,none) :: addresses.flatMap fun dst =>
      addresses.map fun v => (a,some (dst,v))

theorem exhaustive (x : Input) : x ∈ allInputs := by
  rcases x with ⟨a,_|⟨dst,v⟩⟩
  · exact List.mem_flatMap.mpr ⟨a,has_address a,List.mem_cons_self⟩
  · exact List.mem_flatMap.mpr ⟨a,has_address a,List.mem_cons_of_mem _
      (List.mem_flatMap.mpr ⟨dst,has_address dst,List.mem_map.mpr ⟨v,has_address v,rfl⟩⟩)⟩

theorem passes (k : Nat) : qualify design (schedule k) (contract k) allInputs = true :=
  (qualify_iff _ _ _ _ exhaustive).mpr ⟨⟨fits k,rfl⟩,fun xs => (public_exact xs).mp⟩

def installed (k : Nat) := install design (schedule k) (contract k) allInputs exhaustive (passes k)


theorem same_as_direct : (controller (installed 0)).run = (controller pipeline).run :=
  substitute _ _ rfl public_exact

theorem sustained (k n : Nat) :
    ((controller (installed k)).run wave n).accepted = true ∧
    ((controller (installed k)).run wave (n+(5+k))).done = true ∧
    ((controller (installed k)).run wave (n+(5+k))).value =
      ((indexSpec.seq choose).seq dataSpec).run wave n := by
  have legal : Legal (contract k).gate wave := (public_exact _).mpr alternating
  have pins := (qualified design (schedule k) (contract k) allInputs exhaustive
      (passes k) wave legal).2.2.2.1
  unfold installed
  rw [pins]
  simp only [trace,contract,Delay.due]
  exact ⟨rfl,rfl,True.intro⟩

end Multicycle.ValueFlow.Composition.TwoMemories
#audit_multicycle
