import MkPairMethods
import MethodRigid

/-! Different uses of the very same emitted supplier. The only clocks
    in the default use come from the implementation. No pair relation
    or gate entry is part of a request. -/

open Modular Schedcheck.Multicycle.MethodBody Multicycle.ValueFlow.Composition
namespace Schedcheck.Multicycle.MethodExamples
open MkPairMethods

abbrev total : Name := 0
abbrev copy : Name := 1
abbrev put : Name := 2

def timing (m : Name) : Timing :=
  if m = put then {writeback := 2, latency := 2}
  else if m = copy then {writeback := 1, latency := 1}
  else {}

def ask (pinned : Bool) (m : Name) : Request :=
  if !pinned then {}
  else if m = total then {publish := some 4, latency := some 0, ii := some 1}
  else {ii := some 1}

def subject (pinned : Bool) := contract timing (ask pinned)

set_option maxHeartbeats 4000000

/-- Both uses have actual ready logic, with the emitted method as the
    atomic reference. The image is computed, never supplied as a table. -/
theorem checked {V : Type} [Inhabited V] (ops : MkPair.Ops V) (E : EqC V)
    (u : MkPair.St → Nat → V) (lv : MkPair.Leaves V ops.toB) (sub : MkPair.Subs V)
    (sk : (j : MkPair.I) → (MkPair.implK ops lv sub j).U) (hy : MkPair.Hyps ops E)
    (arg : Nat → V) (pinned : Bool) :
    ∃ rom, (subject pinned).hardware = some rom ∧
      Bound ops E u lv sub sk timing (ask pinned) arg rom := by
  have ok : (subject pinned).accepts = true := by cases pinned <;> decide
  obtain ⟨g,gate,_,_⟩ := (subject pinned).infer (bodies ops E u timing (ask pinned)) arg ok
  have found : (subject pinned).hardware = some (image (subject pinned).names g) := by
    rw [Contract.hardware,gate]; rfl
  exact ⟨_,found,certified ops E u lv sub sk hy timing (ask pinned) arg ok found⟩

def nextReady (pinned : Bool) (first second : Name) : Bool :=
  (subject pinned).gate.any fun g =>
    Contract.ready g (fun t => if t = 0 then some first else none) 1 second

/-- All self intervals are one. A write to the first register holds
    up a following read, and delaying the total's publication adds a
    precedence constraint even in the opposite direction. -/
theorem mixed :
    (∀ m, (subject false).pattern.minII m = 1) ∧
    nextReady false put put = true ∧ nextReady false put total = false ∧
    nextReady false total copy = true ∧ nextReady true total copy = false ∧
    nextReady false total put = true ∧ nextReady true total put = false := by decide

def early := contract timing (fun m => if m = put then {publish := some 1} else {})

theorem refuse_early : ¬ early.Meets put :=
  early.refused (why := .beforeWriteback 1 2) (by decide)

/-- A foreign controller can have a global recovery time unrelated
    to data hazards. The emitted method rows stay unchanged. -/
def recovering : Gate Name := ⟨fun _ => true, 2, fun _ _ _ => true⟩

def fixedUse (gap : Option Nat) := contract timing (fun _ => { ii := gap })

theorem fixed_cases :
    (fixedUse none).rigidOK recovering = true ∧
    (fixedUse (some 3)).rigidOK recovering = true ∧
    (fixedUse (some 1)).accepts = true ∧
    (fixedUse (some 1)).rigidOK recovering = false ∧
    (fixedUse none).rigidOK Gate.free = false := by decide

theorem fixed_result {V : Type} (ops : MkPair.Ops V) (E : EqC V)
    (u : MkPair.St → Nat → V) (arg : Nat → V) (xs : Multicycle.ValueFlow.Delay.Stream Name)
    (n : Nat) :
    (fixedUse (some 3)).Published (bodies ops E u timing (fun _ => {ii := some 3}))
      arg (grant recovering xs) n :=
  (((fixedUse (some 3)).rigid recovering (bodies ops E u timing (fun _ => {ii := some 3}))
    arg fixed_cases.2.1).2 xs n).1

theorem missed_pin :
    ∃ w, Refinement.counterexample (workload copy 1) recovering (fixedUse none).names = some w ∧
      Legal (workload copy 1) w.stream ∧ ¬ Legal recovering w.stream :=
  Refinement.check_failed _ _ _ (by decide)

end Schedcheck.Multicycle.MethodExamples
